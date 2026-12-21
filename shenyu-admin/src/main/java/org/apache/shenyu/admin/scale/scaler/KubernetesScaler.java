/*
 * Licensed to the Apache Software Foundation (ASF) under one or more
 * contributor license agreements.  See the NOTICE file distributed with
 * this work for additional information regarding copyright ownership.
 * The ASF licenses this file to You under the Apache License, Version 2.0
 * (the "License"); you may not use this file except in compliance with
 * the License.  You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.apache.shenyu.admin.scale.scaler;

import io.kubernetes.client.openapi.ApiException;
import io.kubernetes.client.openapi.apis.AppsV1Api;
import io.kubernetes.client.openapi.models.V1Deployment;
import io.kubernetes.client.openapi.models.V1DeploymentStatus;
import io.kubernetes.client.openapi.models.V1ObjectMeta;
import io.kubernetes.client.openapi.models.V1Scale;
import io.kubernetes.client.openapi.models.V1ScaleSpec;
import org.apache.shenyu.admin.config.properties.DeploymentProperties;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.scaler.dynamic.ScaleAction;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.stereotype.Component;

import java.util.Objects;
import java.util.Optional;
import java.util.function.BooleanSupplier;
import java.util.function.Predicate;

/**
 * Enforces single-writer ownership, replica clamping, Deployment readiness gates, optimistic locking,
 * and write fencing for Kubernetes Deployment scaling updates.
 */
@Component
public class KubernetesScaler {

    private static final Logger LOG = LoggerFactory.getLogger(KubernetesScaler.class);

    private final AppsV1Api appsV1Api;

    private final DeploymentProperties deploymentProperties;

    private final ScaleProperties scaleProperties;

    private final ActiveStreamsScaleDownGuard activeStreamsScaleDownGuard;

    private final ThreadLocal<Predicate<BooleanSupplier>> activeWriteGate = new ThreadLocal<>();

    public KubernetesScaler(final Optional<AppsV1Api> appsV1Api,
                            final DeploymentProperties deploymentProperties,
                            final ScaleProperties scaleProperties,
                            final ActiveStreamsScaleDownGuard activeStreamsScaleDownGuard) {
        this.appsV1Api = Objects.requireNonNull(appsV1Api, "appsV1Api must not be null").orElse(null);
        this.deploymentProperties = Objects.requireNonNull(deploymentProperties, "deploymentProperties must not be null");
        this.scaleProperties = Objects.requireNonNull(scaleProperties, "scaleProperties must not be null");
        this.activeStreamsScaleDownGuard = Objects.requireNonNull(
                activeStreamsScaleDownGuard, "activeStreamsScaleDownGuard must not be null");
    }

    /**
     * Execute a synchronous scaling pass with an active write fence bound to the calling thread,
     * so downstream scale actions do not require passing the gate through intermediate layers.
     *
     * @param writeGate fence wrapping Kubernetes scale writes
     * @param task synchronous evaluation task
     */
    public void runWithWriteGate(final Predicate<BooleanSupplier> writeGate, final Runnable task) {
        Objects.requireNonNull(task, "task must not be null");
        Predicate<BooleanSupplier> previous = activeWriteGate.get();
        if (Objects.nonNull(writeGate)) {
            activeWriteGate.set(writeGate);
        } else {
            activeWriteGate.remove();
        }
        try {
            task.run();
        } finally {
            if (Objects.nonNull(previous)) {
                activeWriteGate.set(previous);
            } else {
                activeWriteGate.remove();
            }
        }
    }

    /**
     * scale by action.
     *
     * @param action action
     * @return true when the scale request succeeds
     * @throws Exception when the current scale cannot be read on scale-up
     */
    public boolean scaleByAction(final ScaleAction action) throws Exception {
        return scaleByAction(action, null);
    }

    /**
     * Execute a scaling action using an explicit or thread-scoped write gate to fence in-flight writes
     * against concurrent policy switches or lifecycle shutdown.
     *
     * @param action action
     * @param writeGate optional explicit gate overriding any thread-scoped write gate
     * @return true when the scale request succeeds
     * @throws Exception when the current scale cannot be read on scale-up
     */
    public boolean scaleByAction(final ScaleAction action,
                                 final Predicate<BooleanSupplier> writeGate) throws Exception {
        if (Objects.isNull(action) || Objects.isNull(action.getActionType())) {
            LOG.warn("Ignoring null scale action or actionType");
            return false;
        }
        ScaleAction.ActionType actionType = action.getActionType();
        if (!isAdminControllerOwned("scale action " + actionType)) {
            return false;
        }
        if (Objects.isNull(appsV1Api)) {
            LOG.warn("kubernetes scale client is unavailable (scaling disabled or client creation failed),"
                    + " ignoring scale action {}", actionType);
            return false;
        }
        if (actionType == ScaleAction.ActionType.SCALE_DOWN) {
            return scaleDownWithDeploymentStatusGate(writeGate);
        }
        if (actionType == ScaleAction.ActionType.SCALE_UP) {
            return scaleUpBounded(writeGate);
        }
        LOG.warn("Ignoring unsupported scale action {}", actionType);
        return false;
    }

    /**
     * scale by number.
     *
     * @param replicaCount replicaCount
     * @return true when the scale request succeeds
     */
    public boolean scaleByNum(final int replicaCount) {
        if (!isAdminControllerOwned("scale to " + replicaCount + " replicas")) {
            return false;
        }
        if (Objects.isNull(appsV1Api)) {
            LOG.warn("kubernetes scale client is unavailable (scaling disabled or client creation failed),"
                    + " ignoring request to scale to {} replicas", replicaCount);
            return false;
        }
        int boundedReplicas = scaleProperties.clampExplicitReplicas(replicaCount);
        if (boundedReplicas != replicaCount) {
            LOG.info("Clamping requested replicas {} to {} within configured explicit bounds",
                    replicaCount, boundedReplicas);
        }
        return replaceDeploymentScale(boundedReplicas, null, null);
    }

    private boolean replaceDeploymentScale(final int boundedReplicas,
                                           final V1ObjectMeta expectedMetadata,
                                           final Predicate<BooleanSupplier> writeGate) {
        V1Scale scale = buildScalePayload(boundedReplicas, expectedMetadata);
        BooleanSupplier writeAction = () -> executeReplaceScale(scale);
        Predicate<BooleanSupplier> effectiveGate = Objects.nonNull(writeGate) ? writeGate : activeWriteGate.get();
        return Objects.nonNull(effectiveGate) ? effectiveGate.test(writeAction) : writeAction.getAsBoolean();
    }

    private V1Scale buildScalePayload(final int replicas, final V1ObjectMeta expectedMetadata) {
        V1ObjectMeta metadata = new V1ObjectMeta()
                .name(deploymentProperties.getName())
                .namespace(deploymentProperties.getNamespace());
        if (Objects.nonNull(expectedMetadata)) {
            metadata.resourceVersion(expectedMetadata.getResourceVersion())
                    .uid(expectedMetadata.getUid());
        }
        return new V1Scale()
                .apiVersion("autoscaling/v1")
                .kind("Scale")
                .metadata(metadata)
                .spec(new V1ScaleSpec().replicas(replicas));
    }

    private boolean executeReplaceScale(final V1Scale scale) {
        try {
            appsV1Api.replaceNamespacedDeploymentScale(
                    deploymentProperties.getName(),
                    deploymentProperties.getNamespace(),
                    scale,
                    // pretty
                    null,
                    // dryRun
                    null,
                    // fieldManager
                    null,
                    // fieldValidation
                    null
            );
            return true;
        } catch (ApiException e) {
            LOG.error("Failed to scale deployment {}/{}. status={}, message={}, body={}",
                    deploymentProperties.getNamespace(), deploymentProperties.getName(),
                    e.getCode(), e.getMessage(), e.getResponseBody());
            return false;
        }
    }

    private boolean scaleUpBounded(final Predicate<BooleanSupplier> writeGate) throws ApiException {
        V1Scale scale = appsV1Api.readNamespacedDeploymentScale(
                deploymentProperties.getName(),
                deploymentProperties.getNamespace(),
                null);
        V1ScaleSpec spec = Objects.nonNull(scale) ? scale.getSpec() : null;
        int currentReplicas = (Objects.nonNull(spec) && Objects.nonNull(spec.getReplicas()))
                ? spec.getReplicas()
                : 0;
        int max = scaleProperties.effectiveMaxReplicas();
        if (currentReplicas >= max) {
            LOG.info("Deployment {}/{} is already at maxReplicas ({}); skipping scale-up",
                    deploymentProperties.getNamespace(), deploymentProperties.getName(), max);
            return false;
        }
        V1ObjectMeta metadata = Objects.nonNull(scale) ? scale.getMetadata() : null;
        return replaceDeploymentScale(scaleProperties.clampDynamicReplicas(currentReplicas + 1), metadata, writeGate);
    }

    private boolean scaleDownWithDeploymentStatusGate(final Predicate<BooleanSupplier> writeGate) {
        V1Deployment deployment;
        try {
            deployment = appsV1Api.readNamespacedDeployment(
                    deploymentProperties.getName(),
                    deploymentProperties.getNamespace(),
                    null);
        } catch (ApiException e) {
            LOG.warn("Failed to read deployment status for {}/{}; skipping scale-down: {}",
                    deploymentProperties.getNamespace(), deploymentProperties.getName(), e.getMessage());
            return false;
        }
        if (!hasSpecReplicasAndStatus(deployment)) {
            LOG.warn("Deployment {}/{} spec.replicas or status is unavailable; skipping scale-down",
                    deploymentProperties.getNamespace(), deploymentProperties.getName());
            return false;
        }
        int currentReplicas = deployment.getSpec().getReplicas();
        if (!isDeploymentStableForScaleDown(deployment, currentReplicas)) {
            return false;
        }
        int min = scaleProperties.effectiveMinReplicas();
        if (currentReplicas <= min) {
            LOG.info("Deployment {}/{} is already at or below minReplicas ({}); skipping scale-down",
                    deploymentProperties.getNamespace(), deploymentProperties.getName(), min);
            return false;
        }
        if (!activeStreamsScaleDownGuard.isScaleDownAllowed(deployment, currentReplicas)) {
            return false;
        }
        return replaceDeploymentScale(Math.max(min, currentReplicas - 1), deployment.getMetadata(), writeGate);
    }

    private boolean hasSpecReplicasAndStatus(final V1Deployment deployment) {
        if (Objects.isNull(deployment) || Objects.isNull(deployment.getSpec())) {
            return false;
        }
        return Objects.nonNull(deployment.getSpec().getReplicas()) && Objects.nonNull(deployment.getStatus());
    }

    private boolean isDeploymentStableForScaleDown(final V1Deployment deployment, final int currentReplicas) {
        V1ObjectMeta metadata = deployment.getMetadata();
        V1DeploymentStatus status = deployment.getStatus();
        Long generation = Objects.nonNull(metadata) ? metadata.getGeneration() : null;
        Long observedGeneration = status.getObservedGeneration();
        if (Objects.nonNull(generation) && (Objects.isNull(observedGeneration) || observedGeneration < generation)) {
            LOG.info("Skipping scale-down for {}/{}: observedGeneration={} < generation={}",
                    deploymentProperties.getNamespace(), deploymentProperties.getName(), observedGeneration, generation);
            return false;
        }
        int statusReplicas = defaultZero(status.getReplicas());
        int updatedReplicas = defaultZero(status.getUpdatedReplicas());
        int readyReplicas = defaultZero(status.getReadyReplicas());
        int unavailableReplicas = defaultZero(status.getUnavailableReplicas());
        if (statusReplicas > currentReplicas || updatedReplicas < currentReplicas) {
            LOG.info("Skipping scale-down for {}/{}: deployment transition in progress (spec={}, status={}, updated={}, ready={}, unavailable={})",
                    deploymentProperties.getNamespace(), deploymentProperties.getName(),
                    currentReplicas, statusReplicas, updatedReplicas, readyReplicas, unavailableReplicas);
            return false;
        }
        if (readyReplicas < currentReplicas || unavailableReplicas > 0) {
            LOG.warn("Skipping scale-down for {}/{}: deployment has unready or unavailable pods (spec={}, status={}, updated={}, ready={}, unavailable={})",
                    deploymentProperties.getNamespace(), deploymentProperties.getName(),
                    currentReplicas, statusReplicas, updatedReplicas, readyReplicas, unavailableReplicas);
            return false;
        }
        return true;
    }

    private boolean isAdminControllerOwned(final String operation) {
        if (!scaleProperties.isAdminManaged()) {
            LOG.info("Kubernetes scaling controller mode is {}; ignoring Admin {}",
                    scaleProperties.resolveControllerMode(), operation);
            return false;
        }
        return true;
    }

    private int defaultZero(final Integer value) {
        return Objects.nonNull(value) ? value : 0;
    }
}

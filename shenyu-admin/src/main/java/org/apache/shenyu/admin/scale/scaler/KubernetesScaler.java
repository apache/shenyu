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

import io.kubernetes.client.openapi.ApiClient;
import io.kubernetes.client.openapi.ApiException;
import io.kubernetes.client.openapi.apis.AppsV1Api;
import io.kubernetes.client.openapi.apis.CoreV1Api;
import io.kubernetes.client.openapi.models.V1Deployment;
import io.kubernetes.client.openapi.models.V1DeploymentStatus;
import io.kubernetes.client.openapi.models.V1ObjectMeta;
import io.kubernetes.client.openapi.models.V1Scale;
import io.kubernetes.client.openapi.models.V1ScaleSpec;
import org.apache.shenyu.admin.config.properties.DeploymentProperties;
import org.apache.shenyu.admin.scale.config.ScaleControllerMode;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.scaler.dynamic.ScaleAction;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.function.BooleanSupplier;
import java.util.function.Predicate;

@Component
public class KubernetesScaler {

    private static final Logger LOG = LoggerFactory.getLogger(KubernetesScaler.class);

    private final AppsV1Api appsV1Api;

    private final DeploymentProperties deploymentProperties;

    private final ScaleProperties scaleProperties;

    private final boolean deriveDiscoveryFallback;

    private volatile DeploymentPodDiscovery podDiscovery;

    public KubernetesScaler(final Optional<AppsV1Api> appsV1Api,
                            final DeploymentProperties deploymentProperties,
                            final ScaleProperties scaleProperties) {
        this(appsV1Api.orElse(null), null, true, deploymentProperties, scaleProperties);
    }

    @Autowired
    public KubernetesScaler(final Optional<AppsV1Api> appsV1Api,
                            final Optional<DeploymentPodDiscovery> podDiscovery,
                            final DeploymentProperties deploymentProperties,
                            final ScaleProperties scaleProperties) {
        this(appsV1Api.orElse(null), podDiscovery.orElse(null), false, deploymentProperties, scaleProperties);
    }

    private KubernetesScaler(final AppsV1Api appsV1Api,
                             final DeploymentPodDiscovery podDiscovery,
                             final boolean deriveDiscoveryFallback,
                             final DeploymentProperties deploymentProperties,
                             final ScaleProperties scaleProperties) {
        this.appsV1Api = appsV1Api;
        this.podDiscovery = podDiscovery;
        this.deriveDiscoveryFallback = deriveDiscoveryFallback;
        this.deploymentProperties = deploymentProperties;
        this.scaleProperties = scaleProperties;
    }

    private static CoreV1Api deriveCoreV1Api(final AppsV1Api api) {
        ApiClient apiClient = Objects.nonNull(api) ? api.getApiClient() : null;
        return Objects.nonNull(apiClient) ? new CoreV1Api(apiClient) : null;
    }

    /**
     * scale by action.
     *
     * @param action action
     * @return true when the scale request succeeds
     * @throws Exception when the current scale cannot be read on scale-up
     */
    public boolean scaleByAction(final ScaleAction action) throws Exception {
        return scaleByAction(action, null, null);
    }

    /**
     * Execute a scaling action using an optional write gate to fence in-flight writes
     * against concurrent policy switches or lifecycle shutdown.
     *
     * @param action action
     * @param writeGate optional gate wrapping the final Kubernetes scale write
     * @return true when the scale request succeeds
     * @throws Exception when the current scale cannot be read on scale-up
     */
    public boolean scaleByAction(final ScaleAction action, final Predicate<BooleanSupplier> writeGate) throws Exception {
        return scaleByAction(action, writeGate, null);
    }

    /**
     * Execute a scaling action using an optional write gate and an optional pre-write
     * Deployment-owned Pod guard evaluated outside {@code writeGate} before scale-down.
     *
     * @param action action
     * @param writeGate optional gate wrapping the final Kubernetes scale write
     * @param scaleDownPodGuard optional guard verified against active Deployment Pod names before scale-down
     * @return true when the scale request succeeds
     * @throws Exception when the current scale cannot be read on scale-up
     */
    public boolean scaleByAction(final ScaleAction action,
                                 final Predicate<BooleanSupplier> writeGate,
                                 final Predicate<Set<String>> scaleDownPodGuard) throws Exception {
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
            return scaleDownWithDeploymentStatusGate(writeGate, scaleDownPodGuard);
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
        int boundedReplicas = clampExplicitReplicas(replicaCount);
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
        return Objects.nonNull(writeGate) ? writeGate.test(writeAction) : writeAction.getAsBoolean();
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
        int max = maxReplicas();
        if (currentReplicas >= max) {
            LOG.info("Deployment {}/{} is already at maxReplicas ({}); skipping scale-up",
                    deploymentProperties.getNamespace(), deploymentProperties.getName(), max);
            return false;
        }
        V1ObjectMeta metadata = Objects.nonNull(scale) ? scale.getMetadata() : null;
        return replaceDeploymentScale(clampDynamicReplicas(currentReplicas + 1), metadata, writeGate);
    }

    private boolean scaleDownWithDeploymentStatusGate(final Predicate<BooleanSupplier> writeGate,
                                                      final Predicate<Set<String>> scaleDownPodGuard) {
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
        if (Objects.isNull(deployment) || Objects.isNull(deployment.getSpec())
                || Objects.isNull(deployment.getSpec().getReplicas())
                || Objects.isNull(deployment.getStatus())) {
            LOG.warn("Deployment {}/{} spec.replicas or status is unavailable; skipping scale-down",
                    deploymentProperties.getNamespace(), deploymentProperties.getName());
            return false;
        }
        int currentReplicas = deployment.getSpec().getReplicas();
        if (!isDeploymentStableForScaleDown(deployment, currentReplicas)) {
            return false;
        }
        int min = minReplicas();
        if (currentReplicas <= min) {
            LOG.info("Deployment {}/{} is already at or below minReplicas ({}); skipping scale-down",
                    deploymentProperties.getNamespace(), deploymentProperties.getName(), min);
            return false;
        }
        if (Objects.nonNull(scaleDownPodGuard)) {
            DeploymentPodDiscovery discovery = resolvePodDiscovery();
            if (Objects.isNull(discovery)) {
                LOG.warn("Pod discovery is unavailable for {}/{}; skipping scale-down",
                        deploymentProperties.getNamespace(), deploymentProperties.getName());
                return false;
            }
            Optional<Set<String>> expectedPods = discovery.listPodNamesForScaleDown(deployment, currentReplicas);
            if (expectedPods.isEmpty() || !scaleDownPodGuard.test(expectedPods.get())) {
                return false;
            }
        }
        return replaceDeploymentScale(Math.max(min, currentReplicas - 1), deployment.getMetadata(), writeGate);
    }

    private DeploymentPodDiscovery resolvePodDiscovery() {
        DeploymentPodDiscovery existing = podDiscovery;
        if (Objects.nonNull(existing) || !deriveDiscoveryFallback) {
            return existing;
        }
        synchronized (this) {
            if (Objects.isNull(podDiscovery)) {
                podDiscovery = new DeploymentPodDiscovery(
                        Optional.ofNullable(appsV1Api),
                        Optional.ofNullable(deriveCoreV1Api(appsV1Api)),
                        deploymentProperties,
                        scaleProperties);
            }
            return podDiscovery;
        }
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
        if (Objects.isNull(scaleProperties)) {
            LOG.info("Kubernetes scaling properties are unavailable; ignoring Admin {}", operation);
            return false;
        }
        ScaleControllerMode mode = scaleProperties.resolveControllerMode();
        if (mode != ScaleControllerMode.ADMIN) {
            LOG.info("Kubernetes scaling controller mode is {}; ignoring Admin {}", mode, operation);
            return false;
        }
        return true;
    }

    private int clampExplicitReplicas(final int replicaCount) {
        return Objects.nonNull(scaleProperties)
                ? scaleProperties.clampExplicitReplicas(replicaCount)
                : Math.max(ScaleProperties.DEFAULT_MIN_REPLICAS, replicaCount);
    }

    private int clampDynamicReplicas(final int replicaCount) {
        return Math.min(maxReplicas(), Math.max(minReplicas(), replicaCount));
    }

    private int minReplicas() {
        return Objects.nonNull(scaleProperties)
                ? scaleProperties.effectiveMinReplicas()
                : ScaleProperties.DEFAULT_MIN_REPLICAS;
    }

    private int maxReplicas() {
        return Objects.nonNull(scaleProperties)
                ? scaleProperties.effectiveMaxReplicas()
                : ScaleProperties.DEFAULT_MAX_REPLICAS;
    }

    private int defaultZero(final Integer value) {
        return Objects.nonNull(value) ? value : 0;
    }
}

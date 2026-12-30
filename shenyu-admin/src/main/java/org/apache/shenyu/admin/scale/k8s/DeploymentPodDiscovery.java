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

package org.apache.shenyu.admin.scale.k8s;

import io.kubernetes.client.openapi.ApiException;
import io.kubernetes.client.openapi.apis.AppsV1Api;
import io.kubernetes.client.openapi.apis.CoreV1Api;
import io.kubernetes.client.openapi.models.V1Deployment;
import io.kubernetes.client.openapi.models.V1LabelSelector;
import io.kubernetes.client.openapi.models.V1LabelSelectorRequirement;
import io.kubernetes.client.openapi.models.V1ListMeta;
import io.kubernetes.client.openapi.models.V1ObjectMeta;
import io.kubernetes.client.openapi.models.V1OwnerReference;
import io.kubernetes.client.openapi.models.V1Pod;
import io.kubernetes.client.openapi.models.V1PodList;
import io.kubernetes.client.openapi.models.V1PodStatus;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.config.properties.DeploymentProperties;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.monitor.RateLimitedWarnLogger;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

import java.time.Clock;
import java.time.Instant;
import java.time.OffsetDateTime;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;

/**
 * Discovers non-terminal Kubernetes Pods owned by the target gateway Deployment,
 * caching results within an evaluation tick and filtering by label selector,
 * controller ReplicaSet ownerReference, and terminal phase.
 */
@Component
public class DeploymentPodDiscovery {

    private static final Logger LOG = LoggerFactory.getLogger(DeploymentPodDiscovery.class);

    private static final int MAX_POD_LIST_PAGES = 100;

    private static final int POD_LIST_PAGE_LIMIT = 500;

    private static final String PHASE_SUCCEEDED = "Succeeded";

    private static final String PHASE_FAILED = "Failed";

    private static final String POD_TEMPLATE_HASH_LABEL = "pod-template-hash";

    private static final String OWNER_KIND_REPLICASET = "ReplicaSet";

    private static final String OP_IN = "In";

    private static final String OP_NOT_IN = "NotIn";

    private static final String OP_EXISTS = "Exists";

    private static final String OP_DOES_NOT_EXIST = "DoesNotExist";

    private static final String WARN_KEY_MISSING_CLIENT = "missing-client";

    private static final String WARN_KEY_MISSING_SCALE_DOWN_CLIENT = "missing-scale-down-client";

    private static final String WARN_KEY_READ_DEPLOYMENT = "read-deployment";

    private static final String WARN_KEY_LIST_FAILED = "list-pods-failed";

    private final AppsV1Api appsV1Api;

    private final CoreV1Api coreV1Api;

    private final DeploymentProperties deploymentProperties;

    private final ScaleProperties scaleProperties;

    private final RateLimitedWarnLogger warnLogger;

    private final ThreadLocal<RoundState> currentRound = new ThreadLocal<>();

    @Autowired
    public DeploymentPodDiscovery(final Optional<AppsV1Api> appsV1Api,
                                  final Optional<CoreV1Api> coreV1Api,
                                  final DeploymentProperties deploymentProperties,
                                  final ScaleProperties scaleProperties) {
        this(appsV1Api, coreV1Api, deploymentProperties, scaleProperties, Clock.systemUTC());
    }

    DeploymentPodDiscovery(final Optional<AppsV1Api> appsV1Api,
                           final Optional<CoreV1Api> coreV1Api,
                           final DeploymentProperties deploymentProperties,
                           final ScaleProperties scaleProperties,
                           final Clock clock) {
        this.appsV1Api = Objects.requireNonNull(appsV1Api, "appsV1Api must not be null").orElse(null);
        this.coreV1Api = Objects.requireNonNull(coreV1Api, "coreV1Api must not be null").orElse(null);
        this.deploymentProperties = Objects.requireNonNull(deploymentProperties, "deploymentProperties must not be null");
        this.scaleProperties = Objects.requireNonNull(scaleProperties, "scaleProperties must not be null");
        this.warnLogger = new RateLimitedWarnLogger(
                LOG, Objects.nonNull(clock) ? clock : Clock.systemUTC(), RateLimitedWarnLogger.DEFAULT_WARN_INTERVAL);
    }

    /**
     * Open a per-tick discovery cache scope on the current evaluation thread so repeated
     * rule queries share at most one Pod list call.
     *
     * @return closeable scope handle
     */
    public RoundScope openRoundScope() {
        RoundState previous = currentRound.get();
        currentRound.set(new RoundState());
        return () -> {
            if (Objects.isNull(previous)) {
                currentRound.remove();
            } else {
                currentRound.set(previous);
            }
        };
    }

    /**
     * Resolve non-terminal Pods owned by the target Deployment (retaining Pods
     * in graceful termination so query scope matches short-name regex matching),
     * reusing any snapshot already fetched in the current round scope.
     *
     * @return Pod snapshot with {@link LookupStatus#OK} or {@link LookupStatus#UNAVAILABLE}
     */
    public PodSnapshot listActivePodsForQuery() {
        RoundState roundState = currentRoundState();
        if (Objects.nonNull(roundState) && Objects.nonNull(roundState.snapshot)) {
            return roundState.snapshot;
        }
        return fetchPodsForQuery();
    }

    /**
     * Freshly enumerate all non-terminal Kubernetes Pods owned by the given Deployment without
     * reusing or updating any {@link RoundScope} cache. Carries raw {@code deletionTimestamp}
     * facts so callers own termination-grace and replica-completeness policy.
     *
     * @param deployment freshly read target Deployment
     * @return owned Pods snapshot with {@link LookupStatus#OK} or {@link LookupStatus#UNAVAILABLE}
     */
    public OwnedPodsSnapshot listOwnedPodsFresh(final V1Deployment deployment) {
        if (Objects.isNull(deployment)) {
            return OwnedPodsSnapshot.unavailable();
        }
        if (!scaleProperties.isAdminManaged() || Objects.isNull(coreV1Api)) {
            warnLogger.warn(WARN_KEY_MISSING_SCALE_DOWN_CLIENT,
                    "Cannot list Pods for scale-down check on {}/{}: Admin scaling ownership or CoreV1Api (requires pods/list RBAC) is unavailable",
                    deploymentProperties.getNamespace(), deploymentProperties.getName());
            return OwnedPodsSnapshot.unavailable();
        }
        warnLogger.clear(WARN_KEY_MISSING_SCALE_DOWN_CLIENT);
        return enumerateOwnedPodFacts(deployment);
    }

    private PodSnapshot fetchPodsForQuery() {
        if (!scaleProperties.isAdminManaged() || Objects.isNull(appsV1Api) || Objects.isNull(coreV1Api)) {
            warnLogger.warn(WARN_KEY_MISSING_CLIENT,
                    "Cannot list Pods for {}/{}: Admin scaling ownership or CoreV1Api (requires pods/list RBAC) is unavailable",
                    deploymentProperties.getNamespace(), deploymentProperties.getName());
            return PodSnapshot.unavailable();
        }
        warnLogger.clear(WARN_KEY_MISSING_CLIENT);
        V1Deployment deployment = readDeployment();
        if (Objects.isNull(deployment)) {
            PodSnapshot unavailable = PodSnapshot.unavailable();
            cacheRoundSnapshot(unavailable);
            return unavailable;
        }
        PodSnapshot snapshot = enumerateOwnedPods(deployment);
        cacheRoundSnapshot(snapshot);
        return snapshot;
    }

    private void cacheRoundSnapshot(final PodSnapshot snapshot) {
        RoundState roundState = currentRoundState();
        if (Objects.nonNull(roundState)) {
            roundState.snapshot = snapshot;
        }
    }

    private V1Deployment readDeployment() {
        try {
            V1Deployment deployment = appsV1Api.readNamespacedDeployment(
                    deploymentProperties.getName(),
                    deploymentProperties.getNamespace(),
                    null);
            warnLogger.clear(WARN_KEY_READ_DEPLOYMENT);
            return deployment;
        } catch (ApiException e) {
            warnLogger.warn(WARN_KEY_READ_DEPLOYMENT,
                    "Failed to read Deployment {}/{} for Pod discovery (status={}): {}",
                    deploymentProperties.getNamespace(), deploymentProperties.getName(), e.getCode(), e.getMessage());
            return null;
        }
    }

    private PodSnapshot enumerateOwnedPods(final V1Deployment deployment) {
        OwnedPodsSnapshot facts = enumerateOwnedPodFacts(deployment);
        if (facts.status() != LookupStatus.OK) {
            return PodSnapshot.unavailable();
        }
        Set<String> activePodNames = new TreeSet<>();
        for (OwnedPod pod : facts.ownedPods()) {
            activePodNames.add(pod.name());
        }
        return new PodSnapshot(LookupStatus.OK, Collections.unmodifiableSet(activePodNames));
    }

    private OwnedPodsSnapshot enumerateOwnedPodFacts(final V1Deployment deployment) {
        String labelSelector = Objects.nonNull(deployment.getSpec())
                ? formatLabelSelector(deployment.getSpec().getSelector())
                : null;
        if (StringUtils.isBlank(labelSelector)) {
            warnLogger.warn(WARN_KEY_LIST_FAILED,
                    "Deployment {}/{} has empty or unsupported spec.selector; cannot enumerate owned Pods",
                    deploymentProperties.getNamespace(), deploymentProperties.getName());
            return OwnedPodsSnapshot.unavailable();
        }
        return collectOwnedPodSnapshot(labelSelector);
    }

    private OwnedPodsSnapshot collectOwnedPodSnapshot(final String labelSelector) {
        List<OwnedPod> ownedPods = new ArrayList<>();
        String continueToken = null;
        for (int page = 0; page < MAX_POD_LIST_PAGES; page++) {
            V1PodList podList = listPodsPage(labelSelector, continueToken);
            if (Objects.isNull(podList) || !appendOwnedPods(podList.getItems(), ownedPods)) {
                return OwnedPodsSnapshot.unavailable();
            }
            String nextToken = nextContinueToken(podList.getMetadata());
            if (StringUtils.isBlank(nextToken)) {
                warnLogger.clear(WARN_KEY_LIST_FAILED);
                return new OwnedPodsSnapshot(LookupStatus.OK, Collections.unmodifiableList(ownedPods));
            }
            if (Objects.equals(continueToken, nextToken)) {
                warnLogger.warn(WARN_KEY_LIST_FAILED,
                        "Kubernetes listNamespacedPod returned duplicate continue token for {}/{}; aborting",
                        deploymentProperties.getNamespace(), deploymentProperties.getName());
                return OwnedPodsSnapshot.unavailable();
            }
            continueToken = nextToken;
        }
        warnLogger.warn(WARN_KEY_LIST_FAILED,
                "Exceeded {} Pod list pages for {}/{}; aborting incomplete Pod enumeration",
                MAX_POD_LIST_PAGES, deploymentProperties.getNamespace(), deploymentProperties.getName());
        return OwnedPodsSnapshot.unavailable();
    }

    private static String nextContinueToken(final V1ListMeta listMeta) {
        String nextToken = Objects.nonNull(listMeta) ? listMeta.getContinue() : null;
        return StringUtils.isBlank(nextToken) ? null : nextToken;
    }

    private V1PodList listPodsPage(final String labelSelector, final String continueToken) {
        try {
            return coreV1Api.listNamespacedPod(
                    deploymentProperties.getNamespace(),
                    null,
                    null,
                    continueToken,
                    null,
                    labelSelector,
                    POD_LIST_PAGE_LIMIT,
                    null,
                    null,
                    null,
                    null,
                    null);
        } catch (ApiException e) {
            warnLogger.warn(WARN_KEY_LIST_FAILED,
                    "Failed to list Pods for {}/{} (labelSelector='{}', status={}). Ensure Admin ServiceAccount has pods/list RBAC in namespace {}: {}",
                    deploymentProperties.getNamespace(), deploymentProperties.getName(), labelSelector,
                    e.getCode(), deploymentProperties.getNamespace(), e.getMessage());
            return null;
        }
    }

    private boolean appendOwnedPods(final List<V1Pod> pods, final List<OwnedPod> ownedPods) {
        if (Objects.isNull(pods)) {
            warnLogger.warn(WARN_KEY_LIST_FAILED,
                    "Kubernetes listNamespacedPod returned null items list for {}/{}; aborting",
                    deploymentProperties.getNamespace(), deploymentProperties.getName());
            return false;
        }
        String deploymentName = deploymentProperties.getName();
        for (V1Pod pod : pods) {
            if (!isOwnedByDeployment(pod, deploymentName) || isTerminalPod(pod)) {
                continue;
            }
            String podName = Objects.nonNull(pod.getMetadata()) ? pod.getMetadata().getName() : null;
            if (StringUtils.isBlank(podName)) {
                warnLogger.warn(WARN_KEY_LIST_FAILED,
                        "Encountered owned Pod without metadata.name in namespace {}; aborting incomplete Pod list",
                        deploymentProperties.getNamespace());
                return false;
            }
            OffsetDateTime deletionTimestamp = pod.getMetadata().getDeletionTimestamp();
            ownedPods.add(new OwnedPod(podName, Objects.nonNull(deletionTimestamp) ? deletionTimestamp.toInstant() : null));
        }
        return true;
    }

    private static boolean isOwnedByDeployment(final V1Pod pod, final String deploymentName) {
        V1ObjectMeta metadata = Objects.nonNull(pod) ? pod.getMetadata() : null;
        if (!hasRequiredOwnerMetadata(metadata, deploymentName)) {
            return false;
        }
        String templateHash = metadata.getLabels().get(POD_TEMPLATE_HASH_LABEL);
        return StringUtils.isNotBlank(templateHash)
                && hasMatchingReplicaSetOwner(metadata.getOwnerReferences(), deploymentName + "-" + templateHash);
    }

    private static boolean hasRequiredOwnerMetadata(final V1ObjectMeta metadata, final String deploymentName) {
        return Objects.nonNull(metadata)
                && Objects.nonNull(metadata.getLabels())
                && Objects.nonNull(metadata.getOwnerReferences())
                && StringUtils.isNotBlank(deploymentName);
    }

    private static boolean hasMatchingReplicaSetOwner(final List<V1OwnerReference> owners,
                                                      final String replicaSetName) {
        for (V1OwnerReference owner : owners) {
            if (isMatchingReplicaSetOwner(owner, replicaSetName)) {
                return true;
            }
        }
        return false;
    }

    private static boolean isMatchingReplicaSetOwner(final V1OwnerReference owner, final String replicaSetName) {
        if (Objects.isNull(owner) || !Boolean.TRUE.equals(owner.getController())) {
            return false;
        }
        return OWNER_KIND_REPLICASET.equals(owner.getKind())
                && replicaSetName.equals(owner.getName());
    }

    private static boolean isTerminalPod(final V1Pod pod) {
        V1PodStatus status = Objects.nonNull(pod) ? pod.getStatus() : null;
        String phase = Objects.nonNull(status) ? status.getPhase() : null;
        return PHASE_SUCCEEDED.equals(phase) || PHASE_FAILED.equals(phase);
    }

    private static String formatLabelSelector(final V1LabelSelector selector) {
        if (Objects.isNull(selector)) {
            return null;
        }
        List<String> parts = new ArrayList<>();
        if (!appendMatchLabels(selector.getMatchLabels(), parts)
                || !appendMatchExpressions(selector.getMatchExpressions(), parts)) {
            return null;
        }
        return parts.isEmpty() ? null : String.join(",", parts);
    }

    private static boolean appendMatchLabels(final Map<String, String> matchLabels, final List<String> parts) {
        if (Objects.isNull(matchLabels) || matchLabels.isEmpty()) {
            return true;
        }
        for (Map.Entry<String, String> entry : new TreeMap<>(matchLabels).entrySet()) {
            if (StringUtils.isBlank(entry.getKey()) || Objects.isNull(entry.getValue())) {
                return false;
            }
            parts.add(entry.getKey() + "=" + entry.getValue());
        }
        return true;
    }

    private static boolean appendMatchExpressions(final List<V1LabelSelectorRequirement> expressions,
                                                  final List<String> parts) {
        if (Objects.isNull(expressions) || expressions.isEmpty()) {
            return true;
        }
        for (V1LabelSelectorRequirement req : expressions) {
            String formatted = formatRequirement(req);
            if (Objects.isNull(formatted)) {
                return false;
            }
            parts.add(formatted);
        }
        return true;
    }

    private static String formatRequirement(final V1LabelSelectorRequirement req) {
        if (Objects.isNull(req) || StringUtils.isBlank(req.getKey()) || StringUtils.isBlank(req.getOperator())) {
            return null;
        }
        String key = req.getKey();
        return switch (req.getOperator()) {
            case OP_EXISTS -> key;
            case OP_DOES_NOT_EXIST -> "!" + key;
            case OP_IN -> formatSetRequirement(key, " in (", req.getValues());
            case OP_NOT_IN -> formatSetRequirement(key, " notin (", req.getValues());
            default -> null;
        };
    }

    private static String formatSetRequirement(final String key, final String operatorToken, final List<String> values) {
        if (Objects.isNull(values) || values.isEmpty()) {
            return null;
        }
        for (String value : values) {
            if (Objects.isNull(value)) {
                return null;
            }
        }
        return key + operatorToken + String.join(",", values) + ")";
    }

    private RoundState currentRoundState() {
        return currentRound.get();
    }

    /**
     * Outcome of a Deployment Pod discovery call.
     */
    public enum LookupStatus {
        /** Deployment Pods were enumerated cleanly (possibly zero active Pods). */
        OK,
        /** Kubernetes lookup failed, RBAC was denied, or clients are unavailable. */
        UNAVAILABLE
    }

    /**
     * Result of enumerating Deployment-owned Pods for query matching.
     *
     * @param status lookup status
     * @param activePodNames sorted non-terminal owned Pod names (including terminating Pods)
     */
    public record PodSnapshot(LookupStatus status, Set<String> activePodNames) {

        private static PodSnapshot unavailable() {
            return new PodSnapshot(LookupStatus.UNAVAILABLE, Set.of());
        }
    }

    /**
     * Factual record for a non-terminal Deployment-owned Pod.
     *
     * @param name Kubernetes Pod name
     * @param deletionTimestamp raw {@code metadata.deletionTimestamp} as an {@link Instant}, or {@code null} when not terminating
     */
    public record OwnedPod(String name, Instant deletionTimestamp) {
    }

    /**
     * Result of freshly enumerating Deployment-owned non-terminal Pods with raw deletion metadata.
     *
     * @param status lookup status
     * @param ownedPods unmodifiable list of non-terminal owned Pods
     */
    public record OwnedPodsSnapshot(LookupStatus status, List<OwnedPod> ownedPods) {

        private static OwnedPodsSnapshot unavailable() {
            return new OwnedPodsSnapshot(LookupStatus.UNAVAILABLE, List.of());
        }
    }

    /**
     * Closeable evaluation-tick cache boundary.
     */
    @FunctionalInterface
    public interface RoundScope extends AutoCloseable {

        @Override
        void close();
    }

    private static final class RoundState {

        private PodSnapshot snapshot;
    }
}

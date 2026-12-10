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
import org.apache.shenyu.admin.scale.config.ScaleControllerMode;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.time.OffsetDateTime;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Deque;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Discovers active Kubernetes Pods owned by the target gateway Deployment,
 * caching results within an evaluation tick and filtering by label selector,
 * ReplicaSet ownerReference, terminal phase, and bounded termination grace.
 */
@Component
public class DeploymentPodDiscovery {

    private static final Logger LOG = LoggerFactory.getLogger(DeploymentPodDiscovery.class);

    private static final int MAX_POD_LIST_PAGES = 100;

    private static final Duration TERMINATION_OVERDUE_SLACK = Duration.ofSeconds(60);

    private static final Duration WARN_INTERVAL = Duration.ofMinutes(5);

    private static final String PHASE_SUCCEEDED = "Succeeded";

    private static final String PHASE_FAILED = "Failed";

    private static final String POD_TEMPLATE_HASH_LABEL = "pod-template-hash";

    private static final String OWNER_KIND_REPLICASET = "ReplicaSet";

    private static final String OP_IN = "In";

    private static final String OP_NOT_IN = "NotIn";

    private static final String OP_EXISTS = "Exists";

    private static final String OP_DOES_NOT_EXIST = "DoesNotExist";

    private static final String WARN_KEY_MISSING_CLIENT = "missing-client";

    private static final String WARN_KEY_READ_DEPLOYMENT = "read-deployment";

    private static final String WARN_KEY_LIST_FAILED = "list-pods-failed";

    private static final String WARN_KEY_OVERDUE_PREFIX = "overdue:";

    private static final String WARN_KEY_REPLICA_MISMATCH = "replica-mismatch";

    private final AppsV1Api appsV1Api;

    private final CoreV1Api coreV1Api;

    private final DeploymentProperties deploymentProperties;

    private final ScaleProperties scaleProperties;

    private final Clock clock;

    private final ThreadLocal<Deque<RoundState>> roundStack = ThreadLocal.withInitial(ArrayDeque::new);

    private final ConcurrentHashMap<String, Instant> lastWarnedAt = new ConcurrentHashMap<>();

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
        this.appsV1Api = appsV1Api.orElse(null);
        this.coreV1Api = coreV1Api.orElse(null);
        this.deploymentProperties = deploymentProperties;
        this.scaleProperties = scaleProperties;
        this.clock = Objects.nonNull(clock) ? clock : Clock.systemUTC();
    }

    /**
     * Open a per-tick discovery cache scope on the current evaluation thread so repeated
     * rule queries and scale-down verification share at most one Pod list call.
     *
     * @return closeable scope handle
     */
    public RoundScope openRoundScope() {
        Deque<RoundState> stack = roundStack.get();
        stack.push(new RoundState());
        return () -> {
            if (!stack.isEmpty()) {
                stack.pop();
            }
            if (stack.isEmpty()) {
                roundStack.remove();
            }
        };
    }

    /**
     * Resolve active non-terminal, non-terminating Pods owned by the target Deployment for
     * PromQL query rewriting, reusing any snapshot already fetched in the current round scope.
     *
     * @return Pod snapshot with {@link LookupStatus#OK} or {@link LookupStatus#UNAVAILABLE}
     */
    public PodSnapshot listActivePodsForQuery() {
        RoundState roundState = currentRoundState();
        if (Objects.nonNull(roundState) && Objects.nonNull(roundState.snapshot)) {
            return roundState.snapshot;
        }
        PodSnapshot snapshot = fetchPodsForQuery();
        return Objects.nonNull(snapshot) ? snapshot : PodSnapshot.unavailable();
    }

    /**
     * Resolve expected active Deployment Pod names for pre-scale-down completeness verification,
     * reusing a cached snapshot only when the Deployment identity and {@code resourceVersion} match
     * the freshly read {@link V1Deployment}.
     *
     * @param deployment target Deployment read for scale-down status gating
     * @param expectedReplicas Deployment spec.replicas
     * @return unmodifiable set of owned active Pod names matching {@code expectedReplicas},
     *         or {@link Optional#empty()} when lookup failed, a Pod is actively terminating,
     *         or the active count does not match {@code expectedReplicas}
     */
    public Optional<Set<String>> listPodNamesForScaleDown(final V1Deployment deployment, final int expectedReplicas) {
        PodSnapshot snapshot = resolveScaleDownSnapshot(deployment);
        if (Objects.isNull(snapshot) || snapshot.status() != LookupStatus.OK) {
            return Optional.empty();
        }
        if (snapshot.hasBlockingTerminatingPod()) {
            LOG.info("Skipping scale-down for {}/{}: an owned Pod is still terminating within grace period",
                    deploymentProperties.getNamespace(), deploymentProperties.getName());
            return Optional.empty();
        }
        Set<String> names = snapshot.activePodNames();
        if (names.isEmpty() || names.size() != expectedReplicas) {
            warnRateLimited(WARN_KEY_REPLICA_MISMATCH,
                    "Deployment {}/{} owned active Pod count ({}) does not match spec.replicas ({}); skipping scale-down",
                    deploymentProperties.getNamespace(), deploymentProperties.getName(), names.size(), expectedReplicas);
            return Optional.empty();
        }
        clearWarnState(WARN_KEY_REPLICA_MISMATCH);
        return Optional.of(names);
    }

    private PodSnapshot resolveScaleDownSnapshot(final V1Deployment deployment) {
        if (Objects.isNull(deployment)) {
            return PodSnapshot.unavailable();
        }
        RoundState roundState = currentRoundState();
        DeploymentStamp freshStamp = DeploymentStamp.from(deployment);
        if (Objects.nonNull(roundState) && Objects.nonNull(roundState.snapshot)
                && Objects.nonNull(freshStamp) && freshStamp.equals(roundState.deploymentStamp)) {
            return roundState.snapshot;
        }
        PodSnapshot snapshot = enumerateOwnedPods(deployment);
        cacheRoundSnapshot(snapshot, freshStamp);
        return snapshot;
    }

    private PodSnapshot fetchPodsForQuery() {
        if (!isAdminOwned() || Objects.isNull(appsV1Api) || Objects.isNull(coreV1Api)) {
            warnRateLimited(WARN_KEY_MISSING_CLIENT,
                    "Cannot list Pods for {}/{}: Admin scaling ownership or CoreV1Api (requires pods/list RBAC) is unavailable",
                    deploymentProperties.getNamespace(), deploymentProperties.getName());
            return PodSnapshot.unavailable();
        }
        clearWarnState(WARN_KEY_MISSING_CLIENT);
        V1Deployment deployment = readDeployment();
        if (Objects.isNull(deployment)) {
            PodSnapshot unavailable = PodSnapshot.unavailable();
            cacheRoundSnapshot(unavailable, null);
            return unavailable;
        }
        PodSnapshot snapshot = enumerateOwnedPods(deployment);
        cacheRoundSnapshot(snapshot, DeploymentStamp.from(deployment));
        return snapshot;
    }

    private void cacheRoundSnapshot(final PodSnapshot snapshot, final DeploymentStamp stamp) {
        RoundState roundState = currentRoundState();
        if (Objects.nonNull(roundState)) {
            roundState.snapshot = snapshot;
            roundState.deploymentStamp = stamp;
        }
    }

    private V1Deployment readDeployment() {
        try {
            V1Deployment deployment = appsV1Api.readNamespacedDeployment(
                    deploymentProperties.getName(),
                    deploymentProperties.getNamespace(),
                    null);
            clearWarnState(WARN_KEY_READ_DEPLOYMENT);
            return deployment;
        } catch (ApiException e) {
            warnRateLimited(WARN_KEY_READ_DEPLOYMENT,
                    "Failed to read Deployment {}/{} for Pod discovery (status={}): {}",
                    deploymentProperties.getNamespace(), deploymentProperties.getName(), e.getCode(), e.getMessage());
            return null;
        }
    }

    private PodSnapshot enumerateOwnedPods(final V1Deployment deployment) {
        if (Objects.isNull(coreV1Api)) {
            warnRateLimited(WARN_KEY_MISSING_CLIENT,
                    "CoreV1Api client is unavailable for {}/{}; ensure pods/list RBAC is granted",
                    deploymentProperties.getNamespace(), deploymentProperties.getName());
            return PodSnapshot.unavailable();
        }
        clearWarnState(WARN_KEY_MISSING_CLIENT);
        String labelSelector = Objects.nonNull(deployment.getSpec())
                ? formatLabelSelector(deployment.getSpec().getSelector())
                : null;
        if (StringUtils.isBlank(labelSelector)) {
            warnRateLimited(WARN_KEY_LIST_FAILED,
                    "Deployment {}/{} has empty or unsupported spec.selector; cannot enumerate owned Pods",
                    deploymentProperties.getNamespace(), deploymentProperties.getName());
            return PodSnapshot.unavailable();
        }
        return collectOwnedPodSnapshot(labelSelector);
    }

    private PodSnapshot collectOwnedPodSnapshot(final String labelSelector) {
        PodScanState state = new PodScanState(clock.instant());
        lastWarnedAt.entrySet().removeIf(entry ->
                entry.getKey().startsWith(WARN_KEY_OVERDUE_PREFIX) && !entry.getValue().plus(WARN_INTERVAL).isAfter(state.now));
        String continueToken = null;
        for (int page = 0; page < MAX_POD_LIST_PAGES; page++) {
            V1PodList podList = listPodsPage(labelSelector, continueToken);
            if (Objects.isNull(podList)) {
                return PodSnapshot.unavailable();
            }
            if (!appendOwnedPods(podList.getItems(), state)) {
                return PodSnapshot.unavailable();
            }
            String nextToken = nextContinueToken(podList.getMetadata(), continueToken);
            if (StringUtils.isBlank(nextToken)) {
                clearWarnState(WARN_KEY_LIST_FAILED);
                lastWarnedAt.keySet().removeIf(key -> key.startsWith(WARN_KEY_OVERDUE_PREFIX) && !state.seenOverdueKeys.contains(key));
                return new PodSnapshot(LookupStatus.OK, Collections.unmodifiableSet(state.activePodNames), state.blockingTerminating);
            }
            if (Objects.equals(continueToken, nextToken)) {
                warnRateLimited(WARN_KEY_LIST_FAILED,
                        "Kubernetes listNamespacedPod returned duplicate continue token for {}/{}; aborting",
                        deploymentProperties.getNamespace(), deploymentProperties.getName());
                return PodSnapshot.unavailable();
            }
            continueToken = nextToken;
        }
        warnRateLimited(WARN_KEY_LIST_FAILED,
                "Exceeded {} Pod list pages for {}/{}; aborting incomplete Pod enumeration",
                MAX_POD_LIST_PAGES, deploymentProperties.getNamespace(), deploymentProperties.getName());
        return PodSnapshot.unavailable();
    }

    private String nextContinueToken(final V1ListMeta listMeta, final String currentToken) {
        String nextToken = Objects.nonNull(listMeta) ? listMeta.getContinue() : null;
        return StringUtils.isBlank(nextToken) ? null : (Objects.equals(currentToken, nextToken) ? currentToken : nextToken);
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
                    null,
                    null,
                    null,
                    null,
                    null,
                    null);
        } catch (ApiException e) {
            warnRateLimited(WARN_KEY_LIST_FAILED,
                    "Failed to list Pods for {}/{} (labelSelector='{}', status={}). Ensure Admin ServiceAccount has pods/list RBAC in namespace {}: {}",
                    deploymentProperties.getNamespace(), deploymentProperties.getName(), labelSelector,
                    e.getCode(), deploymentProperties.getNamespace(), e.getMessage());
            return null;
        }
    }

    private boolean appendOwnedPods(final List<V1Pod> pods, final PodScanState state) {
        if (Objects.isNull(pods)) {
            return true;
        }
        String deploymentName = deploymentProperties.getName();
        for (V1Pod pod : pods) {
            if (!isOwnedByDeployment(pod, deploymentName) || isTerminalPod(pod)) {
                continue;
            }
            String podName = Objects.nonNull(pod.getMetadata()) ? pod.getMetadata().getName() : null;
            if (StringUtils.isBlank(podName)) {
                LOG.warn("Encountered owned Pod without metadata.name in namespace {}; aborting incomplete Pod list",
                        deploymentProperties.getNamespace());
                return false;
            }
            if (!classifyDeletionState(pod, podName, state)) {
                state.activePodNames.add(podName);
            }
        }
        return true;
    }

    private boolean classifyDeletionState(final V1Pod pod,
                                          final String podName,
                                          final PodScanState state) {
        OffsetDateTime deletionTimestamp = pod.getMetadata().getDeletionTimestamp();
        if (Objects.isNull(deletionTimestamp)) {
            return false;
        }
        // Kubernetes sets deletionTimestamp to deletion request time + terminationGracePeriodSeconds.
        if (!state.now.isAfter(deletionTimestamp.toInstant().plus(TERMINATION_OVERDUE_SLACK))) {
            state.blockingTerminating = true;
        } else {
            String overdueKey = WARN_KEY_OVERDUE_PREFIX + podName;
            state.seenOverdueKeys.add(overdueKey);
            warnRateLimited(overdueKey,
                    "Ignoring overdue terminating Pod {} for {}/{} (deletionTimestamp={}, slack={}s)",
                    podName, deploymentProperties.getNamespace(), deploymentProperties.getName(),
                    deletionTimestamp, TERMINATION_OVERDUE_SLACK.toSeconds());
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
        return Objects.nonNull(owner)
                && OWNER_KIND_REPLICASET.equals(owner.getKind())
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
            if (StringUtils.isBlank(value)) {
                return null;
            }
        }
        return key + operatorToken + String.join(",", values) + ")";
    }

    private boolean isAdminOwned() {
        return Objects.nonNull(scaleProperties)
                && scaleProperties.resolveControllerMode() == ScaleControllerMode.ADMIN;
    }

    private RoundState currentRoundState() {
        Deque<RoundState> stack = roundStack.get();
        return stack.isEmpty() ? null : stack.peek();
    }

    private void warnRateLimited(final String key, final String format, final Object... args) {
        Instant now = clock.instant();
        boolean[] logNow = new boolean[1];
        lastWarnedAt.compute(key, (ignored, prev) -> {
            if (Objects.isNull(prev) || !now.isBefore(prev.plus(WARN_INTERVAL))) {
                logNow[0] = true;
                return now;
            }
            return prev;
        });
        if (logNow[0]) {
            LOG.warn(format, args);
        }
    }

    private void clearWarnState(final String key) {
        lastWarnedAt.remove(key);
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
     * Result of enumerating Deployment-owned Pods.
     *
     * @param status lookup status
     * @param activePodNames sorted active non-terminal, non-terminating Pod names
     * @param hasBlockingTerminatingPod whether a non-overdue terminating Pod is present
     */
    public record PodSnapshot(LookupStatus status,
                              Set<String> activePodNames,
                              boolean hasBlockingTerminatingPod) {

        private static PodSnapshot unavailable() {
            return new PodSnapshot(LookupStatus.UNAVAILABLE, Set.of(), false);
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

    private record DeploymentStamp(String uid, String resourceVersion) {

        private static DeploymentStamp from(final V1Deployment deployment) {
            V1ObjectMeta metadata = Objects.nonNull(deployment) ? deployment.getMetadata() : null;
            String uid = Objects.nonNull(metadata) ? metadata.getUid() : null;
            String resourceVersion = Objects.nonNull(metadata) ? metadata.getResourceVersion() : null;
            if (StringUtils.isBlank(uid) || StringUtils.isBlank(resourceVersion)) {
                return null;
            }
            return new DeploymentStamp(uid, resourceVersion);
        }
    }

    private static final class RoundState {

        private DeploymentStamp deploymentStamp;

        private PodSnapshot snapshot;
    }

    private static final class PodScanState {

        private final Set<String> activePodNames = new TreeSet<>();

        private final Set<String> seenOverdueKeys = new HashSet<>();

        private final Instant now;

        private boolean blockingTerminating;

        private PodScanState(final Instant now) {
            this.now = now;
        }
    }
}

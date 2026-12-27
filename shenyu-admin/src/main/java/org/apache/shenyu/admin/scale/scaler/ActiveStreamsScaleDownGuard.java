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

import io.kubernetes.client.openapi.models.V1Deployment;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery.LookupStatus;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery.OwnedPod;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery.OwnedPodsSnapshot;
import org.apache.shenyu.admin.scale.monitor.MetricSampleGuards;
import org.apache.shenyu.admin.scale.monitor.RateLimitedWarnLogger;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.util.Collections;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.TreeSet;

/**
 * Guards dynamic Kubernetes scale-down operations against disrupting active gateway SSE/WebSocket streams.
 * Owns termination-grace classification, overdue-Pod exemption, replica-count matching, and telemetry gating.
 */
@Component
public class ActiveStreamsScaleDownGuard {

    private static final Logger LOG = LoggerFactory.getLogger(ActiveStreamsScaleDownGuard.class);

    private static final long TERMINATION_OVERDUE_SLACK_SECONDS = 60L;

    private static final Duration TERMINATION_OVERDUE_SLACK = Duration.ofSeconds(TERMINATION_OVERDUE_SLACK_SECONDS);

    private static final String WARN_KEY_OVERDUE_TERMINATING = "overdue-terminating";

    private static final String WARN_KEY_REPLICA_MISMATCH = "replica-mismatch";

    private static final String WARN_KEY_ACTIVE_STREAMS_UNAVAILABLE = "active-streams-unavailable";

    private static final String WARN_KEY_FUTURE_SKEW = "active-streams-future-skew";

    private final ScaleProperties scaleProperties;

    private final DeploymentPodDiscovery podDiscovery;

    private final ActiveStreamsTelemetryClient telemetryClient;

    private final Clock clock;

    private final RateLimitedWarnLogger warnLogger;

    @Autowired
    public ActiveStreamsScaleDownGuard(final ScaleProperties scaleProperties,
                                       final DeploymentPodDiscovery podDiscovery,
                                       final ActiveStreamsTelemetryClient telemetryClient) {
        this(scaleProperties, podDiscovery, telemetryClient, Clock.systemUTC());
    }

    public ActiveStreamsScaleDownGuard(final ScaleProperties scaleProperties,
                                       final DeploymentPodDiscovery podDiscovery,
                                       final ActiveStreamsTelemetryClient telemetryClient,
                                       final Clock clock) {
        this.scaleProperties = Objects.requireNonNull(scaleProperties, "scaleProperties must not be null");
        this.podDiscovery = Objects.requireNonNull(podDiscovery, "podDiscovery must not be null");
        this.telemetryClient = Objects.requireNonNull(telemetryClient, "telemetryClient must not be null");
        this.clock = Objects.nonNull(clock) ? clock : Clock.systemUTC();
        this.warnLogger = new RateLimitedWarnLogger(LOG, this.clock, RateLimitedWarnLogger.DEFAULT_WARN_INTERVAL);
    }

    /**
     * Verify whether dynamic scale-down of the given Deployment is allowed under the active-streams guard.
     *
     * @param deployment freshly read target Deployment
     * @param expectedReplicas Deployment {@code spec.replicas}
     * @return true when the guard is disabled or active streams are verified at or below threshold
     */
    public boolean isScaleDownAllowed(final V1Deployment deployment, final int expectedReplicas) {
        if (!scaleProperties.isBlockScaleDownWithActiveStreams()) {
            return true;
        }
        Instant now = clock.instant();
        Optional<Set<String>> expectedPods = resolveExpectedPods(deployment, expectedReplicas, now);
        if (expectedPods.isEmpty()) {
            return false;
        }
        MetricData activeStreams = telemetryClient.fetchCompleteActiveStreams(expectedPods.get());
        if (!isUsableSample(activeStreams, now)) {
            return false;
        }
        long maxAllowed = scaleProperties.effectiveMaxActiveStreamsForScaleDown();
        if (activeStreams.value() > maxAllowed) {
            LOG.debug("Skipping scale-down: active streams ({}) exceed threshold ({})", activeStreams.value(), maxAllowed);
            return false;
        }
        return true;
    }

    private Optional<Set<String>> resolveExpectedPods(final V1Deployment deployment,
                                                      final int expectedReplicas,
                                                      final Instant now) {
        OwnedPodsSnapshot snapshot = podDiscovery.listOwnedPodsFresh(deployment);
        if (Objects.isNull(snapshot) || snapshot.status() != LookupStatus.OK) {
            return Optional.empty();
        }
        Classification classification = classifyOwnedPods(snapshot, now);
        reportOverdueTerminatingPods(classification.overduePods());
        if (classification.blockingTerminating()) {
            LOG.debug("Skipping scale-down: an owned Pod is still terminating within grace period");
            return Optional.empty();
        }
        Set<String> activePods = classification.activePods();
        if (activePods.isEmpty() || activePods.size() != expectedReplicas) {
            warnLogger.warn(WARN_KEY_REPLICA_MISMATCH,
                    "Owned active Pod count ({}) does not match Deployment spec.replicas ({}); skipping scale-down",
                    activePods.size(), expectedReplicas);
            return Optional.empty();
        }
        warnLogger.clear(WARN_KEY_REPLICA_MISMATCH);
        return Optional.of(Collections.unmodifiableSet(activePods));
    }

    private static Classification classifyOwnedPods(final OwnedPodsSnapshot snapshot, final Instant now) {
        Set<String> activePods = new TreeSet<>();
        Set<String> overduePods = new TreeSet<>();
        boolean blockingTerminating = false;
        for (OwnedPod pod : snapshot.ownedPods()) {
            Instant deletionTimestamp = pod.deletionTimestamp();
            if (Objects.isNull(deletionTimestamp)) {
                activePods.add(pod.name());
            } else if (!now.isAfter(deletionTimestamp.plus(TERMINATION_OVERDUE_SLACK))) {
                blockingTerminating = true;
            } else {
                overduePods.add(pod.name());
            }
        }
        return new Classification(activePods, overduePods, blockingTerminating);
    }

    private void reportOverdueTerminatingPods(final Set<String> overduePods) {
        if (overduePods.isEmpty()) {
            warnLogger.clear(WARN_KEY_OVERDUE_TERMINATING);
            return;
        }
        warnLogger.warn(WARN_KEY_OVERDUE_TERMINATING,
                "Ignoring overdue terminating Pod(s) {} during scale-down verification (slack={}s)",
                overduePods, TERMINATION_OVERDUE_SLACK_SECONDS);
    }

    private boolean isUsableSample(final MetricData activeStreams, final Instant now) {
        if (Objects.isNull(activeStreams)) {
            warnLogger.warn(WARN_KEY_ACTIVE_STREAMS_UNAVAILABLE,
                    "Active stream telemetry is unavailable or incomplete; skipping scale-down");
            return false;
        }
        if (MetricSampleGuards.isFutureSkewed(activeStreams, now)) {
            warnLogger.warn(WARN_KEY_FUTURE_SKEW,
                    "Metric {} sample time {} is more than {}ms ahead of Admin clock {};"
                            + " check clock sync between Admin and Prometheus",
                    activeStreams.metricName(), activeStreams.sampleTime(), MetricSampleGuards.MAX_FUTURE_SKEW_MS, now);
        } else {
            warnLogger.clear(WARN_KEY_FUTURE_SKEW);
        }
        if (MetricSampleGuards.isDegraded(activeStreams, now, scaleProperties)) {
            warnLogger.warn(WARN_KEY_ACTIVE_STREAMS_UNAVAILABLE,
                    "Active stream telemetry is degraded (stale, future-skewed, or warned); skipping scale-down");
            return false;
        }
        warnLogger.clear(WARN_KEY_ACTIVE_STREAMS_UNAVAILABLE);
        return true;
    }

    private record Classification(Set<String> activePods,
                                  Set<String> overduePods,
                                  boolean blockingTerminating) {
    }
}

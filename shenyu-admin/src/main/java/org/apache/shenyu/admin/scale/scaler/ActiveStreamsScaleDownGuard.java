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
import org.apache.shenyu.admin.scale.collector.PrometheusMetricsProvider;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery;
import org.apache.shenyu.admin.scale.monitor.MetricSampleGuards;
import org.apache.shenyu.admin.scale.monitor.RateLimitedWarnLogger;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

import java.time.Clock;
import java.time.Instant;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;

/**
 * Guards Kubernetes scale-down operations against disrupting active gateway SSE/WebSocket streams.
 */
@Component
public class ActiveStreamsScaleDownGuard {

    private static final Logger LOG = LoggerFactory.getLogger(ActiveStreamsScaleDownGuard.class);

    private static final String WARN_KEY_ACTIVE_STREAMS_UNAVAILABLE = "active-streams-unavailable";

    private final ScaleProperties scaleProperties;

    private final DeploymentPodDiscovery podDiscovery;

    private final PrometheusMetricsProvider metricsProvider;

    private final Clock clock;

    private final RateLimitedWarnLogger warnLogger;

    @Autowired
    public ActiveStreamsScaleDownGuard(final ScaleProperties scaleProperties,
                                       final DeploymentPodDiscovery podDiscovery,
                                       final PrometheusMetricsProvider metricsProvider) {
        this(scaleProperties, podDiscovery, metricsProvider, Clock.systemUTC());
    }

    public ActiveStreamsScaleDownGuard(final ScaleProperties scaleProperties,
                                       final DeploymentPodDiscovery podDiscovery,
                                       final PrometheusMetricsProvider metricsProvider,
                                       final Clock clock) {
        this.scaleProperties = Objects.requireNonNull(scaleProperties, "scaleProperties must not be null");
        this.podDiscovery = Objects.requireNonNull(podDiscovery, "podDiscovery must not be null");
        this.metricsProvider = Objects.requireNonNull(metricsProvider, "metricsProvider must not be null");
        this.clock = Objects.nonNull(clock) ? clock : Clock.systemUTC();
        this.warnLogger = new RateLimitedWarnLogger(LOG, this.clock, RateLimitedWarnLogger.DEFAULT_WARN_INTERVAL);
    }

    /**
     * Verify whether scale-down of the given Deployment is allowed under the active-streams guard.
     *
     * @param deployment freshly read target Deployment
     * @param expectedReplicas Deployment spec.replicas
     * @return true when the guard is disabled or active streams are verified at or below threshold
     */
    public boolean isScaleDownAllowed(final V1Deployment deployment, final int expectedReplicas) {
        if (!scaleProperties.isBlockScaleDownWithActiveStreams()) {
            return true;
        }
        Optional<Set<String>> expectedPods = podDiscovery.listPodNamesForScaleDown(deployment, expectedReplicas);
        if (expectedPods.isEmpty()) {
            return false;
        }
        MetricData activeStreams = metricsProvider.getCompleteActiveStreamsData(expectedPods.get());
        if (!isUsableSample(activeStreams)) {
            return false;
        }
        long maxAllowed = scaleProperties.effectiveMaxActiveStreamsForScaleDown();
        if (activeStreams.value() > maxAllowed) {
            LOG.debug("Skipping scale-down: active streams ({}) exceed threshold ({})", activeStreams.value(), maxAllowed);
            return false;
        }
        return true;
    }

    private boolean isUsableSample(final MetricData activeStreams) {
        Instant now = clock.instant();
        if (Objects.isNull(activeStreams)) {
            warnLogger.warn(WARN_KEY_ACTIVE_STREAMS_UNAVAILABLE,
                    "Active stream telemetry is unavailable or incomplete; skipping scale-down");
            return false;
        }
        MetricSampleGuards.warnIfFutureSkewed(LOG, activeStreams, now);
        if (MetricSampleGuards.isDegraded(activeStreams, now, scaleProperties)) {
            warnLogger.warn(WARN_KEY_ACTIVE_STREAMS_UNAVAILABLE,
                    "Active stream telemetry is degraded (stale, future-skewed, or warned); skipping scale-down");
            return false;
        }
        warnLogger.clear(WARN_KEY_ACTIVE_STREAMS_UNAVAILABLE);
        return true;
    }
}

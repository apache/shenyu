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

package org.apache.shenyu.admin.scale.config;

import org.apache.commons.lang3.StringUtils;
import org.springframework.boot.context.properties.ConfigurationProperties;
import org.springframework.stereotype.Component;

import java.util.Objects;

@Component
@ConfigurationProperties(prefix = "shenyu.k8s.scale")
public class ScaleProperties {

    public static final int DEFAULT_MIN_REPLICAS = 1;

    public static final int DEFAULT_MAX_REPLICAS = 20;

    public static final long DEFAULT_SCALE_UP_STABILIZATION_MS = 60_000L;

    public static final long DEFAULT_SCALE_DOWN_STABILIZATION_MS = 300_000L;

    public static final long DEFAULT_STARTUP_GRACE_MS = 120_000L;

    public static final long DEFAULT_MAX_METRIC_STALENESS_MS = 60_000L;

    private boolean enabled;

    private ScaleControllerMode controller;

    private long monitorInterval;

    private int poolSize;

    private int minReplicas = DEFAULT_MIN_REPLICAS;

    private int maxReplicas;

    private long scaleUpStabilizationMs = DEFAULT_SCALE_UP_STABILIZATION_MS;

    private long scaleDownStabilizationMs = DEFAULT_SCALE_DOWN_STABILIZATION_MS;

    private long startupGraceMs = DEFAULT_STARTUP_GRACE_MS;

    private long maxMetricStalenessMs = DEFAULT_MAX_METRIC_STALENESS_MS;

    private SourceFreshnessMode sourceFreshnessMode = SourceFreshnessMode.BEST_EFFORT;

    private boolean blockScaleDownWithActiveStreams;

    private long maxActiveStreamsForScaleDown;

    private String activeStreamsQuery;

    /**
     * Resolve effective controller ownership mode. When {@link #controller} is omitted,
     * derives {@link ScaleControllerMode#ADMIN} when {@code enabled=true} and
     * {@link ScaleControllerMode#DISABLED} otherwise.
     *
     * @return resolved controller mode
     */
    public ScaleControllerMode resolveControllerMode() {
        if (Objects.nonNull(controller)) {
            return controller;
        }
        return enabled ? ScaleControllerMode.ADMIN : ScaleControllerMode.DISABLED;
    }

    /**
     * Get the effective lower replica bound (at least 1).
     *
     * @return effective minimum replicas
     */
    public int effectiveMinReplicas() {
        return Math.max(DEFAULT_MIN_REPLICAS, minReplicas);
    }

    /**
     * Whether an explicit upper replica bound is configured (> 0). When false, dynamic scaling uses
     * {@link #DEFAULT_MAX_REPLICAS} while explicit fixed and time-window policies are uncapped above {@link #effectiveMinReplicas()}.
     *
     * @return true when {@code maxReplicas > 0}
     */
    public boolean hasExplicitMaxReplicas() {
        return maxReplicas > 0;
    }

    /**
     * Get the effective upper replica bound for dynamic scaling (at least {@link #effectiveMinReplicas()},
     * defaulting to {@link #DEFAULT_MAX_REPLICAS} when {@code maxReplicas <= 0}).
     *
     * @return effective maximum replicas
     */
    public int effectiveMaxReplicas() {
        int configured = maxReplicas > 0 ? maxReplicas : DEFAULT_MAX_REPLICAS;
        return Math.max(effectiveMinReplicas(), configured);
    }

    /**
     * Clamp an explicit fixed or time-window replica target to {@code >= effectiveMinReplicas()},
     * applying {@link #effectiveMaxReplicas()} only when {@code maxReplicas > 0} is explicitly configured.
     *
     * @param replicaCount requested replica count
     * @return clamped replica count
     */
    public int clampExplicitReplicas(final int replicaCount) {
        int atLeastMin = Math.max(effectiveMinReplicas(), replicaCount);
        return hasExplicitMaxReplicas() ? Math.min(effectiveMaxReplicas(), atLeastMin) : atLeastMin;
    }

    /**
     * Get the effective non-negative active-stream threshold for scale-down.
     *
     * @return non-negative threshold
     */
    public long effectiveMaxActiveStreamsForScaleDown() {
        return Math.max(0L, maxActiveStreamsForScaleDown);
    }

    /**
     * isEnabled.
     *
     * @return boolean
     */
    public boolean isEnabled() {
        return enabled;
    }

    /**
     * setEnabled.
     *
     * @param enabled enabled
     */
    public void setEnabled(final boolean enabled) {
        this.enabled = enabled;
    }

    /**
     * getController.
     *
     * @return configured controller mode, or null when derived from {@code enabled}
     */
    public ScaleControllerMode getController() {
        return controller;
    }

    /**
     * setController.
     *
     * @param controller controller ownership mode
     */
    public void setController(final ScaleControllerMode controller) {
        this.controller = controller;
    }

    /**
     * getMonitorInterval.
     *
     * @return long
     */
    public long getMonitorInterval() {
        return monitorInterval;
    }

    /**
     * setMonitorInterval.
     *
     * @param monitorInterval monitorInterval
     */
    public void setMonitorInterval(final long monitorInterval) {
        this.monitorInterval = monitorInterval;
    }

    /**
     * getPoolSize.
     *
     * @return int
     */
    public int getPoolSize() {
        return poolSize;
    }

    /**
     * setPoolSize.
     *
     * @param poolSize poolSize
     */
    public void setPoolSize(final int poolSize) {
        this.poolSize = poolSize;
    }

    /**
     * getMinReplicas.
     *
     * @return minimum replicas
     */
    public int getMinReplicas() {
        return minReplicas;
    }

    /**
     * setMinReplicas.
     *
     * @param minReplicas minimum replicas
     */
    public void setMinReplicas(final int minReplicas) {
        this.minReplicas = minReplicas;
    }

    /**
     * getMaxReplicas.
     *
     * @return maximum replicas
     */
    public int getMaxReplicas() {
        return maxReplicas;
    }

    /**
     * setMaxReplicas.
     *
     * @param maxReplicas maximum replicas
     */
    public void setMaxReplicas(final int maxReplicas) {
        this.maxReplicas = maxReplicas;
    }

    /**
     * getScaleUpStabilizationMs.
     *
     * @return scale-up stabilization window in milliseconds
     */
    public long getScaleUpStabilizationMs() {
        return scaleUpStabilizationMs;
    }

    /**
     * setScaleUpStabilizationMs.
     *
     * @param scaleUpStabilizationMs scale-up stabilization window in milliseconds
     */
    public void setScaleUpStabilizationMs(final long scaleUpStabilizationMs) {
        this.scaleUpStabilizationMs = scaleUpStabilizationMs;
    }

    /**
     * getScaleDownStabilizationMs.
     *
     * @return scale-down stabilization window in milliseconds
     */
    public long getScaleDownStabilizationMs() {
        return scaleDownStabilizationMs;
    }

    /**
     * setScaleDownStabilizationMs.
     *
     * @param scaleDownStabilizationMs scale-down stabilization window in milliseconds
     */
    public void setScaleDownStabilizationMs(final long scaleDownStabilizationMs) {
        this.scaleDownStabilizationMs = scaleDownStabilizationMs;
    }

    /**
     * getStartupGraceMs.
     *
     * @return cold-start grace window in milliseconds
     */
    public long getStartupGraceMs() {
        return startupGraceMs;
    }

    /**
     * setStartupGraceMs.
     *
     * @param startupGraceMs cold-start grace window in milliseconds
     */
    public void setStartupGraceMs(final long startupGraceMs) {
        this.startupGraceMs = startupGraceMs;
    }

    /**
     * getMaxMetricStalenessMs.
     *
     * @return maximum metric staleness in milliseconds
     */
    public long getMaxMetricStalenessMs() {
        return maxMetricStalenessMs;
    }

    /**
     * setMaxMetricStalenessMs.
     *
     * @param maxMetricStalenessMs maximum metric staleness in milliseconds
     */
    public void setMaxMetricStalenessMs(final long maxMetricStalenessMs) {
        this.maxMetricStalenessMs = maxMetricStalenessMs;
    }

    /**
     * getSourceFreshnessMode.
     *
     * @return source freshness mode, never null
     */
    public SourceFreshnessMode getSourceFreshnessMode() {
        return Objects.nonNull(sourceFreshnessMode) ? sourceFreshnessMode : SourceFreshnessMode.BEST_EFFORT;
    }

    /**
     * setSourceFreshnessMode.
     *
     * @param sourceFreshnessMode source freshness mode
     */
    public void setSourceFreshnessMode(final SourceFreshnessMode sourceFreshnessMode) {
        this.sourceFreshnessMode = sourceFreshnessMode;
    }

    /**
     * isBlockScaleDownWithActiveStreams.
     *
     * @return whether active streams veto scale-down
     */
    public boolean isBlockScaleDownWithActiveStreams() {
        return blockScaleDownWithActiveStreams;
    }

    /**
     * setBlockScaleDownWithActiveStreams.
     *
     * @param blockScaleDownWithActiveStreams whether active streams veto scale-down
     */
    public void setBlockScaleDownWithActiveStreams(final boolean blockScaleDownWithActiveStreams) {
        this.blockScaleDownWithActiveStreams = blockScaleDownWithActiveStreams;
    }

    /**
     * getMaxActiveStreamsForScaleDown.
     *
     * @return maximum tolerated active streams during scale-down
     */
    public long getMaxActiveStreamsForScaleDown() {
        return maxActiveStreamsForScaleDown;
    }

    /**
     * setMaxActiveStreamsForScaleDown.
     *
     * @param maxActiveStreamsForScaleDown maximum tolerated active streams during scale-down
     */
    public void setMaxActiveStreamsForScaleDown(final long maxActiveStreamsForScaleDown) {
        this.maxActiveStreamsForScaleDown = maxActiveStreamsForScaleDown;
    }

    /**
     * Whether a custom {@code activeStreamsQuery} override is configured.
     * When {@code false} (null/blank), Admin runs built-in per-Pod completeness verification.
     *
     * @return true when a non-blank custom active-streams query is configured
     */
    public boolean hasCustomActiveStreamsQuery() {
        return StringUtils.isNotBlank(activeStreamsQuery);
    }

    /**
     * getActiveStreamsQuery.
     *
     * @return PromQL query template for active streams
     */
    public String getActiveStreamsQuery() {
        return activeStreamsQuery;
    }

    /**
     * setActiveStreamsQuery.
     *
     * @param activeStreamsQuery PromQL query template for active streams
     */
    public void setActiveStreamsQuery(final String activeStreamsQuery) {
        this.activeStreamsQuery = activeStreamsQuery;
    }
}

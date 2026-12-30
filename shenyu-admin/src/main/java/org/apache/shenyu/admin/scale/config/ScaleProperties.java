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
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.boot.context.properties.ConfigurationProperties;
import org.springframework.core.env.Environment;
import org.springframework.stereotype.Component;

import java.util.Locale;
import java.util.Objects;

/**
 * Kubernetes scaling configuration and single-writer ownership resolution.
 */
@Component
@ConfigurationProperties(prefix = "shenyu.k8s.scale")
public class ScaleProperties {

    public static final int DEFAULT_MIN_REPLICAS = 1;

    public static final int DEFAULT_MAX_REPLICAS = 20;

    public static final long DEFAULT_SCALE_UP_STABILIZATION_MS = 60_000L;

    public static final long DEFAULT_SCALE_DOWN_STABILIZATION_MS = 300_000L;

    public static final long DEFAULT_STARTUP_GRACE_MS = 120_000L;

    public static final long DEFAULT_MAX_METRIC_STALENESS_MS = 60_000L;

    private static final Logger LOG = LoggerFactory.getLogger(ScaleProperties.class);

    private static final String CONTROLLER_PROPERTY = "shenyu.k8s.scale.controller";

    private static final String ENABLED_PROPERTY = "shenyu.k8s.scale.enabled";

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

    private SourceFreshnessMode sourceFreshnessMode = SourceFreshnessMode.OFF;

    private boolean blockScaleDownWithActiveStreams;

    private long maxActiveStreamsForScaleDown;

    /**
     * Resolve effective controller ownership mode using bound properties when present, or the
     * Spring environment directly before configuration properties binding runs.
     *
     * @param properties optional bound properties
     * @param environment Spring environment
     * @return resolved controller mode
     */
    public static ScaleControllerMode resolveControllerMode(final ScaleProperties properties,
                                                            final Environment environment) {
        if (Objects.nonNull(properties)) {
            return properties.resolveControllerMode();
        }
        if (Objects.isNull(environment)) {
            return ScaleControllerMode.DISABLED;
        }
        String raw = environment.getProperty(CONTROLLER_PROPERTY);
        if (StringUtils.isBlank(raw)) {
            boolean enabledFlag = Boolean.TRUE.equals(environment.getProperty(ENABLED_PROPERTY, Boolean.class, Boolean.FALSE));
            return enabledFlag ? ScaleControllerMode.ADMIN : ScaleControllerMode.DISABLED;
        }
        try {
            return ScaleControllerMode.valueOf(raw.trim().toUpperCase(Locale.ROOT));
        } catch (IllegalArgumentException ex) {
            LOG.warn("Invalid {} value '{}'; disabling Admin Kubernetes scaling", CONTROLLER_PROPERTY, raw);
            return ScaleControllerMode.DISABLED;
        }
    }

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
     * Whether ShenYu Admin owns Kubernetes Deployment replica writes.
     *
     * @return true only when resolved mode is {@link ScaleControllerMode#ADMIN}
     */
    public boolean isAdminManaged() {
        return resolveControllerMode() == ScaleControllerMode.ADMIN;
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
     * Whether an explicit upper replica bound is configured (&gt; 0). When false, dynamic scaling uses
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
     * Clamp a dynamic scaling target between {@link #effectiveMinReplicas()} and {@link #effectiveMaxReplicas()}.
     *
     * @param replicaCount requested dynamic replica count
     * @return clamped replica count
     */
    public int clampDynamicReplicas(final int replicaCount) {
        return Math.min(effectiveMaxReplicas(), Math.max(effectiveMinReplicas(), replicaCount));
    }

    /**
     * Get the effective non-negative active-stream threshold for scale-down.
     *
     * @return non-negative active-stream ceiling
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
     * @return scale-up stabilization cooldown in milliseconds
     */
    public long getScaleUpStabilizationMs() {
        return scaleUpStabilizationMs;
    }

    /**
     * setScaleUpStabilizationMs.
     *
     * @param scaleUpStabilizationMs scale-up stabilization cooldown in milliseconds
     */
    public void setScaleUpStabilizationMs(final long scaleUpStabilizationMs) {
        this.scaleUpStabilizationMs = scaleUpStabilizationMs;
    }

    /**
     * getScaleDownStabilizationMs.
     *
     * @return scale-down stabilization cooldown in milliseconds
     */
    public long getScaleDownStabilizationMs() {
        return scaleDownStabilizationMs;
    }

    /**
     * setScaleDownStabilizationMs.
     *
     * @param scaleDownStabilizationMs scale-down stabilization cooldown in milliseconds
     */
    public void setScaleDownStabilizationMs(final long scaleDownStabilizationMs) {
        this.scaleDownStabilizationMs = scaleDownStabilizationMs;
    }

    /**
     * getStartupGraceMs.
     *
     * @return cold-start and post-scale-up grace window in milliseconds
     */
    public long getStartupGraceMs() {
        return startupGraceMs;
    }

    /**
     * setStartupGraceMs.
     *
     * @param startupGraceMs cold-start and post-scale-up grace window in milliseconds
     */
    public void setStartupGraceMs(final long startupGraceMs) {
        this.startupGraceMs = startupGraceMs;
    }

    /**
     * getMaxMetricStalenessMs.
     *
     * @return maximum tolerated Prometheus response staleness in milliseconds
     */
    public long getMaxMetricStalenessMs() {
        return maxMetricStalenessMs;
    }

    /**
     * setMaxMetricStalenessMs.
     *
     * @param maxMetricStalenessMs maximum tolerated Prometheus response staleness in milliseconds
     */
    public void setMaxMetricStalenessMs(final long maxMetricStalenessMs) {
        this.maxMetricStalenessMs = maxMetricStalenessMs;
    }

    /**
     * getSourceFreshnessMode.
     *
     * @return rule-metric source freshness mode, defaulting to {@link SourceFreshnessMode#OFF}
     */
    public SourceFreshnessMode getSourceFreshnessMode() {
        return Objects.nonNull(sourceFreshnessMode) ? sourceFreshnessMode : SourceFreshnessMode.OFF;
    }

    /**
     * setSourceFreshnessMode.
     *
     * @param sourceFreshnessMode rule-metric source freshness mode
     */
    public void setSourceFreshnessMode(final SourceFreshnessMode sourceFreshnessMode) {
        this.sourceFreshnessMode = sourceFreshnessMode;
    }

    /**
     * isBlockScaleDownWithActiveStreams.
     *
     * @return whether active streams veto dynamic scale-down
     */
    public boolean isBlockScaleDownWithActiveStreams() {
        return blockScaleDownWithActiveStreams;
    }

    /**
     * setBlockScaleDownWithActiveStreams.
     *
     * @param blockScaleDownWithActiveStreams whether active streams veto dynamic scale-down
     */
    public void setBlockScaleDownWithActiveStreams(final boolean blockScaleDownWithActiveStreams) {
        this.blockScaleDownWithActiveStreams = blockScaleDownWithActiveStreams;
    }

    /**
     * getMaxActiveStreamsForScaleDown.
     *
     * @return configured active-stream ceiling for dynamic scale-down
     */
    public long getMaxActiveStreamsForScaleDown() {
        return maxActiveStreamsForScaleDown;
    }

    /**
     * setMaxActiveStreamsForScaleDown.
     *
     * @param maxActiveStreamsForScaleDown configured active-stream ceiling for dynamic scale-down
     */
    public void setMaxActiveStreamsForScaleDown(final long maxActiveStreamsForScaleDown) {
        this.maxActiveStreamsForScaleDown = maxActiveStreamsForScaleDown;
    }
}

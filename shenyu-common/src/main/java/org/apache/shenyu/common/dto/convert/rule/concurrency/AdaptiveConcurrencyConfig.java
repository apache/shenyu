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

package org.apache.shenyu.common.dto.convert.rule.concurrency;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.metrics.AdaptiveConcurrencyMetrics;

import java.util.Objects;

/**
 * Optional latency-based adaptive upstream concurrency control configuration for HTTP proxying.
 *
 * <p>Disabled by default so existing routes keep unchanged forwarding behavior. When set to
 * {@link Mode#OBSERVE}, the controller computes a recommended limit and exposes decision metrics
 * without rejecting traffic. When set to {@link Mode#ENFORCE}, attempts above the current limit
 * are rejected immediately with the configured overload status code.</p>
 */
public class AdaptiveConcurrencyConfig {

    /**
     * Default minimum concurrency limit.
     */
    public static final int DEFAULT_MIN_LIMIT = 4;

    /**
     * Default maximum concurrency limit.
     */
    public static final int DEFAULT_MAX_LIMIT = 256;

    /**
     * Default initial concurrency limit used at cold start and during sparse traffic.
     */
    public static final int DEFAULT_INITIAL_LIMIT = 20;

    /**
     * Upper bound accepted for {@code maxLimit}.
     */
    public static final int MAX_ALLOWED_LIMIT = 100_000;

    /**
     * Default sampling interval in milliseconds.
     */
    public static final long DEFAULT_SAMPLING_INTERVAL_MILLIS = 1000L;

    /**
     * Minimum sampling interval in milliseconds.
     */
    public static final long MIN_SAMPLING_INTERVAL_MILLIS = 100L;

    /**
     * Maximum sampling interval in milliseconds.
     */
    public static final long MAX_SAMPLING_INTERVAL_MILLIS = 60_000L;

    /**
     * Default minimum samples required before adjusting the limit in a window.
     */
    public static final int DEFAULT_MIN_SAMPLES = 20;

    /**
     * Maximum accepted {@code minSamples}.
     */
    public static final int MAX_ALLOWED_MIN_SAMPLES = 10_000;

    /**
     * Default number of evaluation windows between periodic baseline RTT probes (0 disables periodic probing).
     */
    public static final int DEFAULT_PROBE_INTERVAL_WINDOWS = 300;

    /**
     * Upper bound accepted for {@code probeIntervalWindows}.
     */
    public static final int MAX_ALLOWED_PROBE_INTERVAL_WINDOWS = 100_000;

    /**
     * Default Vegas lower queue threshold.
     */
    public static final int DEFAULT_ALPHA = 3;

    /**
     * Default Vegas upper queue threshold.
     */
    public static final int DEFAULT_BETA = 6;

    /**
     * Default multiplicative contraction factor on overload or drops.
     */
    public static final double DEFAULT_BACKOFF_RATIO = 0.8d;

    /**
     * Default drop-rate threshold that triggers overload contraction.
     */
    public static final double DEFAULT_DROP_RATIO_THRESHOLD = 0.05d;

    /**
     * Default HTTP status code returned on enforcement rejection (503 Service Unavailable).
     */
    public static final int DEFAULT_REJECT_STATUS_CODE = 503;

    /**
     * Alternate HTTP status code returned on enforcement rejection (429 Too Many Requests).
     */
    public static final int TOO_MANY_REQUESTS_STATUS_CODE = 429;

    /**
     * Maximum length for an explicit shared group name.
     */
    public static final int MAX_GROUP_NAME_LENGTH = 64;

    private String mode = Mode.DISABLED.name();

    private String group;

    private int minLimit = DEFAULT_MIN_LIMIT;

    private int maxLimit = DEFAULT_MAX_LIMIT;

    private Integer initialLimit;

    private long samplingIntervalMillis = DEFAULT_SAMPLING_INTERVAL_MILLIS;

    private int minSamples = DEFAULT_MIN_SAMPLES;

    private int probeIntervalWindows = DEFAULT_PROBE_INTERVAL_WINDOWS;

    private int alpha = DEFAULT_ALPHA;

    private int beta = DEFAULT_BETA;

    private double backoffRatio = DEFAULT_BACKOFF_RATIO;

    private double dropRatioThreshold = DEFAULT_DROP_RATIO_THRESHOLD;

    private int rejectStatusCode = DEFAULT_REJECT_STATUS_CODE;

    /**
     * Resolve the configured mode, defaulting to {@link Mode#DISABLED} when blank or unknown.
     *
     * @return the resolved mode
     */
    public Mode resolveMode() {
        return Mode.parse(mode);
    }

    /**
     * Resolve the effective initial limit clamped into {@code [minLimit, maxLimit]}.
     *
     * @return the resolved initial limit
     */
    public int resolveInitialLimit() {
        if (Objects.nonNull(initialLimit)) {
            return initialLimit;
        }
        return Math.min(maxLimit, Math.max(minLimit, DEFAULT_INITIAL_LIMIT));
    }

    /**
     * Whether this configuration is active ({@link Mode#OBSERVE} or {@link Mode#ENFORCE})
     * and semantically usable at runtime.
     *
     * @return true when the controller should run for matching requests
     */
    public boolean isUsable() {
        if (resolveMode() == Mode.DISABLED) {
            return false;
        }
        return hasValidBounds() && hasValidWindow() && hasValidVegasParameters() && hasValidRejectStatus();
    }

    private boolean hasValidBounds() {
        int effectiveInitial = resolveInitialLimit();
        boolean validRange = minLimit >= 1 && maxLimit >= minLimit && maxLimit <= MAX_ALLOWED_LIMIT;
        return validRange && effectiveInitial >= minLimit && effectiveInitial <= maxLimit;
    }

    private boolean hasValidWindow() {
        boolean validInterval = samplingIntervalMillis >= MIN_SAMPLING_INTERVAL_MILLIS
                && samplingIntervalMillis <= MAX_SAMPLING_INTERVAL_MILLIS;
        boolean validSamples = minSamples >= 1 && minSamples <= MAX_ALLOWED_MIN_SAMPLES;
        boolean validProbe = probeIntervalWindows >= 0
                && probeIntervalWindows <= MAX_ALLOWED_PROBE_INTERVAL_WINDOWS;
        return validInterval && validSamples && validProbe;
    }

    private boolean hasValidVegasParameters() {
        boolean validQueue = alpha >= 1 && beta >= alpha;
        boolean validBackoff = Double.isFinite(backoffRatio) && backoffRatio > 0.0d && backoffRatio < 1.0d;
        boolean validDrop = Double.isFinite(dropRatioThreshold) && dropRatioThreshold > 0.0d && dropRatioThreshold <= 1.0d;
        return validQueue && validBackoff && validDrop;
    }

    private boolean hasValidRejectStatus() {
        boolean validStatus = rejectStatusCode == DEFAULT_REJECT_STATUS_CODE
                || rejectStatusCode == TOO_MANY_REQUESTS_STATUS_CODE;
        return validStatus && !AdaptiveConcurrencyMetrics.OVERFLOW_GROUP.equals(group);
    }

    /**
     * Gets mode string.
     *
     * @return mode string
     */
    public String getMode() {
        return mode;
    }

    /**
     * Sets mode string.
     *
     * @param mode mode string
     */
    public void setMode(final String mode) {
        this.mode = mode;
    }

    /**
     * Gets optional shared upstream group name.
     *
     * @return group name or null
     */
    public String getGroup() {
        return group;
    }

    /**
     * Sets optional shared upstream group name.
     *
     * @param group group name
     */
    public void setGroup(final String group) {
        this.group = group;
    }

    /**
     * Gets minimum concurrency limit.
     *
     * @return minimum concurrency limit
     */
    public int getMinLimit() {
        return minLimit;
    }

    /**
     * Sets minimum concurrency limit.
     *
     * @param minLimit minimum concurrency limit
     */
    public void setMinLimit(final int minLimit) {
        this.minLimit = minLimit;
    }

    /**
     * Gets maximum concurrency limit.
     *
     * @return maximum concurrency limit
     */
    public int getMaxLimit() {
        return maxLimit;
    }

    /**
     * Sets maximum concurrency limit.
     *
     * @param maxLimit maximum concurrency limit
     */
    public void setMaxLimit(final int maxLimit) {
        this.maxLimit = maxLimit;
    }

    /**
     * Gets optional explicit initial limit.
     *
     * @return initial limit or null
     */
    public Integer getInitialLimit() {
        return initialLimit;
    }

    /**
     * Sets optional explicit initial limit.
     *
     * @param initialLimit initial limit
     */
    public void setInitialLimit(final Integer initialLimit) {
        this.initialLimit = initialLimit;
    }

    /**
     * Gets sampling interval in milliseconds.
     *
     * @return sampling interval in milliseconds
     */
    public long getSamplingIntervalMillis() {
        return samplingIntervalMillis;
    }

    /**
     * Sets sampling interval in milliseconds.
     *
     * @param samplingIntervalMillis sampling interval in milliseconds
     */
    public void setSamplingIntervalMillis(final long samplingIntervalMillis) {
        this.samplingIntervalMillis = samplingIntervalMillis;
    }

    /**
     * Gets minimum sample count per window.
     *
     * @return minimum samples
     */
    public int getMinSamples() {
        return minSamples;
    }

    /**
     * Sets minimum sample count per window.
     *
     * @param minSamples minimum samples
     */
    public void setMinSamples(final int minSamples) {
        this.minSamples = minSamples;
    }

    /**
     * Gets periodic baseline probe interval in evaluation windows (0 disables periodic probing).
     *
     * @return probe interval in windows
     */
    public int getProbeIntervalWindows() {
        return probeIntervalWindows;
    }

    /**
     * Sets periodic baseline probe interval in evaluation windows (0 disables periodic probing).
     *
     * @param probeIntervalWindows probe interval in windows
     */
    public void setProbeIntervalWindows(final int probeIntervalWindows) {
        this.probeIntervalWindows = probeIntervalWindows;
    }

    /**
     * Gets Vegas alpha threshold.
     *
     * @return alpha
     */
    public int getAlpha() {
        return alpha;
    }

    /**
     * Sets Vegas alpha threshold.
     *
     * @param alpha alpha
     */
    public void setAlpha(final int alpha) {
        this.alpha = alpha;
    }

    /**
     * Gets Vegas beta threshold.
     *
     * @return beta
     */
    public int getBeta() {
        return beta;
    }

    /**
     * Sets Vegas beta threshold.
     *
     * @param beta beta
     */
    public void setBeta(final int beta) {
        this.beta = beta;
    }

    /**
     * Gets multiplicative backoff ratio.
     *
     * @return backoff ratio
     */
    public double getBackoffRatio() {
        return backoffRatio;
    }

    /**
     * Sets multiplicative backoff ratio.
     *
     * @param backoffRatio backoff ratio
     */
    public void setBackoffRatio(final double backoffRatio) {
        this.backoffRatio = backoffRatio;
    }

    /**
     * Gets drop ratio threshold.
     *
     * @return drop ratio threshold
     */
    public double getDropRatioThreshold() {
        return dropRatioThreshold;
    }

    /**
     * Sets drop ratio threshold.
     *
     * @param dropRatioThreshold drop ratio threshold
     */
    public void setDropRatioThreshold(final double dropRatioThreshold) {
        this.dropRatioThreshold = dropRatioThreshold;
    }

    /**
     * Gets HTTP status code for enforcement rejections.
     *
     * @return HTTP status code
     */
    public int getRejectStatusCode() {
        return rejectStatusCode;
    }

    /**
     * Sets HTTP status code for enforcement rejections.
     *
     * @param rejectStatusCode HTTP status code
     */
    public void setRejectStatusCode(final int rejectStatusCode) {
        this.rejectStatusCode = rejectStatusCode;
    }

    @Override
    public boolean equals(final Object o) {
        if (this == o) {
            return true;
        }
        if (Objects.isNull(o) || getClass() != o.getClass()) {
            return false;
        }
        AdaptiveConcurrencyConfig that = (AdaptiveConcurrencyConfig) o;
        return sameLimitsAndWindow(that) && sameVegasAndIdentity(that);
    }

    private boolean sameLimitsAndWindow(final AdaptiveConcurrencyConfig that) {
        boolean sameLimits = minLimit == that.minLimit
                && maxLimit == that.maxLimit
                && Objects.equals(initialLimit, that.initialLimit);
        boolean sameWindow = samplingIntervalMillis == that.samplingIntervalMillis
                && minSamples == that.minSamples
                && probeIntervalWindows == that.probeIntervalWindows;
        return sameLimits && sameWindow;
    }

    private boolean sameVegasAndIdentity(final AdaptiveConcurrencyConfig that) {
        boolean sameVegas = alpha == that.alpha
                && beta == that.beta
                && Double.compare(backoffRatio, that.backoffRatio) == 0
                && Double.compare(dropRatioThreshold, that.dropRatioThreshold) == 0;
        boolean sameIdentity = rejectStatusCode == that.rejectStatusCode
                && Objects.equals(mode, that.mode)
                && Objects.equals(group, that.group);
        return sameVegas && sameIdentity;
    }

    @Override
    public int hashCode() {
        return Objects.hash(mode, group, minLimit, maxLimit, initialLimit, samplingIntervalMillis,
                minSamples, probeIntervalWindows, alpha, beta, backoffRatio, dropRatioThreshold, rejectStatusCode);
    }

    @Override
    public String toString() {
        return "AdaptiveConcurrencyConfig{"
                + "mode='" + mode + '\''
                + ", group='" + group + '\''
                + ", minLimit=" + minLimit
                + ", maxLimit=" + maxLimit
                + ", initialLimit=" + initialLimit
                + ", samplingIntervalMillis=" + samplingIntervalMillis
                + ", minSamples=" + minSamples
                + ", probeIntervalWindows=" + probeIntervalWindows
                + ", alpha=" + alpha
                + ", beta=" + beta
                + ", backoffRatio=" + backoffRatio
                + ", dropRatioThreshold=" + dropRatioThreshold
                + ", rejectStatusCode=" + rejectStatusCode
                + '}';
    }

    /**
     * Execution mode for adaptive upstream concurrency control.
     */
    public enum Mode {

        /**
         * Disabled; preserves existing routing and forwarding behavior.
         */
        DISABLED,

        /**
         * Observation only; computes recommended limit and records metrics without rejecting traffic.
         */
        OBSERVE,

        /**
         * Active enforcement; rejects attempts above the current limit immediately.
         */
        ENFORCE;

        /**
         * Parse mode strictly; returns {@link #DISABLED} when blank or unrecognized.
         *
         * @param value raw mode value
         * @return parsed mode
         */
        public static Mode parse(final String value) {
            if (StringUtils.isBlank(value)) {
                return DISABLED;
            }
            for (Mode candidate : values()) {
                if (candidate.name().equals(value)) {
                    return candidate;
                }
            }
            return DISABLED;
        }
    }
}

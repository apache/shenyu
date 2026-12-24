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

package org.apache.shenyu.admin.scale.monitor;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.scale.collector.PrometheusMetricsProvider;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.PrometheusProperties;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.config.SourceFreshnessMode;
import org.apache.shenyu.admin.scale.monitor.observer.RuleObservation;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

import java.time.Clock;
import java.time.Instant;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Evaluates companion PromQL source-age probes before dynamic scale-down proceeds.
 */
@Component
public class RuleSourceFreshnessGuard {

    private static final Logger LOG = LoggerFactory.getLogger(RuleSourceFreshnessGuard.class);

    private static final double MILLIS_PER_SECOND = 1000.0;

    private static final String WARN_KEY_MISSING_PROBE_PREFIX = "missing-freshness-probe:";

    private static final String WARN_KEY_PROBE_DEGRADED_PREFIX = "freshness-probe-degraded:";

    private static final String WARN_KEY_STALE_SOURCE_PREFIX = "stale-rule-source:";

    private static final String WARN_KEY_FUTURE_SKEW_PREFIX = "freshness-probe-future-skew:";

    private static final String WARN_KEY_INVALID_OBSERVATION = "invalid-rule-observation";

    private final PrometheusMetricsProvider metricsProvider;

    private final PrometheusProperties prometheusProperties;

    private final ScaleProperties scaleProperties;

    private final RateLimitedWarnLogger warnLogger;

    @Autowired
    public RuleSourceFreshnessGuard(final PrometheusMetricsProvider metricsProvider,
                                    final PrometheusProperties prometheusProperties,
                                    final ScaleProperties scaleProperties) {
        this(metricsProvider, prometheusProperties, scaleProperties, Clock.systemUTC());
    }

    public RuleSourceFreshnessGuard(final PrometheusMetricsProvider metricsProvider,
                                    final PrometheusProperties prometheusProperties,
                                    final ScaleProperties scaleProperties,
                                    final Clock clock) {
        this.metricsProvider = Objects.requireNonNull(metricsProvider, "metricsProvider must not be null");
        this.prometheusProperties = Objects.requireNonNull(prometheusProperties, "prometheusProperties must not be null");
        this.scaleProperties = Objects.requireNonNull(scaleProperties, "scaleProperties must not be null");
        this.warnLogger = new RateLimitedWarnLogger(
                LOG, Objects.nonNull(clock) ? clock : Clock.systemUTC(), RateLimitedWarnLogger.DEFAULT_WARN_INTERVAL);
    }

    /**
     * Check whether dynamic scale-down is allowed after verifying rule-metric source-age probes.
     *
     * @param observations enabled rule observations from the current monitoring tick
     * @param now current Admin clock instant
     * @return true when probes are disabled, skipped under policy, or all probed metrics are fresh
     */
    public boolean isScaleDownAllowed(final List<RuleObservation> observations, final Instant now) {
        long maxStalenessMs = scaleProperties.getMaxMetricStalenessMs();
        SourceFreshnessMode mode = scaleProperties.getSourceFreshnessMode();
        if (maxStalenessMs <= 0L || mode == SourceFreshnessMode.OFF) {
            return true;
        }
        if (Objects.isNull(observations) || observations.isEmpty()) {
            return true;
        }
        Set<String> metricNames = collectDistinctMetricNames(observations);
        if (Objects.isNull(metricNames)) {
            return false;
        }
        for (String metricName : metricNames) {
            if (!checkMetricFreshness(metricName, mode, maxStalenessMs, now)) {
                return false;
            }
        }
        return true;
    }

    private Set<String> collectDistinctMetricNames(final List<RuleObservation> observations) {
        Set<String> metricNames = new LinkedHashSet<>();
        for (RuleObservation observation : observations) {
            if (Objects.isNull(observation) || Objects.isNull(observation.rule())
                    || StringUtils.isBlank(observation.rule().getMetricName())) {
                warnLogger.warn(WARN_KEY_INVALID_OBSERVATION,
                        "Skipping scale-down: rule observation has missing metric name for source freshness verification");
                return null;
            }
            metricNames.add(observation.rule().getMetricName());
        }
        warnLogger.clear(WARN_KEY_INVALID_OBSERVATION);
        return metricNames;
    }

    private boolean checkMetricFreshness(final String metricName,
                                         final SourceFreshnessMode mode,
                                         final long maxStalenessMs,
                                         final Instant now) {
        if (!hasFreshnessProbe(metricName)) {
            return handleMissingProbe(metricName, mode);
        }
        MetricData probeSample = fetchProbeSample(metricName);
        if (!isUsableProbeSample(metricName, probeSample, now)) {
            return false;
        }
        if (!isProbeAgeWithinLimit(metricName, probeSample.value(), maxStalenessMs)) {
            return false;
        }
        clearMetricWarnings(metricName);
        return true;
    }

    private boolean handleMissingProbe(final String metricName, final SourceFreshnessMode mode) {
        String key = WARN_KEY_MISSING_PROBE_PREFIX + metricName;
        if (mode == SourceFreshnessMode.STRICT) {
            warnLogger.warn(key,
                    "Skipping scale-down under source-freshness-mode=strict: no freshness probe configured at"
                            + " shenyu.k8s.prometheus.freshness-queries.{}",
                    metricName);
            return false;
        }
        warnLogger.warn(key,
                "No freshness probe configured at shenyu.k8s.prometheus.freshness-queries.{};"
                        + " falling back to response timestamp check under source-freshness-mode=best-effort",
                metricName);
        warnLogger.clear(WARN_KEY_PROBE_DEGRADED_PREFIX + metricName);
        warnLogger.clear(WARN_KEY_STALE_SOURCE_PREFIX + metricName);
        warnLogger.clear(WARN_KEY_FUTURE_SKEW_PREFIX + metricName);
        return true;
    }

    private boolean isUsableProbeSample(final String metricName,
                                        final MetricData probeSample,
                                        final Instant now) {
        if (Objects.isNull(probeSample)) {
            warnLogger.warn(WARN_KEY_PROBE_DEGRADED_PREFIX + metricName,
                    "Skipping scale-down: source freshness probe for metric {} returned no usable sample", metricName);
            return false;
        }
        if (MetricSampleGuards.isFutureSkewed(probeSample, now)) {
            warnLogger.warn(WARN_KEY_FUTURE_SKEW_PREFIX + metricName,
                    "Freshness probe response time {} for metric {} is more than {}ms ahead of Admin clock {};"
                            + " check clock sync between Admin and Prometheus",
                    probeSample.sampleTime(), metricName, MetricSampleGuards.MAX_FUTURE_SKEW_MS, now);
        }
        if (MetricSampleGuards.isDegraded(probeSample, now, scaleProperties)) {
            warnLogger.warn(WARN_KEY_PROBE_DEGRADED_PREFIX + metricName,
                    "Skipping scale-down: source freshness probe for metric {} is degraded (stale, future-skewed, or warned)",
                    metricName);
            return false;
        }
        return true;
    }

    private boolean isProbeAgeWithinLimit(final String metricName,
                                          final double ageSeconds,
                                          final long maxStalenessMs) {
        if (!Double.isFinite(ageSeconds) || ageSeconds < 0.0D) {
            warnLogger.warn(WARN_KEY_PROBE_DEGRADED_PREFIX + metricName,
                    "Skipping scale-down: source freshness probe for metric {} returned invalid age {}s",
                    metricName, ageSeconds);
            return false;
        }
        double maxStalenessSeconds = maxStalenessMs / MILLIS_PER_SECOND;
        if (ageSeconds > maxStalenessSeconds) {
            warnLogger.warn(WARN_KEY_STALE_SOURCE_PREFIX + metricName,
                    "Skipping scale-down: oldest source sample for metric {} is {}s old (limit {}ms)."
                            + " For cAdvisor metrics (cpu_usage/memory_usage), enable track_timestamps_staleness: true"
                            + " on Prometheus >= 2.48.0, set max-metric-staleness-ms >= 2x scrape_interval,"
                            + " or remove shenyu.k8s.prometheus.freshness-queries.{} to opt out under best-effort",
                    metricName, ageSeconds, maxStalenessMs, metricName);
            return false;
        }
        return true;
    }

    private boolean hasFreshnessProbe(final String metricName) {
        Map<String, String> probes = prometheusProperties.getFreshnessQueries();
        return Objects.nonNull(probes) && StringUtils.isNotBlank(probes.get(metricName));
    }

    private MetricData fetchProbeSample(final String metricName) {
        try {
            return metricsProvider.getSourceFreshnessAgeSeconds(metricName);
        } catch (Exception ex) {
            warnLogger.warn(WARN_KEY_PROBE_DEGRADED_PREFIX + metricName,
                    "Failed to query source freshness probe for metric {}: {}", metricName, ex.getMessage());
            return null;
        }
    }

    private void clearMetricWarnings(final String metricName) {
        warnLogger.clear(WARN_KEY_MISSING_PROBE_PREFIX + metricName);
        warnLogger.clear(WARN_KEY_PROBE_DEGRADED_PREFIX + metricName);
        warnLogger.clear(WARN_KEY_STALE_SOURCE_PREFIX + metricName);
        warnLogger.clear(WARN_KEY_FUTURE_SKEW_PREFIX + metricName);
    }
}

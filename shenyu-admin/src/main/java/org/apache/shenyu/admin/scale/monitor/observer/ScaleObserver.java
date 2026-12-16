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

package org.apache.shenyu.admin.scale.monitor.observer;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.model.entity.ScaleRuleDO;
import org.apache.shenyu.admin.scale.collector.PrometheusMetricsProvider;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.ScaleControllerMode;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.config.SourceFreshnessMode;
import org.apache.shenyu.admin.scale.scaler.KubernetesScaler;
import org.apache.shenyu.admin.scale.scaler.dynamic.ScaleAction;
import org.apache.shenyu.admin.scale.scaler.dynamic.ScaleRuleEvaluator;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.function.BooleanSupplier;
import java.util.function.Predicate;

@Component
public class ScaleObserver implements Observer {

    private static final Logger LOG = LoggerFactory.getLogger(ScaleObserver.class);

    private static final String ACTIVE_STREAMS_METRIC = "active_streams";

    private static final Duration WARN_INTERVAL = Duration.ofMinutes(5);

    private static final long MAX_FUTURE_SKEW_MS = 60_000L;

    private final KubernetesScaler kubernetesScaler;

    private final ScaleRuleEvaluator ruleEvaluator;

    private final PrometheusMetricsProvider metricsProvider;

    private final ScaleProperties scaleProperties;

    private final Clock clock;

    private volatile Instant lastActiveStreamsWarnAt;

    private Instant startedAt;

    private Instant lastScaleUpAt;

    private Instant lastScaleDownAt;

    @Autowired
    public ScaleObserver(final KubernetesScaler kubernetesScaler,
                         final ScaleRuleEvaluator ruleEvaluator,
                         final PrometheusMetricsProvider metricsProvider,
                         final ScaleProperties scaleProperties) {
        this(kubernetesScaler, ruleEvaluator, metricsProvider, scaleProperties, Clock.systemUTC());
    }

    ScaleObserver(final KubernetesScaler kubernetesScaler,
                  final ScaleRuleEvaluator ruleEvaluator,
                  final PrometheusMetricsProvider metricsProvider,
                  final ScaleProperties scaleProperties,
                  final Clock clock) {
        this.kubernetesScaler = kubernetesScaler;
        this.ruleEvaluator = ruleEvaluator;
        this.metricsProvider = metricsProvider;
        this.scaleProperties = scaleProperties;
        this.clock = Objects.nonNull(clock) ? clock : Clock.systemUTC();
        this.startedAt = this.clock.instant();
        if (Objects.nonNull(scaleProperties)
                && scaleProperties.isBlockScaleDownWithActiveStreams()
                && scaleProperties.hasCustomActiveStreamsQuery()) {
            LOG.warn("block-scale-down-with-active-streams is enabled with custom active-streams-query '{}'; "
                            + "built-in per-Pod (sse/websocket) completeness verification is disabled and partial Pod scrape failures may still evaluate to 0",
                    scaleProperties.getActiveStreamsQuery());
        }
    }

    /**
     * Mark scaling activation timestamp to arm the cold-start grace window.
     */
    public synchronized void markScalingStarted() {
        this.startedAt = clock.instant();
    }

    /**
     * Record that an explicit (fixed or time-window) policy applied a target replica count,
     * arming post-scale-up grace so returning to dynamic policy does not immediately scale down.
     */
    public synchronized void recordExternalScaleUp() {
        this.lastScaleUpAt = clock.instant();
    }

    @Override
    public void update(final MetricData metricData, final ScaleRuleDO rule) {
        onEvaluationRound(List.of(new RuleObservation(rule, metricData)));
    }

    /**
     * Evaluate all enabled rules for one monitoring tick and actuate at most one scaling step.
     *
     * @param observations all enabled rule observations for the current tick
     */
    public synchronized void onEvaluationRound(final List<RuleObservation> observations) {
        onEvaluationRound(observations, null);
    }

    /**
     * Evaluate all enabled rules for one monitoring tick and actuate at most one scaling step
     * through an optional write gate.
     *
     * @param observations all enabled rule observations for the current tick
     * @param writeGate optional gate fencing the final Kubernetes write against policy switches
     */
    public synchronized void onEvaluationRound(final List<RuleObservation> observations,
                                               final Predicate<BooleanSupplier> writeGate) {
        if (Objects.isNull(observations) || observations.isEmpty() || !isAdminOwned()) {
            return;
        }
        Instant now = clock.instant();
        RoundSummary summary = summarizeRound(observations, now);
        if (summary.hasScaleUp) {
            actuateScaleUp(now, writeGate);
            return;
        }
        if (summary.hasScaleDown) {
            actuateScaleDown(observations, summary, now, writeGate);
        }
    }

    private RoundSummary summarizeRound(final List<RuleObservation> observations, final Instant now) {
        boolean hasScaleUp = false;
        boolean hasScaleDown = false;
        boolean hasMissingMetric = false;
        boolean hasOpposingRule = false;
        for (RuleObservation observation : observations) {
            MetricData data = observation.metricData();
            if (Objects.isNull(data)) {
                hasMissingMetric = true;
                continue;
            }
            boolean degraded = isDegraded(data, now);
            if (degraded) {
                hasMissingMetric = true;
            }
            ScaleAction action = ruleEvaluator.evaluate(data, observation.rule());
            if (isAction(action, ScaleAction.ActionType.SCALE_UP)) {
                // Urgent scale-up relies on finite threshold evaluation and is never blocked by Admin/Prometheus clock skew or warnings.
                hasScaleUp = true;
            } else if (!degraded) {
                if (isAction(action, ScaleAction.ActionType.SCALE_DOWN)) {
                    hasScaleDown = true;
                } else if (StringUtils.isNotBlank(observation.rule().getMinimum())) {
                    hasOpposingRule = true;
                }
            }
        }
        return new RoundSummary(hasScaleUp, hasScaleDown, hasMissingMetric, hasOpposingRule);
    }

    private boolean isDegraded(final MetricData data, final Instant now) {
        return isStale(data, now) || data.hasWarnings();
    }

    private static boolean isAction(final ScaleAction action, final ScaleAction.ActionType expected) {
        return Objects.nonNull(action) && action.getActionType() == expected;
    }

    private void actuateScaleDown(final List<RuleObservation> observations,
                                  final RoundSummary summary,
                                  final Instant now,
                                  final Predicate<BooleanSupplier> writeGate) {
        if (summary.hasMissingMetric) {
            LOG.warn("Skipping scale-down because one or more enabled rules have missing, stale, or warned metrics");
            return;
        }
        if (summary.hasOpposingRule) {
            LOG.info("Skipping scale-down because another enabled rule is above its minimum threshold");
            return;
        }
        if (isWithinScaleDownCooldown(now) || isVetoedByStaleRuleSources(observations, now)) {
            return;
        }
        Predicate<Set<String>> activeStreamsPodGuard = null;
        if (Objects.nonNull(scaleProperties) && scaleProperties.isBlockScaleDownWithActiveStreams()) {
            if (scaleProperties.hasCustomActiveStreamsQuery()) {
                if (isVetoedByActiveStreams(now)) {
                    return;
                }
            } else {
                activeStreamsPodGuard = this::isAllowedByActiveStreamsForPods;
            }
        }
        if (applyAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN), writeGate, activeStreamsPodGuard)) {
            lastScaleDownAt = clock.instant();
        }
    }

    private void actuateScaleUp(final Instant now, final Predicate<BooleanSupplier> writeGate) {
        long cooldownMs = Objects.nonNull(scaleProperties) ? scaleProperties.getScaleUpStabilizationMs() : 0L;
        if (isWithinWindow(lastScaleUpAt, now, cooldownMs)) {
            LOG.info("Skipping scale-up during stabilization window ({}ms)", cooldownMs);
            return;
        }
        if (applyAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP), writeGate, null)) {
            lastScaleUpAt = clock.instant();
        }
    }

    private boolean isWithinScaleDownCooldown(final Instant now) {
        if (Objects.isNull(scaleProperties)) {
            return false;
        }
        long graceMs = scaleProperties.getStartupGraceMs();
        if (isWithinWindow(startedAt, now, graceMs) || isWithinWindow(lastScaleUpAt, now, graceMs)) {
            LOG.info("Skipping scale-down during cold-start / post-scale-up grace window ({}ms)", graceMs);
            return true;
        }
        long downCooldownMs = scaleProperties.getScaleDownStabilizationMs();
        if (isWithinWindow(lastScaleDownAt, now, downCooldownMs)) {
            LOG.info("Skipping scale-down during stabilization window ({}ms)", downCooldownMs);
            return true;
        }
        return false;
    }

    private boolean isVetoedByActiveStreams(final Instant now) {
        if (Objects.isNull(scaleProperties) || !scaleProperties.isBlockScaleDownWithActiveStreams()) {
            return false;
        }
        SourceFreshnessMode activeStreamsMode = scaleProperties.getSourceFreshnessMode() == SourceFreshnessMode.OFF
                ? SourceFreshnessMode.OFF
                : SourceFreshnessMode.STRICT;
        MetricData activeStreams = Objects.nonNull(metricsProvider)
                ? metricsProvider.getFreshMetricDataByQuery(
                        ACTIVE_STREAMS_METRIC, scaleProperties.getActiveStreamsQuery(), activeStreamsMode)
                : null;
        if (Objects.isNull(activeStreams) || isStale(activeStreams, now) || activeStreams.hasWarnings()) {
            warnActiveStreamsRateLimited(now,
                    "Skipping scale-down: active_streams metric is missing, stale, warned, or failed to query "
                            + "(check Prometheus reachability/scrape targets and verify gateway shenyu.metrics.enabled=true)");
            return true;
        }
        lastActiveStreamsWarnAt = null;
        long threshold = scaleProperties.effectiveMaxActiveStreamsForScaleDown();
        if (activeStreams.value() > threshold) {
            LOG.info("Skipping scale-down: active SSE/WebSocket streams ({}) exceed maxActiveStreamsForScaleDown ({})",
                    activeStreams.value(), threshold);
            return true;
        }
        return false;
    }

    private boolean isAllowedByActiveStreamsForPods(final Set<String> expectedPods) {
        SourceFreshnessMode activeStreamsMode = scaleProperties.getSourceFreshnessMode() == SourceFreshnessMode.OFF
                ? SourceFreshnessMode.OFF
                : SourceFreshnessMode.STRICT;
        MetricData activeStreams = Objects.nonNull(metricsProvider)
                ? metricsProvider.getCompleteActiveStreamsData(expectedPods, activeStreamsMode)
                : null;
        Instant now = clock.instant();
        if (Objects.isNull(activeStreams) || isStale(activeStreams, now) || activeStreams.hasWarnings()) {
            warnActiveStreamsRateLimited(now,
                    "Skipping scale-down: active_streams metric is missing, incomplete, stale, warned, or failed to query "
                            + "for Pods {} (check Prometheus reachability/scrape targets and verify gateway shenyu.metrics.enabled=true)",
                    expectedPods);
            return false;
        }
        lastActiveStreamsWarnAt = null;
        long threshold = scaleProperties.effectiveMaxActiveStreamsForScaleDown();
        if (activeStreams.value() > threshold) {
            LOG.info("Skipping scale-down: active SSE/WebSocket streams ({}) across Pods {} exceed maxActiveStreamsForScaleDown ({})",
                    activeStreams.value(), expectedPods, threshold);
            return false;
        }
        return true;
    }

    private boolean isVetoedByStaleRuleSources(final List<RuleObservation> observations, final Instant now) {
        if (Objects.isNull(scaleProperties)
                || scaleProperties.getMaxMetricStalenessMs() <= 0L
                || scaleProperties.getSourceFreshnessMode() == SourceFreshnessMode.OFF) {
            return false;
        }
        if (Objects.isNull(metricsProvider)) {
            LOG.warn("Skipping scale-down: metrics provider is unavailable for source freshness check");
            return true;
        }
        for (RuleObservation observation : observations) {
            String metricName = observation.rule().getMetricName();
            MetricData fresh = metricsProvider.getFreshMetricData(metricName);
            if (Objects.isNull(fresh) || isDegraded(fresh, now)) {
                LOG.warn("Skipping scale-down: rule metric {} is missing, stale, or warned under source freshness check",
                        metricName);
                return true;
            }
            ScaleAction refreshedAction = ruleEvaluator.evaluate(fresh, observation.rule());
            if (!isStillEligibleForScaleDown(refreshedAction, observation.rule())) {
                LOG.info("Skipping scale-down: refreshed rule metric {} is no longer eligible for scale-down",
                        metricName);
                return true;
            }
        }
        return false;
    }

    private static boolean isStillEligibleForScaleDown(final ScaleAction action, final ScaleRuleDO rule) {
        if (isAction(action, ScaleAction.ActionType.SCALE_UP)) {
            return false;
        }
        return StringUtils.isBlank(rule.getMinimum()) || isAction(action, ScaleAction.ActionType.SCALE_DOWN);
    }

    private boolean applyAction(final ScaleAction action,
                                final Predicate<BooleanSupplier> writeGate,
                                final Predicate<Set<String>> scaleDownPodGuard) {
        try {
            boolean applied;
            if (Objects.nonNull(scaleDownPodGuard)) {
                applied = kubernetesScaler.scaleByAction(action, writeGate, scaleDownPodGuard);
            } else if (Objects.nonNull(writeGate)) {
                applied = kubernetesScaler.scaleByAction(action, writeGate);
            } else {
                applied = kubernetesScaler.scaleByAction(action);
            }
            if (!applied) {
                LOG.info("scale action {} was not applied to the deployment", action.getActionType());
            }
            return applied;
        } catch (Exception e) {
            LOG.error("update observer error. cause: {}", e.getMessage());
            return false;
        }
    }

    private boolean isAdminOwned() {
        return Objects.nonNull(scaleProperties)
                && scaleProperties.resolveControllerMode() == ScaleControllerMode.ADMIN;
    }

    private boolean isStale(final MetricData data, final Instant now) {
        if (Objects.isNull(data.sampleTime())) {
            return false;
        }
        long ageMs = now.toEpochMilli() - data.sampleTime().toEpochMilli();
        if (ageMs < -MAX_FUTURE_SKEW_MS) {
            return true;
        }
        return Objects.nonNull(scaleProperties)
                && scaleProperties.getMaxMetricStalenessMs() > 0L
                && ageMs > scaleProperties.getMaxMetricStalenessMs();
    }

    private boolean isWithinWindow(final Instant reference, final Instant now, final long windowMs) {
        if (Objects.isNull(reference) || windowMs <= 0L) {
            return false;
        }
        return now.toEpochMilli() - reference.toEpochMilli() < windowMs;
    }

    private synchronized void warnActiveStreamsRateLimited(final Instant now, final String format, final Object... args) {
        if (Objects.isNull(lastActiveStreamsWarnAt) || !now.isBefore(lastActiveStreamsWarnAt.plus(WARN_INTERVAL))) {
            lastActiveStreamsWarnAt = now;
            LOG.warn(format, args);
        }
    }

    private record RoundSummary(boolean hasScaleUp,
                                boolean hasScaleDown,
                                boolean hasMissingMetric,
                                boolean hasOpposingRule) {
    }
}

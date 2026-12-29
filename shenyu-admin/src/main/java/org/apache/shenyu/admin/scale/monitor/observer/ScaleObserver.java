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

import org.apache.shenyu.admin.model.entity.ScaleRuleDO;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.monitor.MetricSampleGuards;
import org.apache.shenyu.admin.scale.monitor.RuleSourceFreshnessGuard;
import org.apache.shenyu.admin.scale.scaler.KubernetesScaler;
import org.apache.shenyu.admin.scale.scaler.dynamic.ScaleAction;
import org.apache.shenyu.admin.scale.scaler.dynamic.ScaleRuleEvaluator;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

import java.time.Clock;
import java.time.Instant;
import java.util.List;
import java.util.Objects;

/**
 * Evaluates a complete round of rule observations, enforcing scale-up priority,
 * stabilization and cold-start grace windows, and missing/stale/warned metric fail-safes.
 */
@Component
public class ScaleObserver implements Observer {

    private static final Logger LOG = LoggerFactory.getLogger(ScaleObserver.class);

    private final KubernetesScaler kubernetesScaler;

    private final ScaleRuleEvaluator ruleEvaluator;

    private final ScaleProperties scaleProperties;

    private final RuleSourceFreshnessGuard ruleSourceFreshnessGuard;

    private final Clock clock;

    private final Object roundLock = new Object();

    private final Object stateLock = new Object();

    private Instant startedAt;

    private Instant lastScaleUpAt;

    private Instant lastExternalScaleAt;

    private Instant lastScaleDownAt;

    @Autowired
    public ScaleObserver(final KubernetesScaler kubernetesScaler,
                         final ScaleRuleEvaluator ruleEvaluator,
                         final ScaleProperties scaleProperties,
                         final RuleSourceFreshnessGuard ruleSourceFreshnessGuard) {
        this(kubernetesScaler, ruleEvaluator, scaleProperties, ruleSourceFreshnessGuard, Clock.systemUTC());
    }

    ScaleObserver(final KubernetesScaler kubernetesScaler,
                  final ScaleRuleEvaluator ruleEvaluator,
                  final ScaleProperties scaleProperties,
                  final RuleSourceFreshnessGuard ruleSourceFreshnessGuard,
                  final Clock clock) {
        this.kubernetesScaler = kubernetesScaler;
        this.ruleEvaluator = ruleEvaluator;
        this.scaleProperties = Objects.requireNonNull(scaleProperties, "scaleProperties must not be null");
        this.ruleSourceFreshnessGuard = Objects.requireNonNull(
                ruleSourceFreshnessGuard, "ruleSourceFreshnessGuard must not be null");
        this.clock = Objects.nonNull(clock) ? clock : Clock.systemUTC();
        this.startedAt = this.clock.instant();
    }

    @Override
    public void onScalingStarted() {
        Instant started = clock.instant();
        synchronized (stateLock) {
            this.startedAt = started;
        }
    }

    @Override
    public void onExternalScaleApplied() {
        Instant applied = clock.instant();
        synchronized (stateLock) {
            this.lastExternalScaleAt = applied;
        }
    }

    @Override
    public void update(final MetricData metricData, final ScaleRuleDO rule) {
        updateRound(List.of(new RuleObservation(rule, metricData)));
    }

    @Override
    public void updateRound(final List<RuleObservation> observations) {
        if (Objects.isNull(observations) || observations.isEmpty() || !scaleProperties.isAdminManaged()) {
            return;
        }
        synchronized (roundLock) {
            Instant now = clock.instant();
            RoundSummary summary = summarizeRound(observations, now);
            if (summary.hasScaleUp()) {
                actuateScaleUp(now);
                return;
            }
            if (summary.hasScaleDown()) {
                actuateScaleDown(observations, summary, now);
            }
        }
    }

    private RoundSummary summarizeRound(final List<RuleObservation> observations, final Instant now) {
        boolean hasScaleUp = false;
        boolean hasScaleDown = false;
        boolean hasMissingMetric = false;
        boolean hasOpposingRule = false;
        for (RuleObservation observation : observations) {
            switch (classifyObservation(observation, now)) {
                case SCALE_UP -> hasScaleUp = true;
                case SCALE_DOWN -> hasScaleDown = true;
                case MISSING_OR_DEGRADED -> hasMissingMetric = true;
                case OPPOSING -> hasOpposingRule = true;
                case NEUTRAL -> {
                }
                default -> {
                }
            }
        }
        return new RoundSummary(hasScaleUp, hasScaleDown, hasMissingMetric, hasOpposingRule);
    }

    private ObservationOutcome classifyObservation(final RuleObservation observation, final Instant now) {
        if (Objects.isNull(observation) || Objects.isNull(observation.rule()) || Objects.isNull(observation.metricData())) {
            return ObservationOutcome.MISSING_OR_DEGRADED;
        }
        MetricData data = observation.metricData();
        MetricSampleGuards.warnIfFutureSkewed(LOG, data, now);
        ScaleAction action = ruleEvaluator.evaluate(data, observation.rule());
        if (isAction(action, ScaleAction.ActionType.SCALE_UP)) {
            // Urgent scale-up relies on finite threshold evaluation; Admin/Prometheus clock skew, staleness, and warnings do not block scale-up.
            return ObservationOutcome.SCALE_UP;
        }
        if (MetricSampleGuards.isDegraded(data, now, scaleProperties)) {
            return ObservationOutcome.MISSING_OR_DEGRADED;
        }
        if (isAction(action, ScaleAction.ActionType.SCALE_DOWN)) {
            return ObservationOutcome.SCALE_DOWN;
        }
        return hasFiniteMinimum(observation.rule())
                ? ObservationOutcome.OPPOSING
                : ObservationOutcome.NEUTRAL;
    }

    private void actuateScaleUp(final Instant now) {
        long cooldownMs = scaleProperties.getScaleUpStabilizationMs();
        synchronized (stateLock) {
            if (isWithinWindow(lastScaleUpAt, now, cooldownMs)) {
                LOG.info("Skipping scale-up during stabilization window ({}ms)", cooldownMs);
                return;
            }
        }
        if (applyAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP))) {
            Instant scaledAt = clock.instant();
            synchronized (stateLock) {
                lastScaleUpAt = scaledAt;
            }
        }
    }

    private void actuateScaleDown(final List<RuleObservation> observations,
                                  final RoundSummary summary,
                                  final Instant now) {
        if (summary.hasMissingMetric()) {
            LOG.warn("Skipping scale-down because one or more enabled rules have missing, stale, or warned metrics");
            return;
        }
        if (summary.hasOpposingRule()) {
            LOG.info("Skipping scale-down because another enabled rule is at or above its minimum threshold");
            return;
        }
        if (isWithinScaleDownCooldown(now)) {
            return;
        }
        if (!ruleSourceFreshnessGuard.isScaleDownAllowed(observations, now)) {
            return;
        }
        if (isWithinScaleDownCooldown(clock.instant())) {
            return;
        }
        if (applyAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN))) {
            Instant scaledAt = clock.instant();
            synchronized (stateLock) {
                lastScaleDownAt = scaledAt;
            }
        }
    }

    private boolean isWithinScaleDownCooldown(final Instant now) {
        long graceMs = scaleProperties.getStartupGraceMs();
        long downCooldownMs = scaleProperties.getScaleDownStabilizationMs();
        synchronized (stateLock) {
            if (isWithinWindow(startedAt, now, graceMs)
                    || isWithinWindow(lastScaleUpAt, now, graceMs)
                    || isWithinWindow(lastExternalScaleAt, now, graceMs)) {
                LOG.info("Skipping scale-down during cold-start / post-scale-up grace window ({}ms)", graceMs);
                return true;
            }
            if (isWithinWindow(lastScaleDownAt, now, downCooldownMs)) {
                LOG.info("Skipping scale-down during stabilization window ({}ms)", downCooldownMs);
                return true;
            }
            return false;
        }
    }

    private boolean applyAction(final ScaleAction action) {
        try {
            boolean applied = kubernetesScaler.scaleByAction(action);
            if (!applied) {
                LOG.info("scale action {} was not applied to the deployment", action.getActionType());
            }
            return applied;
        } catch (Exception e) {
            LOG.error("update observer error. cause: {}", e.getMessage());
            return false;
        }
    }

    private static boolean hasFiniteMinimum(final ScaleRuleDO rule) {
        String minimum = rule.getMinimum();
        if (Objects.isNull(minimum) || minimum.isBlank()) {
            return false;
        }
        try {
            return Double.isFinite(Double.parseDouble(minimum.trim()));
        } catch (NumberFormatException e) {
            return false;
        }
    }

    private static boolean isAction(final ScaleAction action, final ScaleAction.ActionType expected) {
        return Objects.nonNull(action) && action.getActionType() == expected;
    }

    private static boolean isWithinWindow(final Instant reference, final Instant now, final long windowMs) {
        if (Objects.isNull(reference) || windowMs <= 0L) {
            return false;
        }
        return now.toEpochMilli() - reference.toEpochMilli() < windowMs;
    }

    private enum ObservationOutcome {
        SCALE_UP, SCALE_DOWN, OPPOSING, MISSING_OR_DEGRADED, NEUTRAL
    }

    private record RoundSummary(boolean hasScaleUp,
                                boolean hasScaleDown,
                                boolean hasMissingMetric,
                                boolean hasOpposingRule) {
    }
}

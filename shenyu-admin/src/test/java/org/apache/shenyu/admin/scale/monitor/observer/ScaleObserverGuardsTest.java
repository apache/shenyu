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
import org.apache.shenyu.admin.scale.collector.PrometheusMetricsProvider;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.ScaleControllerMode;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery;
import org.apache.shenyu.admin.scale.monitor.subject.MetricsMonitor;
import org.apache.shenyu.admin.scale.monitor.subject.cache.ScaleRuleCache;
import org.apache.shenyu.admin.scale.scaler.KubernetesScaler;
import org.apache.shenyu.admin.scale.scaler.dynamic.ScaleAction;
import org.apache.shenyu.admin.scale.scaler.dynamic.ScaleRuleEvaluator;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.time.Clock;
import java.time.Instant;
import java.util.List;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.verifyNoMoreInteractions;
import static org.mockito.Mockito.when;

/**
 * Tests holistic multi-rule evaluation, cooldown/grace windows, and fail-safe metric handling
 * in {@link ScaleObserver} and {@link MetricsMonitor}.
 */
public final class ScaleObserverGuardsTest {

    private KubernetesScaler kubernetesScaler;

    private PrometheusMetricsProvider metricsProvider;

    private ScaleRuleCache scaleRuleCache;

    private ScaleProperties scaleProperties;

    private Clock clock;

    private Instant now;

    private ScaleObserver observer;

    private MetricsMonitor monitor;

    @BeforeEach
    public void setUp() throws Exception {
        kubernetesScaler = mock(KubernetesScaler.class);
        metricsProvider = mock(PrometheusMetricsProvider.class);
        scaleRuleCache = mock(ScaleRuleCache.class);
        when(kubernetesScaler.scaleByAction(any())).thenReturn(true);

        scaleProperties = new ScaleProperties();
        scaleProperties.setEnabled(true);
        scaleProperties.setController(ScaleControllerMode.ADMIN);
        scaleProperties.setScaleUpStabilizationMs(60_000L);
        scaleProperties.setScaleDownStabilizationMs(300_000L);
        scaleProperties.setStartupGraceMs(120_000L);
        scaleProperties.setMaxMetricStalenessMs(60_000L);

        now = Instant.parse("2026-01-15T12:00:00Z");
        clock = mock(Clock.class);
        when(clock.instant()).thenAnswer(inv -> now);

        observer = new ScaleObserver(kubernetesScaler, new ScaleRuleEvaluator(), scaleProperties, clock);
        monitor = new MetricsMonitor(
                metricsProvider, scaleRuleCache, List.of(observer), scaleProperties, mock(DeploymentPodDiscovery.class));
    }

    @Test
    public void testBurstLoadScalesUpAtMostOncePerTickAndRespectsCooldown() throws Exception {
        final ScaleRuleDO cpu = rule("r1", "cpu_usage", 1, "20", "80");
        final ScaleRuleDO req = rule("r2", "request_count", 2, "10", "100");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(cpu, req));
        when(metricsProvider.getMetricData("cpu_usage")).thenReturn(new MetricData("cpu_usage", 95.0, now, false));
        when(metricsProvider.getMetricData("request_count"))
                .thenReturn(new MetricData("request_count", 150.0, now, false));

        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));

        now = now.plusSeconds(30);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));

        now = now.plusSeconds(31);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(2)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));
    }

    @Test
    public void testColdStartAndScaleDownStabilizationGateScaleDown() throws Exception {
        final ScaleRuleDO qps = rule("r1", "request_count", 1, "10", "100");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(qps));
        when(metricsProvider.getMetricData("request_count"))
                .thenAnswer(inv -> new MetricData("request_count", 1.0, now, false));

        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        now = now.plusSeconds(121);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));

        now = now.plusSeconds(120);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));

        now = now.plusSeconds(181);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(2)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
    }

    @Test
    public void testExternalScaleAndStartupRestartReArmGraceWindow() throws Exception {
        final ScaleRuleDO qps = rule("r1", "request_count", 1, "10", "100");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(qps));
        when(metricsProvider.getMetricData("request_count"))
                .thenAnswer(inv -> new MetricData("request_count", 1.0, now, false));

        now = now.plusSeconds(200);
        monitor.onExternalScaleApplied();
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        // External policy apply must NOT block immediate urgent scale-up.
        when(metricsProvider.getMetricData("request_count"))
                .thenReturn(new MetricData("request_count", 150.0, now, false));
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));

        now = now.plusSeconds(121);
        when(metricsProvider.getMetricData("request_count"))
                .thenAnswer(inv -> new MetricData("request_count", 1.0, now, false));
        monitor.onScalingStarted();
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(any());

        now = now.plusSeconds(121);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
    }

    @Test
    public void testMissingMetricAndOpposingRuleBlockScaleDown() throws Exception {
        final ScaleRuleDO qps = rule("r1", "request_count", 1, "10", "100");
        final ScaleRuleDO inflight = rule("r2", "inflight_requests", 2, "5", "50");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(qps, inflight));
        now = now.plusSeconds(121);

        when(metricsProvider.getMetricData("request_count"))
                .thenReturn(new MetricData("request_count", 1.0, now, false));
        when(metricsProvider.getMetricData("inflight_requests")).thenReturn(null);
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        when(metricsProvider.getMetricData("inflight_requests"))
                .thenReturn(new MetricData("inflight_requests", 20.0, now, false));
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        when(metricsProvider.getMetricData("inflight_requests"))
                .thenReturn(new MetricData("inflight_requests", 1.0, now, false));
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
    }

    @Test
    public void testScaleUpOnlyRuleWithoutMinimumDoesNotBlockScaleDown() throws Exception {
        now = now.plusSeconds(121);
        final ScaleRuleDO cpu = rule("r1", "cpu_usage", 1, null, "80");
        final ScaleRuleDO qps = rule("r2", "request_count", 2, "10", "100");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(cpu, qps));
        when(metricsProvider.getMetricData("cpu_usage")).thenReturn(new MetricData("cpu_usage", 30.0, now, false));
        when(metricsProvider.getMetricData("request_count")).thenReturn(new MetricData("request_count", 1.0, now, false));

        monitor.monitorMetrics();

        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
    }

    @Test
    public void testStaleWarnedAndFarFutureMetricsVetoScaleDown() {
        final ScaleRuleDO cpu = rule("r1", "cpu_usage", 1, "20", "80");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(cpu));
        now = now.plusSeconds(121);

        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 5.0, now.minusSeconds(61), false));
        monitor.monitorMetrics();

        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 5.0, now, true));
        monitor.monitorMetrics();

        scaleProperties.setMaxMetricStalenessMs(0L);
        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 5.0, now.plusSeconds(120), false));
        monitor.monitorMetrics();

        verifyNoInteractions(kubernetesScaler);
    }

    @Test
    public void testUrgentScaleUpOverridesDegradedAndScaleDownRules() throws Exception {
        now = now.plusSeconds(121);
        final ScaleRuleDO cpu = rule("r1", "cpu_usage", 1, "20", "80");
        final ScaleRuleDO qps = rule("r2", "request_count", 2, "10", "100");
        final ScaleRuleDO mem = rule("r3", "memory_usage", 3, "20", "80");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(cpu, qps, mem));

        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 95.0, now.minusSeconds(120), true));
        when(metricsProvider.getMetricData("request_count")).thenReturn(new MetricData("request_count", 0.0, now, false));
        when(metricsProvider.getMetricData("memory_usage")).thenReturn(null);

        monitor.monitorMetrics();

        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));
        verifyNoMoreInteractions(kubernetesScaler);
    }

    @Test
    public void testProviderExceptionIsIsolatedAsMissingMetricAndDoesNotBlockScaleUp() throws Exception {
        now = now.plusSeconds(121);
        final ScaleRuleDO cpu = rule("r1", "cpu_usage", 1, "20", "80");
        final ScaleRuleDO req = rule("r2", "request_count", 2, "10", "100");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(cpu, req));

        when(metricsProvider.getMetricData("request_count")).thenThrow(new IllegalStateException("malformed payload"));
        when(metricsProvider.getMetricData("cpu_usage")).thenReturn(new MetricData("cpu_usage", 5.0, now, false));
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        when(metricsProvider.getMetricData("cpu_usage")).thenReturn(new MetricData("cpu_usage", 95.0, now, false));
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));
    }

    @Test
    public void testDynamicScaleUpArmsPostScaleGraceAndFailedScaleDownSkipsCooldown() throws Exception {
        now = now.plusSeconds(121);
        final ScaleRuleDO cpu = rule("r1", "cpu_usage", 1, "20", "80");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(cpu));

        when(metricsProvider.getMetricData("cpu_usage")).thenAnswer(inv -> new MetricData("cpu_usage", 95.0, now, false));
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));

        // 60s after dynamic scale-up is still inside 120s startupGraceMs post-scale-up grace
        now = now.plusSeconds(60);
        when(metricsProvider.getMetricData("cpu_usage")).thenAnswer(inv -> new MetricData("cpu_usage", 5.0, now, false));
        monitor.monitorMetrics();
        verifyNoMoreInteractions(kubernetesScaler);

        // Past grace: failed scale-down write does not start scaleDownStabilizationMs
        now = now.plusSeconds(61);
        when(kubernetesScaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN))).thenReturn(false);
        monitor.monitorMetrics();

        when(kubernetesScaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN))).thenReturn(true);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(2)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
    }

    @Test
    public void testCooldownUsesPostActuationClockAndSkipsFailedWrites() throws Exception {
        final ScaleRuleDO cpu = rule("r1", "cpu_usage", 1, "20", "80");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(cpu));
        when(metricsProvider.getMetricData("cpu_usage"))
                .thenAnswer(inv -> new MetricData("cpu_usage", 95.0, now, false));

        when(kubernetesScaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP))).thenReturn(false);
        monitor.monitorMetrics();

        when(kubernetesScaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP))).thenAnswer(inv -> {
            now = now.plusSeconds(20);
            return true;
        });
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(2)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));

        now = now.plusSeconds(50);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(2)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));

        now = now.plusSeconds(11);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(3)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));
    }

    @Test
    public void testFarFutureSkewedMetricAllowsUrgentScaleUpAndVetoesScaleDown() throws Exception {
        now = now.plusSeconds(121);
        final ScaleRuleDO cpu = rule("r1", "cpu_usage", 1, "20", "80");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(cpu));

        // > 60s ahead + below minimum: must veto scale-down even with maxMetricStalenessMs=0.
        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 5.0, now.plusSeconds(120), false));
        scaleProperties.setMaxMetricStalenessMs(0L);
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        // > 60s ahead + above maximum: must still allow urgent scale-up under both default and 0 staleness.
        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 95.0, now.plusSeconds(120), false));
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));

        now = now.plusSeconds(61);
        scaleProperties.setMaxMetricStalenessMs(60_000L);
        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 95.0, now.plusSeconds(61), false));
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(2)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));
    }

    @Test
    public void testFloorOnlyRuleAtOrAboveMinimumVetoesScaleDownFromOtherRule() throws Exception {
        now = now.plusSeconds(121);
        final ScaleRuleDO floorOnly = rule("r1", "inflight_requests", 1, "10", null);
        final ScaleRuleDO cpu = rule("r2", "cpu_usage", 2, "20", "80");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(floorOnly, cpu));

        when(metricsProvider.getMetricData("inflight_requests"))
                .thenReturn(new MetricData("inflight_requests", 25.0, now, false));
        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 5.0, now, false));
        monitor.monitorMetrics();

        // Reading == minimum is also neutral/opposing because scale-down requires strict value < minimum.
        when(metricsProvider.getMetricData("inflight_requests"))
                .thenReturn(new MetricData("inflight_requests", 10.0, now, false));
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        // Dropping strictly below minimum clears the veto and allows scale-down.
        when(metricsProvider.getMetricData("inflight_requests"))
                .thenReturn(new MetricData("inflight_requests", 9.0, now, false));
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
    }

    @Test
    public void testMalformedMinimumDoesNotVetoScaleDown() throws Exception {
        now = now.plusSeconds(121);
        final ScaleRuleDO invalidFloor = rule("r1", "inflight_requests", 1, "not-a-number", null);
        final ScaleRuleDO cpu = rule("r2", "cpu_usage", 2, "20", "80");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(invalidFloor, cpu));
        when(metricsProvider.getMetricData("inflight_requests"))
                .thenReturn(new MetricData("inflight_requests", 25.0, now, false));
        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 5.0, now, false));

        monitor.monitorMetrics();

        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
    }

    @Test
    public void testNonAdminOwnershipIgnoresDirectObserverRound() {
        final ScaleRuleDO cpu = rule("r1", "cpu_usage", 1, "20", "80");
        scaleProperties.setController(ScaleControllerMode.EXTERNAL);

        observer.updateRound(List.of(new RuleObservation(cpu, new MetricData("cpu_usage", 95.0, now, false))));

        verifyNoInteractions(kubernetesScaler);
    }

    private ScaleRuleDO rule(final String id,
                             final String metricName,
                             final int sort,
                             final String minimum,
                             final String maximum) {
        return ScaleRuleDO.builder()
                .id(id)
                .metricName(metricName)
                .sort(sort)
                .status(1)
                .minimum(minimum)
                .maximum(maximum)
                .build();
    }
}

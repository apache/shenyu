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
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Tests holistic multi-rule evaluation, stabilization/cold-start windows, missing/stale fail-safe,
 * and configurable active-stream scale-down veto in {@link ScaleObserver} and {@link MetricsMonitor}.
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
        scaleProperties.setBlockScaleDownWithActiveStreams(true);
        scaleProperties.setMaxActiveStreamsForScaleDown(0L);

        now = Instant.parse("2026-01-15T12:00:00Z");
        clock = mock(Clock.class);
        when(clock.instant()).thenAnswer(inv -> now);

        observer = new ScaleObserver(kubernetesScaler, new ScaleRuleEvaluator(), metricsProvider, scaleProperties, clock);
        monitor = new MetricsMonitor(metricsProvider, scaleRuleCache, List.of(observer), scaleProperties);
    }

    @Test
    public void testBurstLoadScalesUpAtMostOncePerTickAndRespectsCooldown() throws Exception {
        ScaleRuleDO cpu = rule("r1", "cpu_usage", 1, "20", "80");
        ScaleRuleDO req = rule("r2", "request_count", 2, "10", "100");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(cpu, req));
        when(metricsProvider.getMetricData("cpu_usage")).thenReturn(new MetricData("cpu_usage", 95.0));
        when(metricsProvider.getMetricData("request_count")).thenReturn(new MetricData("request_count", 150.0));

        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));

        // Within 60s scale-up cooldown -> blocked
        now = now.plusSeconds(30);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));

        // After 60s -> allowed once
        now = now.plusSeconds(31);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(2)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));
    }

    @Test
    public void testActiveStreamsAndMissingStreamTelemetryVetoScaleDown() throws Exception {
        ScaleRuleDO qps = rule("r1", "request_count", 1, "10", "100");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(qps));
        when(metricsProvider.getMetricData("request_count")).thenReturn(new MetricData("request_count", 0.0));

        // Past startup grace window
        now = now.plusSeconds(121);

        // Active streams > 0 -> vetoed
        when(metricsProvider.getMetricDataByQuery(eq("active_streams"), eq(scaleProperties.getActiveStreamsQuery())))
                .thenReturn(new MetricData("active_streams", 2.0));
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        // Missing/stale active_streams -> fail-safe vetoed
        when(metricsProvider.getMetricDataByQuery(eq("active_streams"), eq(scaleProperties.getActiveStreamsQuery())))
                .thenReturn(null);
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        // Configurable tolerance threshold allows value <= threshold
        scaleProperties.setMaxActiveStreamsForScaleDown(2L);
        when(metricsProvider.getMetricDataByQuery(eq("active_streams"), eq(scaleProperties.getActiveStreamsQuery())))
                .thenReturn(new MetricData("active_streams", 2.0));
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));

        // Within scale-down stabilization window -> blocked
        now = now.plusSeconds(60);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
    }

    @Test
    public void testColdStartGraceMissingMetricAndOpposingRulePreventScaleDown() throws Exception {
        ScaleRuleDO qps = rule("r1", "request_count", 1, "10", "100");
        ScaleRuleDO inflight = rule("r2", "inflight_requests", 2, "5", "50");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(qps, inflight));
        when(metricsProvider.getMetricDataByQuery(eq("active_streams"), any()))
                .thenReturn(new MetricData("active_streams", 0.0));

        // During cold-start grace -> blocked even when both rules are below minimum
        when(metricsProvider.getMetricData("request_count")).thenReturn(new MetricData("request_count", 1.0));
        when(metricsProvider.getMetricData("inflight_requests")).thenReturn(new MetricData("inflight_requests", 1.0));
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        // Advance past startup grace, but one metric is missing -> fail-safe blocked
        now = now.plusSeconds(121);
        when(metricsProvider.getMetricData("inflight_requests")).thenReturn(null);
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        // Both metrics present, but inflight is above its minimum (neutral/hold) -> blocked
        when(metricsProvider.getMetricData("inflight_requests")).thenReturn(new MetricData("inflight_requests", 20.0));
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        // Both rules below minimum and active streams == 0 -> scale-down proceeds
        when(metricsProvider.getMetricData("inflight_requests")).thenReturn(new MetricData("inflight_requests", 1.0));
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
    }

    @Test
    public void testCooldownUsesPostActuationClockAndRejectsFarFutureSamples() throws Exception {
        ScaleRuleDO cpu = rule("r1", "cpu_usage", 1, "20", "80");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(cpu));
        when(metricsProvider.getMetricData("cpu_usage")).thenReturn(new MetricData("cpu_usage", 95.0));
        // Simulate slow Kubernetes API taking 20s during scale-up
        when(kubernetesScaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP))).thenAnswer(inv -> {
            now = now.plusSeconds(20);
            return true;
        });

        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));

        // 50s after post-actuation instant (70s after round start): still inside 60s cooldown
        now = now.plusSeconds(50);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));

        // 61s after post-actuation instant -> allowed
        now = now.plusSeconds(11);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(2)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));

        // Far-future timestamp (>60s ahead) is rejected for scale-down even when staleness window is disabled (0),
        // AND active_streams with far-future/stale timestamp vetoes scale-down.
        now = now.plusSeconds(300);
        scaleProperties.setMaxMetricStalenessMs(0L);
        when(metricsProvider.getMetricDataByQuery(eq("active_streams"), any()))
                .thenReturn(new MetricData("active_streams", 0.0));
        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 5.0, now.plusSeconds(120)));
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(0)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));

        // Clock skew / staleness (>60s behind or ahead) must NOT block urgent SCALE_UP
        now = now.plusSeconds(120);
        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 95.0, now.minusSeconds(120)));
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(3)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));
    }

    @Test
    public void testActiveStreamGuardIsOptInByDefault() throws Exception {
        ScaleProperties defaults = new ScaleProperties();
        defaults.setEnabled(true);
        defaults.setController(ScaleControllerMode.ADMIN);
        defaults.setScaleDownStabilizationMs(0L);
        defaults.setStartupGraceMs(0L);
        ScaleObserver defaultObserver = new ScaleObserver(
                kubernetesScaler, new ScaleRuleEvaluator(), metricsProvider, defaults, clock);
        MetricsMonitor defaultMonitor = new MetricsMonitor(
                metricsProvider, scaleRuleCache, List.of(defaultObserver), defaults);

        ScaleRuleDO qps = rule("r1", "request_count", 1, "10", "100");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(qps));
        when(metricsProvider.getMetricData("request_count")).thenReturn(new MetricData("request_count", 1.0));

        defaultMonitor.monitorMetrics();
        verify(metricsProvider, times(0)).getMetricDataByQuery(eq("active_streams"), any());
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
    }

    @Test
    public void testExternalScaleUpRearmsPostScaleUpGraceAgainstImmediateScaleDown() throws Exception {
        ScaleRuleDO qps = rule("r1", "request_count", 1, "10", "100");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(qps));
        when(metricsProvider.getMetricData("request_count")).thenReturn(new MetricData("request_count", 1.0));
        when(metricsProvider.getMetricDataByQuery(eq("active_streams"), any()))
                .thenReturn(new MetricData("active_streams", 0.0));

        // Move past initial cold-start grace
        now = now.plusSeconds(130);
        // Simulate explicit fixed/window policy applying a new replica count
        monitor.onExternalScaleApplied();

        // Immediately returning to dynamic policy -> protected for full startupGraceMs (120s)
        now = now.plusSeconds(60);
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        // Once post-scale-up grace elapses -> scale-down allowed
        now = now.plusSeconds(61);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
    }

    @Test
    public void testPrometheusWarningsBlockScaleDownIncludingActiveStreamsButAllowScaleUp() throws Exception {
        ScaleRuleDO cpu = rule("r1", "cpu_usage", 1, "20", "80");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(cpu));
        now = now.plusSeconds(130);

        // 1. Warned rule sample below minimum blocks scale-down
        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 5.0, now, true));
        when(metricsProvider.getMetricDataByQuery(eq("active_streams"), any()))
                .thenReturn(new MetricData("active_streams", 0.0, now, false));
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        // 2. Clean rule sample below minimum + warned active_streams == 0 still vetoes scale-down
        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 5.0, now, false));
        when(metricsProvider.getMetricDataByQuery(eq("active_streams"), any()))
                .thenReturn(new MetricData("active_streams", 0.0, now, true));
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        // 3. Warned sample above maximum still allows urgent scale-up
        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 95.0, now, true));
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));
    }

    private ScaleRuleDO rule(final String id, final String metric, final int sort, final String min, final String max) {
        return ScaleRuleDO.builder()
                .id(id)
                .metricName(metric)
                .sort(sort)
                .status(1)
                .minimum(min)
                .maximum(max)
                .build();
    }
}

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

import com.sun.net.httpserver.HttpServer;
import io.kubernetes.client.openapi.apis.AppsV1Api;
import io.kubernetes.client.openapi.apis.CoreV1Api;
import io.kubernetes.client.openapi.models.V1Deployment;
import io.kubernetes.client.openapi.models.V1DeploymentSpec;
import io.kubernetes.client.openapi.models.V1DeploymentStatus;
import io.kubernetes.client.openapi.models.V1LabelSelector;
import io.kubernetes.client.openapi.models.V1ObjectMeta;
import io.kubernetes.client.openapi.models.V1OwnerReference;
import io.kubernetes.client.openapi.models.V1Pod;
import io.kubernetes.client.openapi.models.V1PodList;
import io.kubernetes.client.openapi.models.V1PodStatus;
import io.kubernetes.client.openapi.models.V1Scale;
import io.kubernetes.client.openapi.models.V1ScaleSpec;
import org.apache.shenyu.admin.config.properties.DeploymentProperties;
import org.apache.shenyu.admin.model.entity.ScaleRuleDO;
import org.apache.shenyu.admin.scale.collector.PrometheusMetricsProvider;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.PrometheusProperties;
import org.apache.shenyu.admin.scale.config.ScaleControllerMode;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.config.SourceFreshnessMode;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery;
import org.apache.shenyu.admin.scale.monitor.RuleSourceFreshnessGuard;
import org.apache.shenyu.admin.scale.monitor.subject.MetricsMonitor;
import org.apache.shenyu.admin.scale.monitor.subject.cache.ScaleRuleCache;
import org.apache.shenyu.admin.scale.scaler.ActiveStreamsScaleDownGuard;
import org.apache.shenyu.admin.scale.scaler.ActiveStreamsTelemetryClient;
import org.apache.shenyu.admin.scale.scaler.KubernetesScaler;
import org.apache.shenyu.admin.scale.scaler.dynamic.ScaleAction;
import org.apache.shenyu.admin.scale.scaler.dynamic.ScaleRuleEvaluator;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.io.OutputStream;
import java.net.InetSocketAddress;
import java.net.URLDecoder;
import java.nio.charset.StandardCharsets;
import java.time.Clock;
import java.time.Instant;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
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

        observer = new ScaleObserver(
                kubernetesScaler,
                new ScaleRuleEvaluator(),
                scaleProperties,
                new RuleSourceFreshnessGuard(metricsProvider, new PrometheusProperties(), scaleProperties, clock),
                clock);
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

    @Test
    public void testEndToEndMissingAndActiveStreamsVetoScaleDownWithoutCooldownThenStepDown() throws Exception {
        final AtomicInteger currentReplicas = new AtomicInteger(3);
        final AtomicInteger sseOnPod3 = new AtomicInteger(0);
        final AtomicInteger pod3SseScraped = new AtomicInteger(0);
        final AtomicBoolean includeWarnings = new AtomicBoolean(false);
        final AtomicInteger inflightValue = new AtomicInteger(0);
        final HttpServer promServer = startE2EStreamsPromServer(
                currentReplicas, sseOnPod3, pod3SseScraped, includeWarnings, inflightValue);
        try {
            final AppsV1Api appsV1Api = mock(AppsV1Api.class);
            final CoreV1Api coreV1Api = mock(CoreV1Api.class);
            final String longDeployName = "gateway-edge-production-cluster-deployment-very-long-name-01";
            stubE2EKubernetesApi(appsV1Api, coreV1Api, longDeployName, currentReplicas);
            final MetricsMonitor realMonitor = createE2EMonitor(
                    appsV1Api, coreV1Api, longDeployName, promServer.getAddress().getPort());

            // 1. Missing pod-3 SSE blocks scale-down (1 query Pod listing reused in RoundScope + 1 fresh pre-scale-down list).
            now = now.plusSeconds(70);
            realMonitor.monitorMetrics();
            assertEquals(3, currentReplicas.get());
            verify(coreV1Api, times(2)).listNamespacedPod(
                    eq("shenyu"), isNull(), isNull(), isNull(), isNull(),
                    eq("app=gateway"), eq(500), isNull(), isNull(), isNull(), isNull(), isNull());

            // 2. Active stream on pod-3 blocks scale-down.
            now = now.plusSeconds(5);
            pod3SseScraped.set(1);
            sseOnPod3.set(1);
            realMonitor.monitorMetrics();
            assertEquals(3, currentReplicas.get());

            // 3. Warnings on active_streams block scale-down.
            now = now.plusSeconds(5);
            sseOnPod3.set(0);
            includeWarnings.set(true);
            realMonitor.monitorMetrics();
            assertEquals(3, currentReplicas.get());

            // 4. Warnings clear 5s later (< 60s cooldown): scale-down proceeds immediately because vetoes did not arm lastScaleDownAt.
            now = now.plusSeconds(5);
            includeWarnings.set(false);
            realMonitor.monitorMetrics();
            assertEquals(2, currentReplicas.get());

            // 5. After scale-down stabilization (60s), second step down succeeds 2 -> 1.
            now = now.plusSeconds(70);
            realMonitor.monitorMetrics();
            assertEquals(1, currentReplicas.get());

            final ArgumentCaptor<V1Scale> captor = ArgumentCaptor.forClass(V1Scale.class);
            verify(appsV1Api, times(2)).replaceNamespacedDeploymentScale(
                    eq(longDeployName), eq("shenyu"), captor.capture(), isNull(), isNull(), isNull(), isNull());
            assertEquals(List.of(2, 1), captor.getAllValues().stream().map(s -> s.getSpec().getReplicas()).toList());
        } finally {
            promServer.stop(0);
        }
    }

    @Test
    public void testEndToEndActiveStreamsGuardDisabledAllowsScaleDownAndWarningsDoNotBlockUrgentScaleUp() throws Exception {
        final AtomicInteger currentReplicas = new AtomicInteger(3);
        final AtomicInteger sseOnPod3 = new AtomicInteger(4);
        final AtomicInteger pod3SseScraped = new AtomicInteger(1);
        final AtomicBoolean includeWarnings = new AtomicBoolean(true);
        final AtomicInteger inflightValue = new AtomicInteger(95);
        final HttpServer promServer = startE2EStreamsPromServer(
                currentReplicas, sseOnPod3, pod3SseScraped, includeWarnings, inflightValue);
        try {
            final AppsV1Api appsV1Api = mock(AppsV1Api.class);
            final CoreV1Api coreV1Api = mock(CoreV1Api.class);
            final String deployName = "gateway-edge-production-cluster-deployment-very-long-name-01";
            stubE2EKubernetesApi(appsV1Api, coreV1Api, deployName, currentReplicas);
            final MetricsMonitor realMonitor = createE2EMonitor(
                    appsV1Api, coreV1Api, deployName, promServer.getAddress().getPort());

            // Urgent SCALE_UP proceeds even when active_streams carries warnings.
            now = now.plusSeconds(70);
            realMonitor.monitorMetrics();
            assertEquals(4, currentReplicas.get());

            // With guard disabled (opt-in = false), scale-down proceeds after cooldown without Pod/stream completeness check.
            scaleProperties.setBlockScaleDownWithActiveStreams(false);
            inflightValue.set(0);
            now = now.plusSeconds(70);
            realMonitor.monitorMetrics();
            assertEquals(3, currentReplicas.get());
        } finally {
            promServer.stop(0);
        }
    }

    private HttpServer startE2EStreamsPromServer(final AtomicInteger currentReplicas,
                                                 final AtomicInteger sseOnPod3,
                                                 final AtomicInteger pod3SseScraped,
                                                 final AtomicBoolean includeWarnings,
                                                 final AtomicInteger inflightValue) throws Exception {
        final HttpServer promServer = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        promServer.createContext("/api/v1/query", exchange -> {
            final String raw = "POST".equals(exchange.getRequestMethod())
                    ? new String(exchange.getRequestBody().readAllBytes(), StandardCharsets.UTF_8)
                    : exchange.getRequestURI().getRawQuery();
            final String promql = URLDecoder.decode(raw.substring(raw.indexOf("query=") + 6), StandardCharsets.UTF_8);
            final String payload = promql.contains("shenyu_gateway_streams_active")
                    ? buildE2EActiveStreamsJson(
                            promql, currentReplicas.get(), sseOnPod3.get(), pod3SseScraped.get() == 1, includeWarnings.get())
                    : "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":[{\"metric\":{},\"value\":["
                            + now.getEpochSecond() + ",\"" + inflightValue.get() + "\"]}]}}";
            final byte[] bytes = payload.getBytes(StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(200, bytes.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(bytes);
            }
        });
        promServer.start();
        return promServer;
    }

    private String buildE2EActiveStreamsJson(final String promql,
                                             final int replicas,
                                             final int sseOnPod3,
                                             final boolean includePod3Sse,
                                             final boolean includeWarnings) {
        final StringBuilder expectedMatcher = new StringBuilder();
        for (int i = 1; i <= replicas; i++) {
            if (i > 1) {
                expectedMatcher.append('|');
            }
            expectedMatcher.append("gateway-6b9f7b5c8d-pod0").append(i);
        }
        assertEquals(true, promql.contains("pod=~'" + expectedMatcher + "'"));
        final StringBuilder result = new StringBuilder("[");
        for (int i = 1; i <= replicas; i++) {
            final String podName = "gateway-6b9f7b5c8d-pod0" + i;
            if (i != 3 || includePod3Sse) {
                final int sseVal = (i == 3) ? sseOnPod3 : 0;
                result.append("{\"metric\":{\"pod\":\"").append(podName)
                        .append("\",\"protocol\":\"sse\"},\"value\":[").append(now.getEpochSecond())
                        .append(",\"").append(sseVal).append("\"]},");
            }
            result.append("{\"metric\":{\"pod\":\"").append(podName)
                    .append("\",\"protocol\":\"websocket\"},\"value\":[").append(now.getEpochSecond())
                    .append(",\"0\"]},");
        }
        result.append("{\"metric\":{\"pod\":\"gateway-canary-7c8d9e1f2a-can01\",\"protocol\":\"sse\"},\"value\":[")
                .append(now.getEpochSecond()).append(",\"5\"]}]");
        final String warnings = includeWarnings ? "\"warnings\":[\"partial scrape\"]," : "";
        return "{\"status\":\"success\"," + warnings + "\"data\":{\"resultType\":\"vector\",\"result\":" + result + "}}";
    }

    private void stubE2EKubernetesApi(final AppsV1Api appsV1Api,
                                      final CoreV1Api coreV1Api,
                                      final String deployName,
                                      final AtomicInteger currentReplicas) throws Exception {
        when(appsV1Api.readNamespacedDeployment(deployName, "shenyu", null)).thenAnswer(inv -> {
            final int r = currentReplicas.get();
            return new V1Deployment()
                    .metadata(new V1ObjectMeta().name(deployName).generation(2L).resourceVersion("rv-" + r).uid("uid-1"))
                    .spec(new V1DeploymentSpec().replicas(r).selector(new V1LabelSelector().matchLabels(Map.of("app", "gateway"))))
                    .status(new V1DeploymentStatus().observedGeneration(2L).replicas(r).updatedReplicas(r).readyReplicas(r).unavailableReplicas(0));
        });
        when(appsV1Api.readNamespacedDeploymentScale(deployName, "shenyu", null)).thenAnswer(inv ->
                new V1Scale()
                        .metadata(new V1ObjectMeta().name(deployName).resourceVersion("rv-s-" + currentReplicas.get()).uid("uid-1"))
                        .spec(new V1ScaleSpec().replicas(currentReplicas.get())));
        when(coreV1Api.listNamespacedPod(
                eq("shenyu"), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), eq(500), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenAnswer(inv -> {
                    final List<V1Pod> pods = new ArrayList<>();
                    for (int i = 1; i <= currentReplicas.get(); i++) {
                        pods.add(ownedPod("gateway-6b9f7b5c8d-pod0" + i, deployName, "6b9f7b5c8d"));
                    }
                    pods.add(ownedPod("gateway-canary-7c8d9e1f2a-can01", "gateway-canary", "7c8d9e1f2a"));
                    return new V1PodList().items(pods);
                });
        when(appsV1Api.replaceNamespacedDeploymentScale(eq(deployName), eq("shenyu"),
                any(V1Scale.class), isNull(), isNull(), isNull(), isNull()))
                .thenAnswer(inv -> {
                    final V1Scale sent = inv.getArgument(2);
                    currentReplicas.set(sent.getSpec().getReplicas());
                    return sent;
                });
    }

    private MetricsMonitor createE2EMonitor(final AppsV1Api appsV1Api,
                                            final CoreV1Api coreV1Api,
                                            final String deployName,
                                            final int promPort) {
        final DeploymentProperties deploy = new DeploymentProperties();
        deploy.setNamespace("shenyu");
        deploy.setName(deployName);
        final PrometheusProperties promProps = new PrometheusProperties();
        promProps.setUrl("http://127.0.0.1:" + promPort);
        promProps.setQueries(Map.of(
                "inflight_requests", "sum(shenyu_gateway_requests_inflight{namespace='%1$s', pod=~'%3$s'})",
                "request_count", "sum(rate(http_requests_total{namespace='%1$s', pod=~'%3$s'}[1m]))"));
        scaleProperties.setScaleUpStabilizationMs(60_000L);
        scaleProperties.setScaleDownStabilizationMs(60_000L);
        scaleProperties.setStartupGraceMs(60_000L);
        scaleProperties.setBlockScaleDownWithActiveStreams(true);

        final DeploymentPodDiscovery podDiscovery = new DeploymentPodDiscovery(
                Optional.of(appsV1Api), Optional.of(coreV1Api), deploy, scaleProperties);
        final PrometheusMetricsProvider realProvider = new PrometheusMetricsProvider(
                promProps, deploy, scaleProperties, podDiscovery);
        final ActiveStreamsTelemetryClient telemetryClient = new ActiveStreamsTelemetryClient(
                promProps, deploy, scaleProperties, clock);
        final ActiveStreamsScaleDownGuard guard = new ActiveStreamsScaleDownGuard(
                scaleProperties, podDiscovery, telemetryClient, clock);
        final KubernetesScaler realScaler = new KubernetesScaler(
                Optional.of(appsV1Api), deploy, scaleProperties, guard);
        final ScaleObserver realObserver = new ScaleObserver(
                realScaler,
                new ScaleRuleEvaluator(),
                scaleProperties,
                new RuleSourceFreshnessGuard(realProvider, promProps, scaleProperties, clock),
                clock);
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(
                rule("r1", "inflight_requests", 1, "5", "50"),
                rule("r2", "request_count", 2, "5", "100")));
        return new MetricsMonitor(realProvider, scaleRuleCache, List.of(realObserver), scaleProperties, podDiscovery);
    }

    private V1Pod ownedPod(final String podName, final String ownerDeploy, final String templateHash) {
        return new V1Pod()
                .metadata(new V1ObjectMeta()
                        .name(podName)
                        .labels(Map.of("pod-template-hash", templateHash))
                        .ownerReferences(List.of(new V1OwnerReference()
                                .controller(Boolean.TRUE)
                                .kind("ReplicaSet")
                                .name(ownerDeploy + "-" + templateHash))))
                .status(new V1PodStatus().phase("Running"));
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

    @Test
    public void testRuleFreshnessProbeVetoesStaleScaleDownWithoutArmingCooldownOrBlockingScaleUp() throws Exception {
        final AtomicInteger requestValue = new AtomicInteger(1);
        final AtomicInteger probeAgeSeconds = new AtomicInteger(90);
        final AtomicInteger probeCalls = new AtomicInteger(0);
        final HttpServer promServer = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        promServer.createContext("/api/v1/query", exchange -> {
            final String raw = exchange.getRequestURI().getRawQuery();
            final String promql = URLDecoder.decode(raw.substring(raw.indexOf("query=") + 6), StandardCharsets.UTF_8);
            final boolean isProbe = promql.contains("timestamp(");
            if (isProbe) {
                probeCalls.incrementAndGet();
            }
            final String value = isProbe ? String.valueOf(probeAgeSeconds.get()) : String.valueOf(requestValue.get());
            final String payload = "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\","
                    + "\"result\":[{\"metric\":{},\"value\":[" + now.getEpochSecond() + ",\"" + value + "\"]}]}}";
            final byte[] bytes = payload.getBytes(StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(200, bytes.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(bytes);
            }
        });
        promServer.start();
        try {
            final DeploymentProperties deploy = new DeploymentProperties();
            deploy.setNamespace("shenyu");
            deploy.setName("gateway");
            final PrometheusProperties promProps = new PrometheusProperties();
            promProps.setUrl("http://127.0.0.1:" + promServer.getAddress().getPort());
            promProps.setQueries(Map.of(
                    "request_count", "sum(rate(http_requests_total{namespace='%1$s', pod=~'%3$s'}[1m]))"));
            promProps.setFreshnessQueries(Map.of(
                    "request_count", "max(time() - timestamp(http_requests_total{namespace='%1$s', pod=~'%3$s'}))"));
            final DeploymentPodDiscovery discovery = mock(DeploymentPodDiscovery.class);
            when(discovery.openRoundScope()).thenReturn(() -> { });
            scaleProperties.setSourceFreshnessMode(SourceFreshnessMode.BEST_EFFORT);
            final PrometheusMetricsProvider realProvider = new PrometheusMetricsProvider(
                    promProps, deploy, scaleProperties, discovery);
            final RuleSourceFreshnessGuard freshnessGuard = new RuleSourceFreshnessGuard(
                    realProvider, promProps, scaleProperties, clock);
            final ScaleObserver realObserver = new ScaleObserver(
                    kubernetesScaler, new ScaleRuleEvaluator(), scaleProperties, freshnessGuard, clock);
            when(scaleRuleCache.getAllRules()).thenReturn(List.of(rule("r1", "request_count", 1, "10", "100")));
            final MetricsMonitor realMonitor = new MetricsMonitor(
                    realProvider, scaleRuleCache, List.of(realObserver), scaleProperties, discovery);

            now = now.plusSeconds(130);
            // Response value[0] == now but source age is 90s (> 60s): SCALE_DOWN must be vetoed.
            realMonitor.monitorMetrics();
            verifyNoInteractions(kubernetesScaler);
            assertEquals(1, probeCalls.get());

            // Next tick (+10s later): startup grace (120s) has already elapsed; if the veto had armed the 300s
            // scale-down cooldown this tick would be skipped, so scaling down here proves veto did not arm cooldown.
            now = now.plusSeconds(10);
            probeAgeSeconds.set(15);
            realMonitor.monitorMetrics();
            verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
            assertEquals(2, probeCalls.get());

            // +10s after the applied scale-down: 300s scale-down cooldown now blocks another SCALE_DOWN.
            now = now.plusSeconds(10);
            realMonitor.monitorMetrics();
            verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
            assertEquals(2, probeCalls.get());

            // Urgent SCALE_UP proceeds even with 90s stale probe and must not invoke the probe query.
            now = now.plusSeconds(10);
            probeAgeSeconds.set(90);
            requestValue.set(150);
            realMonitor.monitorMetrics();
            verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));
            assertEquals(2, probeCalls.get());
        } finally {
            promServer.stop(0);
        }
    }

    @Test
    public void testStrictModeVetoesMissingProbeAndOffModeSkipsProbeInObserver() throws Exception {
        final ScaleRuleDO qps = rule("r1", "request_count", 1, "10", "100");
        final PrometheusProperties promProps = new PrometheusProperties();
        promProps.setFreshnessQueries(Map.of(
                "cpu_usage", "max(time() - timestamp(container_cpu_usage_seconds_total{namespace='%1$s', pod=~'%3$s'}))"));
        final RuleSourceFreshnessGuard freshnessGuard = new RuleSourceFreshnessGuard(
                metricsProvider, promProps, scaleProperties, clock);
        final ScaleObserver guardedObserver = new ScaleObserver(
                kubernetesScaler, new ScaleRuleEvaluator(), scaleProperties, freshnessGuard, clock);
        final MetricsMonitor guardedMonitor = new MetricsMonitor(
                metricsProvider, scaleRuleCache, List.of(guardedObserver), scaleProperties, mock(DeploymentPodDiscovery.class));
        now = now.plusSeconds(130);
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(qps));
        when(metricsProvider.getMetricData("request_count")).thenReturn(new MetricData("request_count", 1.0, now, false));

        scaleProperties.setSourceFreshnessMode(SourceFreshnessMode.STRICT);
        guardedMonitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        scaleProperties.setSourceFreshnessMode(SourceFreshnessMode.OFF);
        guardedMonitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
    }

    @Test
    public void testExternalScaleAppliedIsNotBlockedBySlowFreshnessProbeAndAbortsStaleScaleDown() throws Exception {
        final ScaleRuleDO qps = rule("r1", "request_count", 1, "10", "100");
        final PrometheusProperties promProps = new PrometheusProperties();
        promProps.setFreshnessQueries(Map.of(
                "request_count", "max(time() - timestamp(http_requests_total{namespace='%1$s', pod=~'%3$s'}))"));
        scaleProperties.setSourceFreshnessMode(SourceFreshnessMode.BEST_EFFORT);
        final CountDownLatch probeEntered = new CountDownLatch(1);
        final CountDownLatch releaseProbe = new CountDownLatch(1);
        final AtomicBoolean probeReturnedFresh = new AtomicBoolean(false);
        final RuleSourceFreshnessGuard freshnessGuard = new RuleSourceFreshnessGuard(
                metricsProvider, promProps, scaleProperties, clock);
        final ScaleObserver guardedObserver = new ScaleObserver(
                kubernetesScaler, new ScaleRuleEvaluator(), scaleProperties, freshnessGuard, clock);
        final MetricsMonitor guardedMonitor = new MetricsMonitor(
                metricsProvider, scaleRuleCache, List.of(guardedObserver), scaleProperties, mock(DeploymentPodDiscovery.class));
        now = now.plusSeconds(130);
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(qps));
        when(metricsProvider.getMetricData("request_count"))
                .thenReturn(new MetricData("request_count", 1.0, now, false));
        when(metricsProvider.getSourceFreshnessAgeSeconds("request_count")).thenAnswer(inv -> {
            probeEntered.countDown();
            if (!releaseProbe.await(5, TimeUnit.SECONDS)) {
                throw new AssertionError("timed out waiting to release probe");
            }
            probeReturnedFresh.set(true);
            return new MetricData("request_count", 10.0, now, false);
        });
        final ExecutorService executor = Executors.newFixedThreadPool(2);
        try {
            final Future<?> roundFuture = executor.submit(guardedMonitor::monitorMetrics);
            assertTrue(probeEntered.await(5, TimeUnit.SECONDS), "expected slow freshness probe to start");
            // Require callback to finish well before the probe's 5s wait expires, while probe I/O is still held open.
            final Future<?> callbackFuture = executor.submit(guardedObserver::onExternalScaleApplied);
            callbackFuture.get(2, TimeUnit.SECONDS);
            releaseProbe.countDown();
            roundFuture.get(5, TimeUnit.SECONDS);
            assertTrue(probeReturnedFresh.get(), "expected freshness probe to return fresh sample");
            // Post-probe cooldown re-check sees lastExternalScaleAt and aborts the stale scale-down.
            verifyNoInteractions(kubernetesScaler);
        } finally {
            releaseProbe.countDown();
            executor.shutdownNow();
        }
    }
}

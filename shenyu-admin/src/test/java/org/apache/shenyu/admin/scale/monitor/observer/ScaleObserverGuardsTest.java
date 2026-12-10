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
import org.apache.shenyu.admin.config.properties.DeploymentProperties;
import org.apache.shenyu.admin.model.entity.ScaleRuleDO;
import org.apache.shenyu.admin.scale.collector.PrometheusMetricsProvider;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.PrometheusProperties;
import org.apache.shenyu.admin.scale.config.ScaleControllerMode;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.config.SourceFreshnessMode;
import org.apache.shenyu.admin.scale.monitor.subject.MetricsMonitor;
import org.apache.shenyu.admin.scale.monitor.subject.cache.ScaleRuleCache;
import org.apache.shenyu.admin.scale.scaler.DeploymentPodDiscovery;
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
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.Predicate;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Tests holistic multi-rule evaluation, stabilization/cold-start windows, missing/stale fail-safe,
 * and configurable active-stream scale-down veto in {@link ScaleObserver} and {@link MetricsMonitor}.
 */
public final class ScaleObserverGuardsTest {

    private static final Set<String> DEFAULT_TEST_PODS = Set.of("pod-1", "pod-2");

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
        when(kubernetesScaler.scaleByAction(any(), any(), any())).thenAnswer(inv -> {
            final Predicate<Set<String>> guard = inv.getArgument(2);
            return Objects.isNull(guard) || guard.test(DEFAULT_TEST_PODS);
        });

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
        MetricData idleQps = new MetricData("request_count", 0.0);
        when(metricsProvider.getMetricData("request_count")).thenReturn(idleQps);
        when(metricsProvider.getFreshMetricData("request_count")).thenReturn(idleQps);

        // Past startup grace window
        now = now.plusSeconds(121);

        // Active streams > 0 -> vetoed by built-in per-Pod guard
        when(metricsProvider.getCompleteActiveStreamsData(eq(DEFAULT_TEST_PODS), eq(SourceFreshnessMode.STRICT)))
                .thenReturn(new MetricData("active_streams", 2.0));
        monitor.monitorMetrics();
        verify(kubernetesScaler, atLeastOnce()).scaleByAction(eq(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN)), isNull(), any());

        // Missing/stale active_streams -> fail-safe vetoed (no successful scale-down recorded)
        when(metricsProvider.getCompleteActiveStreamsData(eq(DEFAULT_TEST_PODS), eq(SourceFreshnessMode.STRICT)))
                .thenReturn(null);
        monitor.monitorMetrics();

        // Configurable tolerance threshold allows value <= threshold and advances cooldown
        scaleProperties.setMaxActiveStreamsForScaleDown(2L);
        when(metricsProvider.getCompleteActiveStreamsData(eq(DEFAULT_TEST_PODS), eq(SourceFreshnessMode.STRICT)))
                .thenReturn(new MetricData("active_streams", 2.0));
        monitor.monitorMetrics();

        // Within scale-down stabilization window -> blocked without calling kubernetesScaler again
        now = now.plusSeconds(60);
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(3)).scaleByAction(eq(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN)), isNull(), any());
    }

    @Test
    public void testColdStartGraceMissingMetricAndOpposingRulePreventScaleDown() throws Exception {
        ScaleRuleDO qps = rule("r1", "request_count", 1, "10", "100");
        ScaleRuleDO inflight = rule("r2", "inflight_requests", 2, "5", "50");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(qps, inflight));
        when(metricsProvider.getCompleteActiveStreamsData(eq(DEFAULT_TEST_PODS), eq(SourceFreshnessMode.STRICT)))
                .thenReturn(new MetricData("active_streams", 0.0));

        // During cold-start grace -> blocked even when both rules are below minimum
        when(metricsProvider.getMetricData("request_count")).thenReturn(new MetricData("request_count", 1.0));
        when(metricsProvider.getFreshMetricData("request_count")).thenReturn(new MetricData("request_count", 1.0));
        when(metricsProvider.getMetricData("inflight_requests")).thenReturn(new MetricData("inflight_requests", 1.0));
        when(metricsProvider.getFreshMetricData("inflight_requests")).thenReturn(new MetricData("inflight_requests", 1.0));
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        // Advance past startup grace, but one metric is missing -> fail-safe blocked
        now = now.plusSeconds(121);
        when(metricsProvider.getMetricData("inflight_requests")).thenReturn(null);
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        // Both metrics present, but inflight is above its minimum (neutral/hold) -> blocked
        when(metricsProvider.getMetricData("inflight_requests")).thenReturn(new MetricData("inflight_requests", 20.0));
        when(metricsProvider.getFreshMetricData("inflight_requests")).thenReturn(new MetricData("inflight_requests", 20.0));
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        // Both rules below minimum and active streams == 0 -> scale-down proceeds
        when(metricsProvider.getMetricData("inflight_requests")).thenReturn(new MetricData("inflight_requests", 1.0));
        when(metricsProvider.getFreshMetricData("inflight_requests")).thenReturn(new MetricData("inflight_requests", 1.0));
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(eq(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN)), isNull(), any());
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
        when(metricsProvider.getCompleteActiveStreamsData(eq(DEFAULT_TEST_PODS), eq(SourceFreshnessMode.OFF)))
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
        ScaleRuleDO qps = rule("r1", "request_count", 1, "10", "100");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(qps));
        MetricData idleQps = new MetricData("request_count", 1.0);
        when(metricsProvider.getMetricData("request_count")).thenReturn(idleQps);
        when(metricsProvider.getFreshMetricData("request_count")).thenReturn(idleQps);

        final MetricsMonitor defaultMonitor = new MetricsMonitor(
                metricsProvider, scaleRuleCache, List.of(defaultObserver), defaults);
        defaultMonitor.monitorMetrics();
        verify(metricsProvider, times(0)).getFreshMetricDataByQuery(eq("active_streams"), any(), any());
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
    }

    @Test
    public void testExternalScaleUpRearmsPostScaleUpGraceAgainstImmediateScaleDown() throws Exception {
        ScaleRuleDO qps = rule("r1", "request_count", 1, "10", "100");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(qps));
        MetricData idleQps = new MetricData("request_count", 1.0);
        when(metricsProvider.getMetricData("request_count")).thenReturn(idleQps);
        when(metricsProvider.getFreshMetricData("request_count")).thenReturn(idleQps);
        when(metricsProvider.getCompleteActiveStreamsData(eq(DEFAULT_TEST_PODS), eq(SourceFreshnessMode.STRICT)))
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
        verify(kubernetesScaler, times(1)).scaleByAction(eq(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN)), isNull(), any());
    }

    @Test
    public void testPrometheusWarningsBlockScaleDownIncludingActiveStreamsButAllowScaleUp() throws Exception {
        ScaleRuleDO cpu = rule("r1", "cpu_usage", 1, "20", "80");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(cpu));
        now = now.plusSeconds(130);

        // 1. Warned rule sample below minimum blocks scale-down
        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 5.0, now, true));
        when(metricsProvider.getCompleteActiveStreamsData(eq(DEFAULT_TEST_PODS), eq(SourceFreshnessMode.STRICT)))
                .thenReturn(new MetricData("active_streams", 0.0, now, false));
        monitor.monitorMetrics();
        verifyNoInteractions(kubernetesScaler);

        // 2. Clean rule sample below minimum + warned active_streams == 0 still vetoes scale-down (no scale-down cooldown armed)
        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 5.0, now, false));
        when(metricsProvider.getFreshMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 5.0, now, false));
        when(metricsProvider.getCompleteActiveStreamsData(eq(DEFAULT_TEST_PODS), eq(SourceFreshnessMode.STRICT)))
                .thenReturn(new MetricData("active_streams", 0.0, now, true));
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(eq(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN)), isNull(), any());

        // 3. Warned sample above maximum still allows urgent scale-up
        when(metricsProvider.getMetricData("cpu_usage"))
                .thenReturn(new MetricData("cpu_usage", 95.0, now, true));
        monitor.monitorMetrics();
        verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));
    }

    @Test
    public void testActiveStreamGuardEnforcesSourceFreshnessWhenInstantQueryStampsEvaluationTime() throws Exception {
        final AtomicLong scrapeAgeSeconds = new AtomicLong(90L);
        final List<String> receivedQueries = new ArrayList<>();
        scaleProperties.setActiveStreamsQuery("sum(shenyu_gateway_streams_active{namespace='%s', pod=~'%s.*'})");
        com.sun.net.httpserver.HttpServer promServer = com.sun.net.httpserver.HttpServer.create(
                new InetSocketAddress("127.0.0.1", 0), 0);
        promServer.createContext("/api/v1/query", exchange -> {
            String rawQuery = exchange.getRequestURI().getRawQuery();
            String queryParam = rawQuery.substring(rawQuery.indexOf("query=") + 6);
            String promql = URLDecoder.decode(queryParam, StandardCharsets.UTF_8);
            receivedQueries.add(promql);
            // Simulate real Prometheus instant-query semantics:
            // - Default 5m lookback returns [evaluationTime, "0"] even for a 90s-old scrape
            // - When query guards source age via timestamp(...) <= 60, 90s-old sample evaluates to empty
            boolean guardChecked = promql.contains("timestamp(") && promql.contains("<= 60");
            boolean empty = guardChecked && promql.contains("shenyu_gateway_streams_active") && scrapeAgeSeconds.get() > 60L;
            String payload = empty
                    ? "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":[]}}"
                    : "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":[{\"metric\":{},\"value\":["
                            + now.getEpochSecond() + ",\"0\"]}]}}";
            byte[] bytes = payload.getBytes(StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(200, bytes.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(bytes);
            }
        });
        promServer.start();
        try {
            PrometheusProperties promProps = new PrometheusProperties();
            promProps.setUrl("http://127.0.0.1:" + promServer.getAddress().getPort());
            promProps.setQueries(Map.of("request_count", "sum(rate(http_requests_total{namespace='%s', pod=~'%s.*'}[1m]))"));
            DeploymentProperties deploy = new DeploymentProperties();
            deploy.setNamespace("shenyu");
            deploy.setName("shenyu-bootstrap");

            PrometheusMetricsProvider realProvider = new PrometheusMetricsProvider(promProps, deploy, scaleProperties);
            ScaleObserver realObserver = new ScaleObserver(
                    kubernetesScaler, new ScaleRuleEvaluator(), realProvider, scaleProperties, clock);
            ScaleRuleDO qps = rule("r1", "request_count", 1, "10", "100");
            when(scaleRuleCache.getAllRules()).thenReturn(List.of(qps));
            MetricsMonitor realMonitor = new MetricsMonitor(realProvider, scaleRuleCache, List.of(realObserver), scaleProperties);
            now = now.plusSeconds(130);

            // 90s-old zero-stream scrape under 60s maxMetricStalenessMs -> MUST HOLD despite value[0] == now
            realMonitor.monitorMetrics();
            verifyNoInteractions(kubernetesScaler);
            assertTrue(receivedQueries.stream().anyMatch(q -> q.contains("timestamp(shenyu_gateway_streams_active")
                    && q.contains("<= 60")), "Expected source-freshness guarded query, got: " + receivedQueries);

            // 15s-old zero-stream scrape -> allowed to SCALE_DOWN
            scrapeAgeSeconds.set(15L);
            realMonitor.monitorMetrics();
            verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
        } finally {
            promServer.stop(0);
        }
    }

    @Test
    public void testEndToEndMissingPodScrapeBlocksScaleDownThenStepsDownAndReusesPodDiscovery() throws Exception {
        final AtomicInteger currentReplicas = new AtomicInteger(3);
        final AtomicInteger sseOnPod3 = new AtomicInteger(0);
        final AtomicInteger pod3SseScraped = new AtomicInteger(0);
        final com.sun.net.httpserver.HttpServer promServer = startE2EStreamsPromServer(currentReplicas, sseOnPod3, pod3SseScraped);
        try {
            final AppsV1Api appsV1Api = mock(AppsV1Api.class);
            final CoreV1Api coreV1Api = mock(CoreV1Api.class);
            final String longDeployName = "gateway-edge-production-cluster-deployment-very-long-name-01";
            stubE2EKubernetesApi(appsV1Api, coreV1Api, longDeployName, currentReplicas);
            final MetricsMonitor realMonitor = createE2EMonitor(appsV1Api, coreV1Api, longDeployName, promServer.getAddress().getPort());

            now = now.plusSeconds(70);
            realMonitor.monitorMetrics();
            assertEquals(3, currentReplicas.get());
            verify(coreV1Api, times(1)).listNamespacedPod(
                    eq("shenyu"), isNull(), isNull(), isNull(), isNull(),
                    eq("app=gateway"), isNull(), isNull(), isNull(), isNull(), isNull(), isNull());

            now = now.plusSeconds(70);
            pod3SseScraped.set(1);
            sseOnPod3.set(1);
            realMonitor.monitorMetrics();
            assertEquals(3, currentReplicas.get());

            now = now.plusSeconds(70);
            sseOnPod3.set(0);
            realMonitor.monitorMetrics();
            assertEquals(2, currentReplicas.get());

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

    private com.sun.net.httpserver.HttpServer startE2EStreamsPromServer(final AtomicInteger currentReplicas,
                                                                        final AtomicInteger sseOnPod3,
                                                                        final AtomicInteger pod3SseScraped) throws Exception {
        final com.sun.net.httpserver.HttpServer promServer = com.sun.net.httpserver.HttpServer.create(
                new InetSocketAddress("127.0.0.1", 0), 0);
        promServer.createContext("/api/v1/query", exchange -> {
            final String raw = exchange.getRequestURI().getRawQuery();
            final String promql = URLDecoder.decode(raw.substring(raw.indexOf("query=") + 6), StandardCharsets.UTF_8);
            final String payload = promql.contains("shenyu_gateway_streams_active")
                    ? buildE2EActiveStreamsJson(currentReplicas.get(), sseOnPod3.get(), pod3SseScraped.get() == 1)
                    : "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":[{\"metric\":{},\"value\":["
                            + now.getEpochSecond() + ",\"0\"]}]}}";
            final byte[] bytes = payload.getBytes(StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(200, bytes.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(bytes);
            }
        });
        promServer.start();
        return promServer;
    }

    private String buildE2EActiveStreamsJson(final int replicas, final int sseOnPod3, final boolean includePod3Sse) {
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
        return "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":" + result + "}}";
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
        when(coreV1Api.listNamespacedPod(
                eq("shenyu"), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), isNull(), isNull(), isNull(), isNull(), isNull(), isNull()))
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
                "inflight_requests", "sum(shenyu_gateway_requests_inflight{namespace='%s', pod=~'%s-[a-z0-9]{1,10}-[a-z0-9]{5}'} "
                        + "and on(namespace, pod) (shenyu_gateway_draining == 0))",
                "request_count", "sum(rate(http_requests_total{namespace='%s', pod=~'%s-[a-z0-9]{1,10}-[a-z0-9]{5}'}[1m]))"));
        scaleProperties.setScaleDownStabilizationMs(60_000L);
        scaleProperties.setStartupGraceMs(60_000L);
        scaleProperties.setBlockScaleDownWithActiveStreams(true);
        scaleProperties.setActiveStreamsQuery(null);

        final DeploymentPodDiscovery podDiscovery = new DeploymentPodDiscovery(
                Optional.of(appsV1Api), Optional.of(coreV1Api), deploy, scaleProperties);
        final PrometheusMetricsProvider realProvider = new PrometheusMetricsProvider(
                promProps, deploy, scaleProperties, Optional.of(podDiscovery));
        final KubernetesScaler realScaler = new KubernetesScaler(
                Optional.of(appsV1Api), Optional.of(podDiscovery), deploy, scaleProperties);
        final ScaleObserver realObserver = new ScaleObserver(
                realScaler, new ScaleRuleEvaluator(), realProvider, scaleProperties, clock);
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(
                rule("r1", "inflight_requests", 1, "5", "50"),
                rule("r2", "request_count", 2, "5", "100")));
        return new MetricsMonitor(realProvider, scaleRuleCache, List.of(realObserver), scaleProperties, Optional.of(podDiscovery));
    }

    private V1Pod ownedPod(final String podName, final String ownerDeploy, final String templateHash) {
        return new V1Pod()
                .metadata(new V1ObjectMeta()
                        .name(podName)
                        .labels(Map.of("pod-template-hash", templateHash))
                        .ownerReferences(List.of(new V1OwnerReference()
                                .kind("ReplicaSet")
                                .name(ownerDeploy + "-" + templateHash))))
                .status(new V1PodStatus().phase("Running"));
    }

    @Test
    public void testEnabledRuleSourceFreshnessVetoesScaleDownWithoutBlockingScaleUp() throws Exception {
        final AtomicLong ageSeconds = new AtomicLong(90L);
        final AtomicLong pendingValue = new AtomicLong(0L);
        final List<String> receivedQueries = new ArrayList<>();
        com.sun.net.httpserver.HttpServer promServer = startRuleFreshnessPromServer(ageSeconds, pendingValue, receivedQueries);
        try {
            MetricsMonitor realMonitor = createRealPromMonitor(promServer.getAddress().getPort());
            now = now.plusSeconds(130);

            // 90s-old rule samples inside 5m lookback -> MUST HOLD despite active_streams=0 and instant value[0]==now
            realMonitor.monitorMetrics();
            verifyNoInteractions(kubernetesScaler);
            assertTrue(receivedQueries.stream().anyMatch(q ->
                    q.contains("timestamp(shenyu_httpclient_pool_pending_acquires") && q.contains("<= 60")));

            // Also verify with active-stream guard disabled (default) -> stale rule samples STILL veto SCALE_DOWN
            scaleProperties.setBlockScaleDownWithActiveStreams(false);
            realMonitor.monitorMetrics();
            verifyNoInteractions(kubernetesScaler);

            // Urgent SCALE_UP on high pending count must NOT be blocked even if rule source sample is 90s old
            pendingValue.set(100L);
            realMonitor.monitorMetrics();
            verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));

            // Once cooldown passes and all rule samples become fresh (15s old) -> SCALE_DOWN proceeds and checks all 3 queries
            now = now.plusSeconds(130);
            pendingValue.set(0L);
            ageSeconds.set(15L);
            receivedQueries.clear();
            realMonitor.monitorMetrics();
            verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
            assertTrue(receivedQueries.stream().anyMatch(q ->
                    q.contains("timestamp(shenyu_httpclient_pool_pending_acquires") && q.contains("<= 60")));
            assertTrue(receivedQueries.stream().anyMatch(q ->
                    q.contains("timestamp(shenyu_gateway_requests_inflight") && q.contains("<= 60")));
            assertTrue(receivedQueries.stream().anyMatch(q ->
                    q.contains("timestamp(shenyu_gateway_draining) and on(namespace, pod)") && q.contains("<= 60")));
            assertTrue(receivedQueries.stream().anyMatch(q ->
                    q.contains("timestamp(http_requests_total") && q.contains("<= 60")));
        } finally {
            promServer.stop(0);
        }
    }

    @Test
    public void testUnprovenCustomRuleQueryVetoesScaleDownFailClosedWithoutBlockingScaleUp() throws Exception {
        final AtomicLong pendingValue = new AtomicLong(0L);
        final List<String> receivedQueries = new ArrayList<>();
        com.sun.net.httpserver.HttpServer promServer = startRuleFreshnessPromServer(
                new AtomicLong(15L), pendingValue, receivedQueries);
        try {
            PrometheusProperties promProps = new PrometheusProperties();
            promProps.setUrl("http://127.0.0.1:" + promServer.getAddress().getPort());
            promProps.setQueries(Map.of(
                    "pool_pending", "sum(last_over_time(shenyu_httpclient_pool_pending_acquires[5m]))",
                    "custom_composite", "sum(a) + sum(b)"));
            DeploymentProperties deploy = new DeploymentProperties();
            deploy.setNamespace("shenyu");
            deploy.setName("shenyu-bootstrap");
            scaleProperties.setBlockScaleDownWithActiveStreams(false);
            scaleProperties.setSourceFreshnessMode(SourceFreshnessMode.STRICT);
            PrometheusMetricsProvider realProvider = new PrometheusMetricsProvider(promProps, deploy, scaleProperties);
            ScaleObserver realObserver = new ScaleObserver(
                    kubernetesScaler, new ScaleRuleEvaluator(), realProvider, scaleProperties, clock);
            when(scaleRuleCache.getAllRules()).thenReturn(List.of(
                    rule("r1", "pool_pending", 1, "1", "10"),
                    rule("r2", "custom_composite", 2, "1", "20")));
            MetricsMonitor realMonitor = new MetricsMonitor(
                    realProvider, scaleRuleCache, List.of(realObserver), scaleProperties);
            now = now.plusSeconds(130);

            // Unproven source freshness -> SCALE_DOWN MUST veto fail-closed
            realMonitor.monitorMetrics();
            verifyNoInteractions(kubernetesScaler);

            // Urgent SCALE_UP on high value still succeeds via ordinary getMetricData polling
            pendingValue.set(100L);
            realMonitor.monitorMetrics();
            verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));
        } finally {
            promServer.stop(0);
        }
    }

    @Test
    public void testBestEffortDefaultAllowsCustomRuleScaleDownWithFallback() throws Exception {
        final AtomicLong pendingValue = new AtomicLong(0L);
        final List<String> receivedQueries = new ArrayList<>();
        final com.sun.net.httpserver.HttpServer promServer = startRuleFreshnessPromServer(
                new AtomicLong(15L), pendingValue, receivedQueries);
        try {
            final PrometheusProperties promProps = new PrometheusProperties();
            promProps.setUrl("http://127.0.0.1:" + promServer.getAddress().getPort());
            promProps.setQueries(Map.of(
                    "pool_pending", "sum(last_over_time(shenyu_httpclient_pool_pending_acquires[5m]))",
                    "custom_composite", "sum(a) + sum(b)"));
            final DeploymentProperties deploy = new DeploymentProperties();
            deploy.setNamespace("shenyu");
            deploy.setName("shenyu-bootstrap");
            scaleProperties.setBlockScaleDownWithActiveStreams(false);
            assertEquals(SourceFreshnessMode.BEST_EFFORT, scaleProperties.getSourceFreshnessMode());

            final PrometheusMetricsProvider realProvider =
                    new PrometheusMetricsProvider(promProps, deploy, scaleProperties);
            final ScaleObserver realObserver = new ScaleObserver(
                    kubernetesScaler, new ScaleRuleEvaluator(), realProvider, scaleProperties, clock);
            when(scaleRuleCache.getAllRules()).thenReturn(List.of(
                    rule("r1", "pool_pending", 1, "1", "10"),
                    rule("r2", "custom_composite", 2, "1", "20")));
            final MetricsMonitor realMonitor = new MetricsMonitor(
                    realProvider, scaleRuleCache, List.of(realObserver), scaleProperties);
            now = now.plusSeconds(130);

            realMonitor.monitorMetrics();

            verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
            assertTrue(receivedQueries.contains("sum(a) + sum(b)"));
            assertFalse(receivedQueries.stream()
                    .filter(q -> q.contains("sum(a) + sum(b)"))
                    .anyMatch(q -> q.contains("timestamp(")));
        } finally {
            promServer.stop(0);
        }
    }

    @Test
    public void testOffModeSkipsRuleSourceFreshnessRecheckAndActiveStreamsRewrite() throws Exception {
        scaleProperties.setSourceFreshnessMode(SourceFreshnessMode.OFF);
        now = now.plusSeconds(121);
        final ScaleRuleDO qps = rule("r1", "request_count", 1, "10", "100");
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(qps));
        when(metricsProvider.getMetricData("request_count")).thenReturn(new MetricData("request_count", 1.0, now));
        when(metricsProvider.getCompleteActiveStreamsData(eq(DEFAULT_TEST_PODS), eq(SourceFreshnessMode.OFF)))
                .thenReturn(new MetricData("active_streams", 0.0, now));

        monitor.monitorMetrics();

        verify(metricsProvider, never()).getFreshMetricData("request_count");
        verify(metricsProvider, times(1))
                .getCompleteActiveStreamsData(eq(DEFAULT_TEST_PODS), eq(SourceFreshnessMode.OFF));
        verify(kubernetesScaler, times(1)).scaleByAction(eq(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN)), isNull(), any());
    }

    @Test
    public void testActiveStreamsRemainsStrictUnderDefaultBestEffortMode() throws Exception {
        final AtomicLong scrapeAgeSeconds = new AtomicLong(90L);
        final List<String> receivedQueries = new ArrayList<>();
        final com.sun.net.httpserver.HttpServer promServer = startRuleFreshnessPromServer(
                scrapeAgeSeconds, new AtomicLong(0L), receivedQueries);
        try {
            final PrometheusProperties promProps = new PrometheusProperties();
            promProps.setUrl("http://127.0.0.1:" + promServer.getAddress().getPort());
            promProps.setQueries(Map.of("request_count", "sum(rate(http_requests_total{namespace='%s', pod=~'%s.*'}[1m]))"));
            final DeploymentProperties deploy = new DeploymentProperties();
            deploy.setNamespace("shenyu");
            deploy.setName("shenyu-bootstrap");

            // Default source-freshness-mode=best-effort still vetoes custom active-streams-query whose bound (<= 300s) > 60s
            scaleProperties.setBlockScaleDownWithActiveStreams(true);
            scaleProperties.setMaxMetricStalenessMs(60_000L);
            scaleProperties.setActiveStreamsQuery(
                    "sum(shenyu_gateway_streams_active{namespace='%1$s', pod=~'%2$s.*'}) "
                            + "and on() (max(time() - timestamp(shenyu_gateway_streams_active{namespace='%1$s', pod=~'%2$s.*'})) <= 300)");
            final PrometheusMetricsProvider realProvider =
                    new PrometheusMetricsProvider(promProps, deploy, scaleProperties);
            final ScaleObserver realObserver = new ScaleObserver(
                    kubernetesScaler, new ScaleRuleEvaluator(), realProvider, scaleProperties, clock);
            when(scaleRuleCache.getAllRules()).thenReturn(List.of(rule("r1", "request_count", 1, "10", "100")));
            final MetricsMonitor realMonitor = new MetricsMonitor(
                    realProvider, scaleRuleCache, List.of(realObserver), scaleProperties);
            now = now.plusSeconds(130);

            realMonitor.monitorMetrics();
            verifyNoInteractions(kubernetesScaler);
            assertFalse(receivedQueries.stream().anyMatch(q -> q.contains("shenyu_gateway_streams_active")));

            // Tightening the custom bound to <= 60s with a fresh 15s scrape authorizes scale-down
            scaleProperties.setActiveStreamsQuery(scaleProperties.getActiveStreamsQuery().replace("<= 300", "<= 60"));
            scrapeAgeSeconds.set(15L);
            realMonitor.monitorMetrics();
            verify(kubernetesScaler, times(1)).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
        } finally {
            promServer.stop(0);
        }
    }

    private com.sun.net.httpserver.HttpServer startRuleFreshnessPromServer(final AtomicLong ageSeconds,
                                                                           final AtomicLong pendingValue,
                                                                           final List<String> receivedQueries) throws Exception {
        com.sun.net.httpserver.HttpServer promServer = com.sun.net.httpserver.HttpServer.create(
                new InetSocketAddress("127.0.0.1", 0), 0);
        promServer.createContext("/api/v1/query", exchange -> {
            String rawQuery = exchange.getRequestURI().getRawQuery();
            String promql = URLDecoder.decode(rawQuery.substring(rawQuery.indexOf("query=") + 6), StandardCharsets.UTF_8);
            receivedQueries.add(promql);
            boolean guardChecked = promql.contains("timestamp(") && promql.contains("<= 60");
            boolean empty = guardChecked && !promql.contains("shenyu_gateway_streams_active") && ageSeconds.get() > 60L;
            String value = promql.contains("shenyu_httpclient_pool_pending_acquires")
                    ? Long.toString(pendingValue.get()) : "0";
            String payload = empty
                    ? "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":[]}}"
                    : "{\"status\":\"success\",\"data\":{\"resultType\":\"vector\",\"result\":[{\"metric\":{},\"value\":["
                            + now.getEpochSecond() + ",\"" + value + "\"]}]}}";
            byte[] bytes = payload.getBytes(StandardCharsets.UTF_8);
            exchange.sendResponseHeaders(200, bytes.length);
            try (OutputStream out = exchange.getResponseBody()) {
                out.write(bytes);
            }
        });
        promServer.start();
        return promServer;
    }

    private MetricsMonitor createRealPromMonitor(final int port) {
        PrometheusProperties promProps = new PrometheusProperties();
        promProps.setUrl("http://127.0.0.1:" + port);
        promProps.setQueries(Map.of(
                "pool_pending", "sum(shenyu_httpclient_pool_pending_acquires{namespace='%s', pod=~'%s.*'})",
                "inflight_requests", "sum(shenyu_gateway_requests_inflight{namespace='%s', pod=~'%s.*'} "
                        + "and on(namespace, pod) (shenyu_gateway_draining == 0))",
                "request_count", "sum(rate(http_requests_total{namespace='%s', pod=~'%s.*'}[1m]))"));
        DeploymentProperties deploy = new DeploymentProperties();
        deploy.setNamespace("shenyu");
        deploy.setName("shenyu-bootstrap");

        scaleProperties.setBlockScaleDownWithActiveStreams(true);
        PrometheusMetricsProvider realProvider = new PrometheusMetricsProvider(promProps, deploy, scaleProperties);
        ScaleObserver realObserver = new ScaleObserver(
                kubernetesScaler, new ScaleRuleEvaluator(), realProvider, scaleProperties, clock);
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(
                rule("r1", "pool_pending", 1, "1", "10"),
                rule("r2", "inflight_requests", 2, "1", "20"),
                rule("r3", "request_count", 3, "5", "100")));
        return new MetricsMonitor(realProvider, scaleRuleCache, List.of(realObserver), scaleProperties);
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

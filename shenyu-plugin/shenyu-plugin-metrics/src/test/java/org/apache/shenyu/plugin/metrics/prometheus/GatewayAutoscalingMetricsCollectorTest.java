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

package org.apache.shenyu.plugin.metrics.prometheus;

import io.prometheus.client.Collector.MetricFamilySamples;
import io.prometheus.client.CollectorRegistry;
import org.apache.shenyu.common.metrics.AiStreamRetirementMetrics;
import org.apache.shenyu.common.metrics.AiStreamRetirementMetrics.Snapshot;
import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.apache.shenyu.common.metrics.HttpClientPoolAutoscalingMetrics;
import org.apache.shenyu.common.metrics.HttpClientPoolAutoscalingMetrics.Outcome;
import org.apache.shenyu.common.metrics.McpSessionRetirementMetrics;
import org.apache.shenyu.plugin.metrics.constant.LabelNames;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests for {@link GatewayAutoscalingMetricsCollector}.
 */
public final class GatewayAutoscalingMetricsCollectorTest {

    private static final String POOL_NAME = "shenyu-proxy";

    private CollectorRegistry registry;

    private GatewayAutoscalingMetricsCollector collector;

    private HttpClientPoolAutoscalingMetrics httpPool;

    @BeforeEach
    public void setUp() {
        GatewayRuntimeMetrics.reset();
        registry = new CollectorRegistry();
        collector = new GatewayAutoscalingMetricsCollector().register(registry);
    }

    @AfterEach
    public void tearDown() {
        if (Objects.nonNull(httpPool)) {
            httpPool.unregister();
        }
        GatewayRuntimeMetrics.reset();
        registry.clear();
    }

    @Test
    public void testAlwaysEmitsZeroStreamSeriesWhenIdle() {
        assertEquals(0.0, registry.getSampleValue(LabelNames.GATEWAY_REQUESTS_INFLIGHT));
        assertEquals(0.0, registry.getSampleValue(LabelNames.GATEWAY_DRAINING));
        assertEquals(0.0, registry.getSampleValue(LabelNames.GATEWAY_STREAMS_ACTIVE,
                new String[]{"protocol"}, new String[]{"sse"}));
        assertEquals(0.0, registry.getSampleValue(LabelNames.GATEWAY_STREAMS_ACTIVE,
                new String[]{"protocol"}, new String[]{"websocket"}));
    }

    @Test
    public void testRetirementAggregatesLiveSessionsAndNearestGraceAcrossGateways() {
        try (AiStreamRetirementMetrics idle = AiStreamRetirementMetrics.register(() -> new Snapshot(0, 0));
             AiStreamRetirementMetrics first = AiStreamRetirementMetrics.register(() -> new Snapshot(2, 3500));
             AiStreamRetirementMetrics broken = AiStreamRetirementMetrics.register(() -> {
                 throw new IllegalStateException("source unavailable");
             })) {
            try (AiStreamRetirementMetrics second = AiStreamRetirementMetrics.register(() -> new Snapshot(1, 250))) {
                assertEquals(3.0, registry.getSampleValue(LabelNames.AI_PROXY_STREAMS_RETIRING));
                assertEquals(0.25, registry.getSampleValue(LabelNames.AI_PROXY_STREAM_RETIREMENT_GRACE_REMAINING_SECONDS));
            }
            assertEquals(2.0, registry.getSampleValue(LabelNames.AI_PROXY_STREAMS_RETIRING));
            assertEquals(3.5, registry.getSampleValue(LabelNames.AI_PROXY_STREAM_RETIREMENT_GRACE_REMAINING_SECONDS));
        }
        assertEquals(0.0, registry.getSampleValue(LabelNames.AI_PROXY_STREAMS_RETIRING));
        assertEquals(0.0, registry.getSampleValue(LabelNames.AI_PROXY_STREAM_RETIREMENT_GRACE_REMAINING_SECONDS));
    }

    @Test
    public void testRetirementSourceLimitAndSlotReuse() {
        List<AiStreamRetirementMetrics> sources = new ArrayList<>();
        try {
            for (int i = 0; i < 16; i++) {
                sources.add(AiStreamRetirementMetrics.register(() -> new Snapshot(1, 1000)));
            }
            try (AiStreamRetirementMetrics overflow = AiStreamRetirementMetrics.register(() -> new Snapshot(2, 100))) {
                assertEquals(16.0, registry.getSampleValue(LabelNames.AI_PROXY_STREAMS_RETIRING));
                assertEquals(1.0, registry.getSampleValue(LabelNames.AI_PROXY_STREAM_RETIREMENT_GRACE_REMAINING_SECONDS));
            }
            sources.remove(0).close();
            try (AiStreamRetirementMetrics replacement = AiStreamRetirementMetrics.register(() -> new Snapshot(2, 100))) {
                assertEquals(17.0, registry.getSampleValue(LabelNames.AI_PROXY_STREAMS_RETIRING));
                assertEquals(0.1, registry.getSampleValue(LabelNames.AI_PROXY_STREAM_RETIREMENT_GRACE_REMAINING_SECONDS));
            }
        } finally {
            sources.forEach(AiStreamRetirementMetrics::close);
        }
        assertTrue(AiStreamRetirementMetrics.snapshots().isEmpty());
    }

    @Test
    public void testMcpRetirementAggregatesLiveSessionsAndNearestGraceAcrossGateways() {
        try (McpSessionRetirementMetrics idle = McpSessionRetirementMetrics.register(() -> new McpSessionRetirementMetrics.Snapshot(0, 0));
             McpSessionRetirementMetrics first = McpSessionRetirementMetrics.register(() -> new McpSessionRetirementMetrics.Snapshot(2, 3500));
             McpSessionRetirementMetrics broken = McpSessionRetirementMetrics.register(() -> {
                 throw new IllegalStateException("source unavailable");
             })) {
            try (McpSessionRetirementMetrics second = McpSessionRetirementMetrics.register(() -> new McpSessionRetirementMetrics.Snapshot(1, 250))) {
                assertEquals(3.0, registry.getSampleValue(LabelNames.MCP_SERVER_SESSIONS_RETIRING));
                assertEquals(0.25, registry.getSampleValue(LabelNames.MCP_SERVER_SESSION_RETIREMENT_GRACE_REMAINING_SECONDS));
            }
            assertEquals(2.0, registry.getSampleValue(LabelNames.MCP_SERVER_SESSIONS_RETIRING));
            assertEquals(3.5, registry.getSampleValue(LabelNames.MCP_SERVER_SESSION_RETIREMENT_GRACE_REMAINING_SECONDS));
        }
        assertEquals(0.0, registry.getSampleValue(LabelNames.MCP_SERVER_SESSIONS_RETIRING));
        assertEquals(0.0, registry.getSampleValue(LabelNames.MCP_SERVER_SESSION_RETIREMENT_GRACE_REMAINING_SECONDS));
    }

    @Test
    public void testMcpRetirementSourceLimitAndSlotReuse() {
        List<McpSessionRetirementMetrics> sources = new ArrayList<>();
        try {
            for (int i = 0; i < 16; i++) {
                sources.add(McpSessionRetirementMetrics.register(() -> new McpSessionRetirementMetrics.Snapshot(1, 1000)));
            }
            try (McpSessionRetirementMetrics overflow = McpSessionRetirementMetrics.register(() -> new McpSessionRetirementMetrics.Snapshot(2, 100))) {
                assertEquals(16.0, registry.getSampleValue(LabelNames.MCP_SERVER_SESSIONS_RETIRING));
                assertEquals(1.0, registry.getSampleValue(LabelNames.MCP_SERVER_SESSION_RETIREMENT_GRACE_REMAINING_SECONDS));
            }
            sources.remove(0).close();
            try (McpSessionRetirementMetrics replacement = McpSessionRetirementMetrics.register(() -> new McpSessionRetirementMetrics.Snapshot(2, 100))) {
                assertEquals(17.0, registry.getSampleValue(LabelNames.MCP_SERVER_SESSIONS_RETIRING));
                assertEquals(0.1, registry.getSampleValue(LabelNames.MCP_SERVER_SESSION_RETIREMENT_GRACE_REMAINING_SECONDS));
            }
        } finally {
            sources.forEach(McpSessionRetirementMetrics::close);
        }
        assertTrue(McpSessionRetirementMetrics.snapshots().isEmpty());
    }

    @Test
    public void testExportsLiveRuntimeAndHttpPoolSamplesWithBoundedLabels() {
        GatewayRuntimeMetrics.incrementInFlightRequests();
        GatewayRuntimeMetrics.incrementSseStreams();
        GatewayRuntimeMetrics.incrementWebSocketStreams();
        GatewayRuntimeMetrics.incrementWebSocketStreams();
        GatewayRuntimeMetrics.beginDraining();
        GatewayRuntimeMetrics.registerThreadPool(GatewayRuntimeMetrics.SHARED_POOL_NAME,
                () -> 4L, () -> 32L, () -> 7L, () -> 2L);

        httpPool = new HttpClientPoolAutoscalingMetrics(POOL_NAME, 128, 256);
        httpPool.register();
        httpPool.registerPoolMetrics("p1", () -> 1);
        httpPool.recordOutcome(Outcome.REJECTED);

        assertEquals(1.0, registry.getSampleValue(LabelNames.GATEWAY_REQUESTS_INFLIGHT));
        assertEquals(1.0, registry.getSampleValue(LabelNames.GATEWAY_DRAINING));
        assertEquals(1.0, registry.getSampleValue(LabelNames.GATEWAY_STREAMS_ACTIVE,
                new String[]{"protocol"}, new String[]{"sse"}));
        assertEquals(2.0, registry.getSampleValue(LabelNames.GATEWAY_STREAMS_ACTIVE,
                new String[]{"protocol"}, new String[]{"websocket"}));

        assertEquals(4.0, registry.getSampleValue(LabelNames.GATEWAY_THREADPOOL_ACTIVE_THREADS,
                new String[]{"pool"}, new String[]{"shared"}));
        assertEquals(32.0, registry.getSampleValue(LabelNames.GATEWAY_THREADPOOL_MAX_THREADS,
                new String[]{"pool"}, new String[]{"shared"}));
        assertEquals(7.0, registry.getSampleValue(LabelNames.GATEWAY_THREADPOOL_QUEUE_SIZE,
                new String[]{"pool"}, new String[]{"shared"}));
        assertEquals(2.0, registry.getSampleValue(LabelNames.GATEWAY_THREADPOOL_REJECTED_TOTAL,
                new String[]{"pool"}, new String[]{"shared"}));

        assertEquals(1.0, registry.getSampleValue(LabelNames.HTTPCLIENT_POOL_PENDING_ACQUIRES,
                new String[]{"pool"}, new String[]{POOL_NAME}));
        assertEquals(128.0, registry.getSampleValue(LabelNames.HTTPCLIENT_POOL_MAX_CONNECTIONS,
                new String[]{"pool"}, new String[]{POOL_NAME}));
        assertEquals(256.0, registry.getSampleValue(LabelNames.HTTPCLIENT_POOL_MAX_PENDING_ACQUIRES,
                new String[]{"pool"}, new String[]{POOL_NAME}));
        assertEquals(1.0, registry.getSampleValue(LabelNames.HTTPCLIENT_POOL_ACQUIRE_TOTAL,
                new String[]{"pool", "outcome"}, new String[]{POOL_NAME, "rejected"}));

        Set<List<String>> allowedLabels = Set.of(
                List.of(), List.of("protocol"), List.of("pool"), List.of("pool", "outcome"));
        registry.metricFamilySamples().asIterator().forEachRemaining(family ->
                family.samples.forEach(sample -> assertTrue(allowedLabels.contains(sample.labelNames),
                        "Unexpected label set: " + sample.labelNames)));
    }

    @Test
    public void testAggregatesSameNamedHttpPoolsIntoSingleSeries() {
        HttpClientPoolAutoscalingMetrics first = new HttpClientPoolAutoscalingMetrics(POOL_NAME, 32, 64);
        HttpClientPoolAutoscalingMetrics second = new HttpClientPoolAutoscalingMetrics(POOL_NAME, 16, 32);
        first.register();
        second.register();
        try {
            first.registerPoolMetrics("p1", () -> 2);
            second.registerPoolMetrics("p2", () -> 3);
            first.recordOutcome(Outcome.SUCCESS);
            second.recordOutcome(Outcome.SUCCESS);

            assertEquals(5.0, registry.getSampleValue(LabelNames.HTTPCLIENT_POOL_PENDING_ACQUIRES,
                    new String[]{"pool"}, new String[]{POOL_NAME}));
            assertEquals(48.0, registry.getSampleValue(LabelNames.HTTPCLIENT_POOL_MAX_CONNECTIONS,
                    new String[]{"pool"}, new String[]{POOL_NAME}));
            assertEquals(2.0, registry.getSampleValue(LabelNames.HTTPCLIENT_POOL_ACQUIRE_TOTAL,
                    new String[]{"pool", "outcome"}, new String[]{POOL_NAME, "success"}));
        } finally {
            first.unregister();
            second.unregister();
        }
    }

    @Test
    public void testDescribeEmitsAllMetricFamilies() {
        Set<String> familyNames = new HashSet<>();
        for (MetricFamilySamples family : collector.describe()) {
            familyNames.add(family.name);
        }
        // Prometheus simpleclient strips the "_total" suffix from CounterMetricFamily.name while keeping it on sample names.
        assertEquals(Set.of(
                LabelNames.GATEWAY_REQUESTS_INFLIGHT,
                LabelNames.GATEWAY_STREAMS_ACTIVE,
                LabelNames.AI_PROXY_STREAMS_RETIRING,
                LabelNames.AI_PROXY_STREAM_RETIREMENT_GRACE_REMAINING_SECONDS,
                LabelNames.MCP_SERVER_SESSIONS_RETIRING,
                LabelNames.MCP_SERVER_SESSION_RETIREMENT_GRACE_REMAINING_SECONDS,
                LabelNames.GATEWAY_DRAINING,
                LabelNames.GATEWAY_THREADPOOL_ACTIVE_THREADS,
                LabelNames.GATEWAY_THREADPOOL_MAX_THREADS,
                LabelNames.GATEWAY_THREADPOOL_QUEUE_SIZE,
                "shenyu_gateway_threadpool_rejected",
                LabelNames.HTTPCLIENT_POOL_PENDING_ACQUIRES,
                LabelNames.HTTPCLIENT_POOL_MAX_CONNECTIONS,
                LabelNames.HTTPCLIENT_POOL_MAX_PENDING_ACQUIRES,
                "shenyu_httpclient_pool_acquire"), familyNames);
    }
}

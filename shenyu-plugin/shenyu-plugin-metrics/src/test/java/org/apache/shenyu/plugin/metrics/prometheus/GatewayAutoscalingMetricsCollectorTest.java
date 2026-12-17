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

import io.prometheus.client.CollectorRegistry;
import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.apache.shenyu.plugin.metrics.constant.LabelNames;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests for {@link GatewayAutoscalingMetricsCollector}.
 */
public final class GatewayAutoscalingMetricsCollectorTest {

    private CollectorRegistry registry;

    @BeforeEach
    public void setUp() {
        GatewayRuntimeMetrics.reset();
        registry = new CollectorRegistry();
        new GatewayAutoscalingMetricsCollector().register(registry);
    }

    @AfterEach
    public void tearDown() {
        GatewayRuntimeMetrics.reset();
        registry.clear();
    }

    @Test
    public void testAlwaysEmitsZeroStreamSeriesWhenIdle() {
        assertEquals(0.0, registry.getSampleValue(LabelNames.GATEWAY_REQUESTS_INFLIGHT));
        assertEquals(0.0, registry.getSampleValue(LabelNames.GATEWAY_STREAMS_ACTIVE,
                new String[]{"protocol"}, new String[]{"sse"}));
        assertEquals(0.0, registry.getSampleValue(LabelNames.GATEWAY_STREAMS_ACTIVE,
                new String[]{"protocol"}, new String[]{"websocket"}));
    }

    @Test
    public void testExportsLiveInFlightAndStreamSamplesWithBoundedLabels() {
        GatewayRuntimeMetrics.incrementInFlightRequests();
        GatewayRuntimeMetrics.incrementSseStreams();
        GatewayRuntimeMetrics.incrementWebSocketStreams();
        GatewayRuntimeMetrics.incrementWebSocketStreams();

        assertEquals(1.0, registry.getSampleValue(LabelNames.GATEWAY_REQUESTS_INFLIGHT));
        assertEquals(1.0, registry.getSampleValue(LabelNames.GATEWAY_STREAMS_ACTIVE,
                new String[]{"protocol"}, new String[]{"sse"}));
        assertEquals(2.0, registry.getSampleValue(LabelNames.GATEWAY_STREAMS_ACTIVE,
                new String[]{"protocol"}, new String[]{"websocket"}));

        Set<List<String>> allowedLabels = Set.of(List.of(), List.of("protocol"));
        registry.metricFamilySamples().asIterator().forEachRemaining(family ->
                family.samples.forEach(sample -> assertTrue(allowedLabels.contains(sample.labelNames),
                        "Unexpected label set: " + sample.labelNames)));
    }
}

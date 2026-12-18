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

import io.prometheus.client.Collector;
import io.prometheus.client.GaugeMetricFamily;
import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.apache.shenyu.plugin.metrics.constant.LabelNames;

import java.util.ArrayList;
import java.util.List;

/**
 * On-scrape Prometheus collector for bounded gateway in-flight request
 * and active SSE/WebSocket stream metrics.
 */
public final class GatewayAutoscalingMetricsCollector extends Collector implements Collector.Describable {

    private static final List<String> PROTOCOL_LABELS = List.of("protocol");

    private static final String PROTOCOL_SSE = "sse";

    private static final String PROTOCOL_WEBSOCKET = "websocket";

    @Override
    public List<MetricFamilySamples> collect() {
        return buildSamples(true);
    }

    @Override
    public List<MetricFamilySamples> describe() {
        return buildSamples(false);
    }

    private List<MetricFamilySamples> buildSamples(final boolean includeLiveValues) {
        List<MetricFamilySamples> families = new ArrayList<>(2);
        families.add(new GaugeMetricFamily(
                LabelNames.GATEWAY_REQUESTS_INFLIGHT,
                "Active gateway requests currently executing in ShenyuWebHandler",
                includeLiveValues ? GatewayRuntimeMetrics.getInFlightRequests() : 0.0));
        GaugeMetricFamily streams = new GaugeMetricFamily(
                LabelNames.GATEWAY_STREAMS_ACTIVE,
                "Active long-lived gateway streams by protocol",
                PROTOCOL_LABELS);
        if (includeLiveValues) {
            streams.addMetric(List.of(PROTOCOL_SSE), GatewayRuntimeMetrics.getActiveSseStreams());
            streams.addMetric(List.of(PROTOCOL_WEBSOCKET), GatewayRuntimeMetrics.getActiveWebSocketStreams());
        }
        families.add(streams);
        return families;
    }
}

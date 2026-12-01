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
import io.prometheus.client.CounterMetricFamily;
import io.prometheus.client.GaugeMetricFamily;
import org.apache.shenyu.common.metrics.AdaptiveConcurrencyMetrics;

import java.util.List;

/**
 * On-scrape Prometheus collector for bounded adaptive upstream concurrency control metrics.
 */
public final class AdaptiveConcurrencyMetricsCollector extends Collector implements Collector.Describable {

    private static final double NANOS_PER_MILLI = 1_000_000.0d;

    private static final String GROUP_LABEL = "group";

    private static final String OUTCOME_LABEL = "outcome";

    private static final String DIRECTION_LABEL = "direction";

    @Override
    public List<MetricFamilySamples> collect() {
        return samples(AdaptiveConcurrencyMetrics.snapshots());
    }

    @Override
    public List<MetricFamilySamples> describe() {
        return samples(List.of());
    }

    private List<MetricFamilySamples> samples(final List<AdaptiveConcurrencyMetrics.Snapshot> states) {
        GaugeMetricFamily limit = new GaugeMetricFamily(
                "shenyu_adaptive_concurrency_limit",
                "Current adaptive upstream concurrency limit per bounded group",
                List.of(GROUP_LABEL));
        GaugeMetricFamily inFlight = new GaugeMetricFamily(
                "shenyu_adaptive_concurrency_inflight",
                "Current admitted in-flight upstream attempts per bounded group",
                List.of(GROUP_LABEL));
        GaugeMetricFamily baseRttMillis = new GaugeMetricFamily(
                "shenyu_adaptive_concurrency_base_rtt_millis",
                "Observed unloaded baseline minimum RTT in milliseconds per bounded group",
                List.of(GROUP_LABEL));
        CounterMetricFamily decisions = new CounterMetricFamily(
                "shenyu_adaptive_concurrency_decisions",
                "Adaptive concurrency admission decisions per bounded group and outcome",
                List.of(GROUP_LABEL, OUTCOME_LABEL));
        CounterMetricFamily adjustments = new CounterMetricFamily(
                "shenyu_adaptive_concurrency_adjustments",
                "Adaptive concurrency limit adjustments per bounded group and direction",
                List.of(GROUP_LABEL, DIRECTION_LABEL));

        for (AdaptiveConcurrencyMetrics.Snapshot state : states) {
            List<String> groupLabel = List.of(state.group());
            limit.addMetric(groupLabel, state.limit());
            inFlight.addMetric(groupLabel, state.inFlight());
            baseRttMillis.addMetric(groupLabel, state.baseRttNanos() / NANOS_PER_MILLI);
            decisions.addMetric(List.of(state.group(), "admitted"), state.admitted());
            decisions.addMetric(List.of(state.group(), "rejected"), state.rejected());
            decisions.addMetric(List.of(state.group(), "would_reject"), state.wouldReject());
            adjustments.addMetric(List.of(state.group(), "increase"), state.increases());
            adjustments.addMetric(List.of(state.group(), "decrease"), state.decreases());
        }
        return List.of(limit, inFlight, baseRttMillis, decisions, adjustments);
    }
}

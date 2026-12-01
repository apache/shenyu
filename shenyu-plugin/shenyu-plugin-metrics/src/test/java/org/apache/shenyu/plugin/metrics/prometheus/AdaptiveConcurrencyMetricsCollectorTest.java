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
import org.apache.shenyu.common.metrics.AdaptiveConcurrencyMetrics;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests for {@link AdaptiveConcurrencyMetricsCollector}.
 */
public final class AdaptiveConcurrencyMetricsCollectorTest {

    @Test
    void testExportsBoundedMetricFamilies() {
        AdaptiveConcurrencyMetrics.Snapshot snapshot = new AdaptiveConcurrencyMetrics.Snapshot(
                "orders-svc", 24, 6, 12_500_000L, 120L, 4L, 2L, 3L, 1L);
        try (AdaptiveConcurrencyMetrics ignored = AdaptiveConcurrencyMetrics.register(() -> List.of(snapshot))) {
            List<Collector.MetricFamilySamples> families = new AdaptiveConcurrencyMetricsCollector().collect();
            assertEquals(5, families.size());
            List<String> sampleNames = families.stream()
                    .flatMap(f -> f.samples.stream().map(s -> s.name))
                    .distinct()
                    .toList();
            assertTrue(sampleNames.contains("shenyu_adaptive_concurrency_limit"));
            assertTrue(sampleNames.contains("shenyu_adaptive_concurrency_inflight"));
            assertTrue(sampleNames.contains("shenyu_adaptive_concurrency_base_rtt_millis"));
            assertTrue(sampleNames.contains("shenyu_adaptive_concurrency_decisions_total"));
            assertTrue(sampleNames.contains("shenyu_adaptive_concurrency_adjustments_total"));

            double limitVal = families.stream()
                    .filter(f -> "shenyu_adaptive_concurrency_limit".equals(f.name))
                    .flatMap(f -> f.samples.stream())
                    .filter(s -> s.labelValues.equals(List.of("orders-svc")))
                    .findFirst().orElseThrow().value;
            assertEquals(24.0d, limitVal);
        }
    }
}

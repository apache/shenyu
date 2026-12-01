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

package org.apache.shenyu.common.metrics;

import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Tests for {@link AdaptiveConcurrencyMetrics}.
 */
public final class AdaptiveConcurrencyMetricsTest {

    @Test
    void testBoundsCardinalityWithOverflowBucket() {
        List<AdaptiveConcurrencyMetrics.Snapshot> raw = new ArrayList<>();
        for (int i = 0; i < 5; i++) {
            raw.add(new AdaptiveConcurrencyMetrics.Snapshot(
                    "g-" + i, 10, 2, 5_000_000L, 100L, 3L, 1L, 2L, 1L));
        }
        List<AdaptiveConcurrencyMetrics.Snapshot> bounded = AdaptiveConcurrencyMetrics.boundCardinality(raw, 3);
        assertEquals(4, bounded.size());
        AdaptiveConcurrencyMetrics.Snapshot overflow = bounded.get(3);
        assertEquals(AdaptiveConcurrencyMetrics.OVERFLOW_GROUP, overflow.group());
        assertEquals(20, overflow.limit());
        assertEquals(4, overflow.inFlight());
        assertEquals(200L, overflow.admitted());
        assertEquals(6L, overflow.rejected());
        assertEquals(2L, overflow.wouldReject());
    }

    @Test
    void testRegisterAndCloseRemovesSource() {
        AdaptiveConcurrencyMetrics.Snapshot snapshot = new AdaptiveConcurrencyMetrics.Snapshot(
                "test-group", 20, 3, 1_000_000L, 50L, 1L, 0L, 2L, 1L);
        try (AdaptiveConcurrencyMetrics ignored = AdaptiveConcurrencyMetrics.register(() -> List.of(snapshot))) {
            assertEquals(1, AdaptiveConcurrencyMetrics.snapshots().stream()
                    .filter(s -> "test-group".equals(s.group())).count());
        }
        assertEquals(0, AdaptiveConcurrencyMetrics.snapshots().stream()
                .filter(s -> "test-group".equals(s.group())).count());
    }
}

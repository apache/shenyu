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
                    "r-" + i, 10, 2, 5_000_000L, 100L, 3L, 1L, 2L, 1L));
        }
        List<AdaptiveConcurrencyMetrics.Snapshot> bounded = AdaptiveConcurrencyMetrics.boundCardinality(raw, 3);
        assertEquals(4, bounded.size());
        assertEquals("r-0", bounded.get(0).rule());
        assertEquals("r-1", bounded.get(1).rule());
        assertEquals("r-2", bounded.get(2).rule());
        AdaptiveConcurrencyMetrics.Snapshot overflow = bounded.get(3);
        assertEquals(AdaptiveConcurrencyMetrics.OVERFLOW_RULE, overflow.rule());
        assertEquals(20, overflow.limit());
        assertEquals(4, overflow.inFlight());
        assertEquals(200L, overflow.admitted());
        assertEquals(6L, overflow.rejected());
        assertEquals(2L, overflow.wouldReject());
    }

    @Test
    void testMergesDuplicateRuleLabelsBeforeBounding() {
        List<AdaptiveConcurrencyMetrics.Snapshot> raw = List.of(
                new AdaptiveConcurrencyMetrics.Snapshot("A", 10, 1, 4_000_000L, 10L, 1L, 0L, 1L, 0L),
                new AdaptiveConcurrencyMetrics.Snapshot("B", 20, 3, 6_000_000L, 30L, 2L, 1L, 0L, 1L),
                new AdaptiveConcurrencyMetrics.Snapshot("A", 15, 2, 8_000_000L, 20L, 3L, 2L, 2L, 1L));
        List<AdaptiveConcurrencyMetrics.Snapshot> bounded = AdaptiveConcurrencyMetrics.boundCardinality(raw, 1);
        assertEquals(2, bounded.size());
        AdaptiveConcurrencyMetrics.Snapshot mergedA = bounded.get(0);
        assertEquals("A", mergedA.rule());
        assertEquals(25, mergedA.limit());
        assertEquals(3, mergedA.inFlight());
        assertEquals(6_000_000L, mergedA.baseRttNanos());
        assertEquals(30L, mergedA.admitted());
        assertEquals(4L, mergedA.rejected());
        assertEquals(2L, mergedA.wouldReject());
        AdaptiveConcurrencyMetrics.Snapshot overflow = bounded.get(1);
        assertEquals(AdaptiveConcurrencyMetrics.OVERFLOW_RULE, overflow.rule());
        assertEquals(20, overflow.limit());
        assertEquals(30L, overflow.admitted());
    }

    @Test
    void testRoutesOverflowRuleCollisionAndNullRuleIntoSingleOverflowBucket() {
        List<AdaptiveConcurrencyMetrics.Snapshot> raw = List.of(
                new AdaptiveConcurrencyMetrics.Snapshot(
                        AdaptiveConcurrencyMetrics.OVERFLOW_RULE, 5, 1, 2_000_000L, 10L, 0L, 0L, 0L, 0L),
                new AdaptiveConcurrencyMetrics.Snapshot(null, 3, 1, 0L, 5L, 1L, 0L, 0L, 0L),
                new AdaptiveConcurrencyMetrics.Snapshot("r-1", 10, 2, 4_000_000L, 20L, 0L, 0L, 0L, 0L),
                new AdaptiveConcurrencyMetrics.Snapshot("r-2", 12, 1, 4_000_000L, 25L, 0L, 0L, 0L, 0L));
        List<AdaptiveConcurrencyMetrics.Snapshot> bounded = AdaptiveConcurrencyMetrics.boundCardinality(raw, 1);
        assertEquals(2, bounded.size());
        assertEquals("r-1", bounded.get(0).rule());
        AdaptiveConcurrencyMetrics.Snapshot overflow = bounded.get(1);
        assertEquals(AdaptiveConcurrencyMetrics.OVERFLOW_RULE, overflow.rule());
        assertEquals(20, overflow.limit());
        assertEquals(40L, overflow.admitted());
        assertEquals(1L, overflow.rejected());
    }

    @Test
    void testExactMaxExportedRulesBoundary() {
        List<AdaptiveConcurrencyMetrics.Snapshot> exactlyMax = new ArrayList<>();
        for (int i = 0; i < AdaptiveConcurrencyMetrics.MAX_EXPORTED_RULES; i++) {
            exactlyMax.add(new AdaptiveConcurrencyMetrics.Snapshot(
                    String.format("r-%02d", i), 10, 1, 1_000_000L, 1L, 0L, 0L, 0L, 0L));
        }
        List<AdaptiveConcurrencyMetrics.Snapshot> exactBounded =
                AdaptiveConcurrencyMetrics.boundCardinality(exactlyMax, AdaptiveConcurrencyMetrics.MAX_EXPORTED_RULES);
        assertEquals(AdaptiveConcurrencyMetrics.MAX_EXPORTED_RULES, exactBounded.size());
        assertEquals("r-63", exactBounded.get(AdaptiveConcurrencyMetrics.MAX_EXPORTED_RULES - 1).rule());

        List<AdaptiveConcurrencyMetrics.Snapshot> overByOne = new ArrayList<>(exactlyMax);
        overByOne.add(new AdaptiveConcurrencyMetrics.Snapshot("r-64", 10, 1, 1_000_000L, 1L, 0L, 0L, 0L, 0L));
        List<AdaptiveConcurrencyMetrics.Snapshot> overflowBounded =
                AdaptiveConcurrencyMetrics.boundCardinality(overByOne, AdaptiveConcurrencyMetrics.MAX_EXPORTED_RULES);
        assertEquals(AdaptiveConcurrencyMetrics.MAX_EXPORTED_RULES + 1, overflowBounded.size());
        assertEquals(AdaptiveConcurrencyMetrics.OVERFLOW_RULE,
                overflowBounded.get(AdaptiveConcurrencyMetrics.MAX_EXPORTED_RULES).rule());
    }

    @Test
    void testRegisterAndCloseRemovesSource() {
        AdaptiveConcurrencyMetrics.Snapshot snapshot = new AdaptiveConcurrencyMetrics.Snapshot(
                "test-rule", 20, 3, 1_000_000L, 50L, 1L, 0L, 2L, 1L);
        try (AdaptiveConcurrencyMetrics ignored = AdaptiveConcurrencyMetrics.register(() -> List.of(snapshot))) {
            assertEquals(1, AdaptiveConcurrencyMetrics.snapshots().stream()
                    .filter(s -> "test-rule".equals(s.rule())).count());
        }
        assertEquals(0, AdaptiveConcurrencyMetrics.snapshots().stream()
                .filter(s -> "test-rule".equals(s.rule())).count());
    }

    @Test
    void testOrderingIsDeterministicByRuleKey() {
        List<AdaptiveConcurrencyMetrics.Snapshot> raw = List.of(
                new AdaptiveConcurrencyMetrics.Snapshot("sel-b_r1", 10, 1, 2_000_000L, 10L, 0L, 0L, 0L, 0L),
                new AdaptiveConcurrencyMetrics.Snapshot("sel-a_r2", 12, 2, 3_000_000L, 20L, 1L, 0L, 0L, 0L),
                new AdaptiveConcurrencyMetrics.Snapshot("sel-a_r1", 15, 1, 4_000_000L, 30L, 0L, 0L, 0L, 0L),
                new AdaptiveConcurrencyMetrics.Snapshot("sel-c_r1", 8, 1, 1_000_000L, 5L, 0L, 0L, 0L, 0L));

        List<AdaptiveConcurrencyMetrics.Snapshot> bounded = AdaptiveConcurrencyMetrics.boundCardinality(raw, 2);
        assertEquals(3, bounded.size());
        assertEquals("sel-a_r1", bounded.get(0).rule());
        assertEquals("sel-a_r2", bounded.get(1).rule());
        assertEquals(AdaptiveConcurrencyMetrics.OVERFLOW_RULE, bounded.get(2).rule());
    }
}

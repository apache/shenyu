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

package org.apache.shenyu.plugin.api.context;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * Tests canary routing observations and metric partition attribution.
 */
class CanaryContextTest {

    private static final String SELECTOR_ID = "selector-1";

    private static final String RULE_ID = "rule-1";

    private static final long DECISION_DURATION_NANOS = 80_000L;

    @Test
    void testKeepsInitialRoutingMetadata() {
        CanaryContext context = new CanaryContext(SELECTOR_ID, RULE_ID, "canary", "stable",
                CanaryContext.CANARY_POOL_EMPTY, null, DECISION_DURATION_NANOS);

        assertEquals(SELECTOR_ID, context.getSelectorId());
        assertEquals(RULE_ID, context.getRuleId());
        assertEquals("canary", context.getIntendedPartition());
        assertEquals("stable", context.getActualPartition());
        assertEquals(CanaryContext.CANARY_POOL_EMPTY, context.getFallbackReason());
        assertNull(context.getRejectReason());
        assertEquals(DECISION_DURATION_NANOS, context.getDecisionDurationNanos());
        assertEquals("stable", context.getMetricPartition());
    }

    @ParameterizedTest
    @ValueSource(strings = {"stable", "canary"})
    void testAttributesUnselectedRequestToIntendedPartition(final String intendedPartition) {
        CanaryContext context = new CanaryContext(SELECTOR_ID, RULE_ID, intendedPartition, null,
                null, CanaryContext.NO_UPSTREAM_SELECTED, DECISION_DURATION_NANOS);

        assertNull(context.getActualPartition());
        assertEquals(CanaryContext.NO_UPSTREAM_SELECTED, context.getRejectReason());
        assertEquals(intendedPartition, context.getMetricPartition());
    }

    @Test
    void testMetricPartitionFollowsActualPartitionSelectionAndReset() {
        CanaryContext context = new CanaryContext(SELECTOR_ID, RULE_ID, "canary", null,
                null, null, DECISION_DURATION_NANOS);

        context.setActualPartition("stable");
        assertEquals("stable", context.getActualPartition());
        assertEquals("stable", context.getMetricPartition());

        context.setActualPartition("canary");
        assertEquals("canary", context.getMetricPartition());

        context.setActualPartition(null);
        assertNull(context.getActualPartition());
        assertEquals("canary", context.getMetricPartition());
    }

    @Test
    void testFallbackAndRejectReasonsCanBeUpdatedAndCleared() {
        CanaryContext context = new CanaryContext(SELECTOR_ID, RULE_ID, "canary", null,
                CanaryContext.CANARY_POOL_EMPTY, CanaryContext.CANARY_POOL_EMPTY, DECISION_DURATION_NANOS);

        context.setFallbackReason(null);
        context.setRejectReason(CanaryContext.NO_UPSTREAM_SELECTED);
        assertNull(context.getFallbackReason());
        assertEquals(CanaryContext.NO_UPSTREAM_SELECTED, context.getRejectReason());

        context.setFallbackReason(CanaryContext.CANARY_POOL_EMPTY);
        context.setRejectReason(null);
        assertEquals(CanaryContext.CANARY_POOL_EMPTY, context.getFallbackReason());
        assertNull(context.getRejectReason());
    }
}

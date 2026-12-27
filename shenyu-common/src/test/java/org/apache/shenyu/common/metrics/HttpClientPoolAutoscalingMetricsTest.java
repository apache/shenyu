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

import org.apache.shenyu.common.metrics.HttpClientPoolAutoscalingMetrics.Outcome;
import org.apache.shenyu.common.metrics.HttpClientPoolAutoscalingMetrics.PoolSnapshot;
import org.junit.jupiter.api.Test;

import java.util.UUID;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests for {@link HttpClientPoolAutoscalingMetrics}.
 */
public final class HttpClientPoolAutoscalingMetricsTest {

    @Test
    public void testBlankPoolNameRejected() {
        assertThrows(NullPointerException.class,
                () -> new HttpClientPoolAutoscalingMetrics(null, 32, 64));
        assertThrows(IllegalArgumentException.class,
                () -> new HttpClientPoolAutoscalingMetrics(" ", 32, 64));
    }

    @Test
    public void testHttpClientPoolMetricsLifecycleAndClamping() {
        String poolName = "test-pool-metrics-" + UUID.randomUUID();
        HttpClientPoolAutoscalingMetrics pool = new HttpClientPoolAutoscalingMetrics(poolName, 32, 64);
        pool.register();
        try {
            pool.registerPoolMetrics("endpoint-1", () -> 2);
            pool.registerPoolMetrics("endpoint-2", () -> -1);
            assertEquals(2L, pool.getPendingAcquires());
            pool.unregisterPoolMetrics("endpoint-1");
            assertEquals(0L, pool.getPendingAcquires());
            pool.setExternalPendingSupplier(() -> 4L);
            assertEquals(4L, pool.getPendingAcquires());
            pool.setExternalPendingSupplier(() -> -3L);
            assertEquals(0L, pool.getPendingAcquires());

            pool.recordOutcome(Outcome.REJECTED);
            assertEquals(1L, pool.getOutcomeCount(Outcome.REJECTED));
            assertEquals("rejected", Outcome.REJECTED.labelValue());
            assertTrue(HttpClientPoolAutoscalingMetrics.registered().contains(pool));

            // Overlapping registration: both active same-named instances stay registered and aggregate cleanly.
            HttpClientPoolAutoscalingMetrics replacement = new HttpClientPoolAutoscalingMetrics(poolName, 64, 128);
            replacement.registerPoolMetrics("endpoint-3", () -> 5);
            replacement.recordOutcome(Outcome.REJECTED);
            replacement.recordOutcome(Outcome.REJECTED);
            replacement.register();
            try {
                assertTrue(HttpClientPoolAutoscalingMetrics.registered().contains(pool));
                assertTrue(HttpClientPoolAutoscalingMetrics.registered().contains(replacement));
                PoolSnapshot aggregated = findSnapshot(poolName);
                assertEquals(5L, aggregated.pendingAcquires());
                assertEquals(96L, aggregated.maxConnections());
                assertEquals(192L, aggregated.maxPendingAcquires());
                assertEquals(3L, aggregated.outcomeCount(Outcome.REJECTED));

                pool.unregister();
                pool.unregister();
                assertFalse(HttpClientPoolAutoscalingMetrics.registered().contains(pool));
                assertTrue(HttpClientPoolAutoscalingMetrics.registered().contains(replacement));
                PoolSnapshot remaining = findSnapshot(poolName);
                assertEquals(5L, remaining.pendingAcquires());
                assertEquals(64L, remaining.maxConnections());
                assertEquals(128L, remaining.maxPendingAcquires());
                // Cumulative outcome counters must not decrease while same-named replacement remains active.
                assertEquals(3L, remaining.outcomeCount(Outcome.REJECTED));
                // Late acquisition callbacks on retired providers must still accumulate monotonically.
                pool.recordOutcome(Outcome.REJECTED);
                assertEquals(4L, findSnapshot(poolName).outcomeCount(Outcome.REJECTED));
            } finally {
                replacement.unregister();
            }
        } finally {
            pool.unregister();
        }
        assertFalse(HttpClientPoolAutoscalingMetrics.registered().contains(pool));
    }

    @Test
    public void testSameNamedExternalPendingSuppliersAreNotMultiplied() {
        String poolName = "metered-shared-" + UUID.randomUUID();
        HttpClientPoolAutoscalingMetrics first = new HttpClientPoolAutoscalingMetrics(poolName, 16, 32);
        HttpClientPoolAutoscalingMetrics second = new HttpClientPoolAutoscalingMetrics(poolName, 16, 32);
        first.setExternalPendingSupplier(() -> 5L);
        second.setExternalPendingSupplier(() -> 5L);
        first.register();
        second.register();
        try {
            assertEquals(5L, findSnapshot(poolName).pendingAcquires());
            first.unregister();
            assertEquals(5L, findSnapshot(poolName).pendingAcquires());
        } finally {
            first.unregister();
            second.unregister();
        }
    }

    private PoolSnapshot findSnapshot(final String poolName) {
        return HttpClientPoolAutoscalingMetrics.snapshots().stream()
                .filter(snapshot -> poolName.equals(snapshot.poolName()))
                .findFirst()
                .orElseThrow();
    }
}

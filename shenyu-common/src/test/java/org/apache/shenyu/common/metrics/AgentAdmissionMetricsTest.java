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

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AgentAdmissionMetrics}.
 */
final class AgentAdmissionMetricsTest {

    @Test
    void testAggregatesScopedSnapshotsIsolatesFailuresAndCleansUpOnClose() {
        AgentAdmissionMetrics.Snapshot global = new AgentAdmissionMetrics.Snapshot(
                AgentAdmissionMetrics.Scope.GLOBAL, 5, 2, 32, 64, 1L);
        AgentAdmissionMetrics.Snapshot local = new AgentAdmissionMetrics.Snapshot(
                AgentAdmissionMetrics.Scope.LOCAL, 2, 0, 16, 32, 0L);
        AgentAdmissionMetrics.Snapshot remote = new AgentAdmissionMetrics.Snapshot(
                AgentAdmissionMetrics.Scope.REMOTE, 3, 2, 16, 32, 1L);

        try (AgentAdmissionMetrics firstController = AgentAdmissionMetrics.register(() -> List.of(global, local));
             AgentAdmissionMetrics secondController = AgentAdmissionMetrics.register(() -> List.of(remote));
             AgentAdmissionMetrics brokenController = AgentAdmissionMetrics.register(() -> {
                 throw new IllegalStateException("controller unavailable");
             })) {
            List<AgentAdmissionMetrics.Snapshot> captured = AgentAdmissionMetrics.snapshots();
            assertTrue(captured.contains(global));
            assertTrue(captured.contains(local));
            assertTrue(captured.contains(remote));
            assertEquals(5, global.inFlight());
            assertEquals(64, global.queueLimit());
            assertEquals(1L, global.rejected());
            assertThrows(UnsupportedOperationException.class, () -> captured.add(global));
        }

        List<AgentAdmissionMetrics.Snapshot> afterClose = AgentAdmissionMetrics.snapshots();
        assertFalse(afterClose.contains(global));
        assertFalse(afterClose.contains(remote));
    }
}

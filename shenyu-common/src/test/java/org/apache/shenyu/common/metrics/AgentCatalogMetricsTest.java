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

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AgentCatalogMetrics}.
 */
final class AgentCatalogMetricsTest {

    @Test
    void testRejectsNullSupplierRegistration() {
        assertThrows(NullPointerException.class, () -> AgentCatalogMetrics.register(null));
    }

    @Test
    void testCollectsHealthyAndFailedSnapshotsAndRemovesOnClose() {
        AgentCatalogMetrics.Snapshot healthy = new AgentCatalogMetrics.Snapshot(true, false, 2, 3, 4, 1, false);
        AgentCatalogMetrics.Snapshot unavailableFallback = new AgentCatalogMetrics.Snapshot(false, false, 0, 0, 0, 0, true);

        try (AgentCatalogMetrics healthyReg = AgentCatalogMetrics.register(() -> healthy);
             AgentCatalogMetrics throwingReg = AgentCatalogMetrics.register(() -> {
                 throw new IllegalStateException("supplier failure");
             });
             AgentCatalogMetrics nullReturningReg = AgentCatalogMetrics.register(() -> null)) {
            List<AgentCatalogMetrics.Snapshot> snapshots = AgentCatalogMetrics.snapshots();
            assertTrue(snapshots.contains(healthy));
            long failedCount = snapshots.stream().filter(unavailableFallback::equals).count();
            assertTrue(failedCount >= 2L);
            assertThrows(UnsupportedOperationException.class, () -> snapshots.add(healthy));
            assertTrue(healthy.available());
            assertFalse(healthy.failed());
        }

        assertFalse(AgentCatalogMetrics.snapshots().contains(healthy));
    }
}

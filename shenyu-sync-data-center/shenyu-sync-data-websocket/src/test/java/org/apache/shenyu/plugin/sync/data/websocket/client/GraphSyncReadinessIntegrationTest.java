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

package org.apache.shenyu.plugin.sync.data.websocket.client;

import org.apache.shenyu.common.dto.WebsocketSyncFrame;
import org.apache.shenyu.sync.data.api.GraphActivationStatus;
import org.apache.shenyu.sync.data.api.GraphExecutionReadinessTracker;
import org.apache.shenyu.sync.data.api.GraphSyncStage;
import org.junit.jupiter.api.Test;

import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Verifies connection-local {@link InitialSyncState} boundaries stay decoupled from per-instance
 * {@link GraphExecutionReadinessTracker} activation across multiple connections and reconnects.
 */
public final class GraphSyncReadinessIntegrationTest {

    private static final String NS_DEFAULT = "649330b6-c2d7-4edc-be8e-8a54df9eb385";

    private static final String GRAPH_ID = "g-ws-main";

    @Test
    public void multipleConnectionLocalStatesAndReconnectRemainDecoupledFromGraphActivation() {
        AtomicBoolean wsStartupLatch = new AtomicBoolean();
        GraphExecutionReadinessTracker tracker = new GraphExecutionReadinessTracker(
                GraphActivationStatus.ExecutorMode.GRAPH, NS_DEFAULT, GRAPH_ID);

        InitialSyncState primaryConnection = new InitialSyncState(wsStartupLatch,
                () -> tracker.markTransportSyncCompleted(true));
        InitialSyncState secondaryConnection = new InitialSyncState(wsStartupLatch,
                () -> tracker.markTransportSyncCompleted(true));

        String primaryAttempt = primaryConnection.begin();
        String secondaryAttempt = secondaryConnection.begin();

        // Primary applies a graph frame; secondary cannot finalize primary's attempt.
        primaryConnection.accept(new WebsocketSyncFrame(primaryAttempt, 0, "graph-v1"), payload -> {
            tracker.onGraphReceived(NS_DEFAULT, GRAPH_ID, 1L);
            tracker.onGraphApplied(NS_DEFAULT, GRAPH_ID, 1L);
        });
        secondaryConnection.accept(new WebsocketSyncFrame(primaryAttempt, 1, null), payload -> { });
        assertFalse(wsStartupLatch.get());
        assertFalse(tracker.isExecutionReady());

        // Primary completes initial sync: startup latch becomes true, yet GRAPH is still not ready
        // because required plugins and compilation have not completed.
        primaryConnection.accept(new WebsocketSyncFrame(primaryAttempt, 1, null), payload -> { });
        assertTrue(wsStartupLatch.get());
        assertTrue(primaryConnection.isComplete());
        assertFalse(secondaryConnection.isComplete());
        assertTrue(tracker.currentStatus().isTransportSyncCompleted());
        assertEquals(GraphSyncStage.APPLIED, tracker.currentStatus().getStage());
        assertFalse(tracker.isExecutionReady());

        // Late plugin installation and compilation activate revision 1.
        assertTrue(tracker.onPluginsReady(GRAPH_ID, 1L));
        assertTrue(tracker.onPlanCompiled(GRAPH_ID, 1L));
        assertTrue(tracker.onPlanActivated(GRAPH_ID, 1L));
        assertTrue(tracker.isExecutionReady());

        // Reconnect on secondary connection receives a broken candidate revision 2.
        secondaryConnection.invalidate();
        String reconnectAttempt = secondaryConnection.begin();
        secondaryConnection.accept(new WebsocketSyncFrame(reconnectAttempt, 0, "graph-v2-bad"), payload -> {
            tracker.onGraphReceived(NS_DEFAULT, GRAPH_ID, 2L);
            tracker.onGraphApplied(NS_DEFAULT, GRAPH_ID, 2L);
            tracker.onCompilationFailed(GRAPH_ID, 2L, "unknown condition operator");
        });
        secondaryConnection.accept(new WebsocketSyncFrame(reconnectAttempt, 1, null), payload -> { });
        assertTrue(secondaryConnection.isComplete());

        // Active revision 1 remains serving traffic while candidate 2 is recorded as failed.
        GraphActivationStatus status = tracker.currentStatus();
        assertEquals(1L, status.getActiveRevision());
        assertEquals(2L, status.getCandidateRevision());
        assertEquals(GraphSyncStage.FAILED, status.getStage());
        assertTrue(status.isExecutionReady());
    }
}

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

package org.apache.shenyu.sync.data.api;

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests {@link GraphExecutionReadinessTracker} lifecycle transitions, ordering, failure isolation,
 * and transport-agnostic readiness semantics.
 */
public final class GraphExecutionReadinessTrackerTest {

    private static final String NS_PROD = "ns-prod";

    private static final String NS_STAGING = "ns-staging";

    private static final String GRAPH_ID = "g-gateway";

    @Test
    public void syncCompletionBeforeDelayedGraphActivationDoesNotReportGraphReady() {
        GraphExecutionReadinessTracker tracker = new GraphExecutionReadinessTracker(
                GraphActivationStatus.ExecutorMode.GRAPH, NS_PROD, GRAPH_ID);

        // Transport sync (WebSocket or HTTP) finishes first before plugins and plan activation.
        tracker.markTransportSyncCompleted(true);
        assertTrue(tracker.currentStatus().isTransportSyncCompleted());
        assertFalse(tracker.isExecutionReady(), "GRAPH must not report ready before plan activation");

        assertTrue(tracker.onGraphReceived(NS_PROD, GRAPH_ID, 1L));
        assertEquals(GraphSyncStage.RECEIVED, tracker.currentStatus().getStage());
        assertFalse(tracker.isExecutionReady());

        assertTrue(tracker.onGraphApplied(NS_PROD, GRAPH_ID, 1L));
        assertEquals(GraphSyncStage.APPLIED, tracker.currentStatus().getStage());
        assertFalse(tracker.isExecutionReady());

        // Late plugin dependencies arrive after config sync completed.
        assertTrue(tracker.onPluginsReady(GRAPH_ID, 1L));
        assertEquals(GraphSyncStage.PLUGIN_READY, tracker.currentStatus().getStage());
        assertFalse(tracker.isExecutionReady());

        assertTrue(tracker.onPlanCompiled(GRAPH_ID, 1L));
        assertEquals(GraphSyncStage.COMPILED, tracker.currentStatus().getStage());
        assertFalse(tracker.isExecutionReady());

        assertTrue(tracker.onPlanActivated(GRAPH_ID, 1L));
        GraphActivationStatus status = tracker.currentStatus();
        assertEquals(GraphSyncStage.ACTIVE, status.getStage());
        assertEquals(GRAPH_ID, status.getActiveGraphId());
        assertEquals(1L, status.getActiveRevision());
        assertTrue(status.isGraphPlanActive());
        assertTrue(status.isExecutionReady());
    }

    @Test
    public void reorderedStaleRevisionAndForeignNamespaceAreIgnored() {
        GraphExecutionReadinessTracker tracker = new GraphExecutionReadinessTracker(
                GraphActivationStatus.ExecutorMode.GRAPH, NS_PROD, GRAPH_ID);
        tracker.markTransportSyncCompleted(true);

        assertFalse(tracker.onGraphReceived(NS_STAGING, GRAPH_ID, 1L));
        assertFalse(tracker.onGraphReceived(NS_PROD, "other-graph", 1L));

        assertTrue(tracker.onGraphApplied(NS_PROD, GRAPH_ID, 5L));
        assertTrue(tracker.onPluginsReady(GRAPH_ID, 5L));
        assertTrue(tracker.onPlanCompiled(GRAPH_ID, 5L));
        assertTrue(tracker.onPlanActivated(GRAPH_ID, 5L));

        assertFalse(tracker.onGraphReceived(NS_PROD, GRAPH_ID, 4L), "older revision must be ignored");
        assertFalse(tracker.onGraphApplied(NS_PROD, GRAPH_ID, 4L), "older revision must be ignored");
        assertEquals(5L, tracker.currentStatus().getActiveRevision());
        assertEquals(GraphSyncStage.ACTIVE, tracker.currentStatus().getStage());
    }

    @Test
    public void compileFailurePreservesExistingActivePlanAndRejectsStartupWithoutFallback() {
        GraphExecutionReadinessTracker tracker = new GraphExecutionReadinessTracker(
                GraphActivationStatus.ExecutorMode.GRAPH, NS_PROD, GRAPH_ID);
        tracker.markTransportSyncCompleted(true);

        // Startup compile failure: remains not ready with no implicit fallback to LEGACY.
        assertTrue(tracker.onGraphApplied(NS_PROD, GRAPH_ID, 1L));
        assertTrue(tracker.onCompilationFailed(GRAPH_ID, 1L, "missing HTTP_URI producer"));
        GraphActivationStatus startupFailed = tracker.currentStatus();
        assertEquals(GraphSyncStage.FAILED, startupFailed.getStage());
        assertEquals(GraphActivationStatus.ExecutorMode.GRAPH, startupFailed.getExecutorMode());
        assertEquals("missing HTTP_URI producer", startupFailed.getFailureReason());
        assertFalse(startupFailed.isGraphPlanActive());
        assertFalse(startupFailed.isExecutionReady());

        // Later valid revision activates cleanly.
        assertTrue(tracker.onGraphApplied(NS_PROD, GRAPH_ID, 2L));
        assertTrue(tracker.onPluginsReady(GRAPH_ID, 2L));
        assertTrue(tracker.onPlanCompiled(GRAPH_ID, 2L));
        assertTrue(tracker.onPlanActivated(GRAPH_ID, 2L));
        assertTrue(tracker.isExecutionReady());

        // Subsequent candidate fails compilation: previous active revision remains active.
        assertTrue(tracker.onGraphApplied(NS_PROD, GRAPH_ID, 3L));
        assertTrue(tracker.onCompilationFailed(GRAPH_ID, 3L, "cycle at node n-2"));
        GraphActivationStatus afterCandidateFailure = tracker.currentStatus();
        assertEquals(GraphSyncStage.FAILED, afterCandidateFailure.getStage());
        assertEquals(2L, afterCandidateFailure.getActiveRevision());
        assertEquals(3L, afterCandidateFailure.getCandidateRevision());
        assertEquals("cycle at node n-2", afterCandidateFailure.getFailureReason());
        assertTrue(afterCandidateFailure.isExecutionReady());
    }

    @Test
    public void emptySnapshotDeleteAndNamespaceReplacementFailClosedInGraphMode() {
        GraphExecutionReadinessTracker tracker = new GraphExecutionReadinessTracker(
                GraphActivationStatus.ExecutorMode.GRAPH, NS_PROD, GRAPH_ID);
        tracker.markTransportSyncCompleted(true);
        activate(tracker, NS_PROD, GRAPH_ID, 2L);
        assertTrue(tracker.isExecutionReady());

        // Empty snapshot for another namespace does not disturb NS_PROD.
        tracker.onAuthoritativeEmptySnapshot(NS_STAGING);
        assertTrue(tracker.isExecutionReady());

        // Authoritative empty snapshot for bound namespace clears active plan.
        tracker.onAuthoritativeEmptySnapshot(NS_PROD);
        assertFalse(tracker.isExecutionReady());
        assertNull(tracker.currentStatus().getActiveGraphId());
        assertEquals(GraphSyncStage.UNINITIALIZED, tracker.currentStatus().getStage());

        // Re-activate then delete graph explicitly.
        activate(tracker, NS_PROD, GRAPH_ID, 3L);
        assertTrue(tracker.isExecutionReady());
        tracker.onGraphDeleted(NS_PROD, GRAPH_ID);
        assertFalse(tracker.isExecutionReady());
        assertEquals(GraphActivationStatus.NO_REVISION, tracker.currentStatus().getActiveRevision());

        // Re-activate then replace namespace: old namespace graph is dropped.
        activate(tracker, NS_PROD, GRAPH_ID, 4L);
        assertTrue(tracker.isExecutionReady());
        tracker.onNamespaceReplaced(NS_STAGING);
        assertFalse(tracker.isExecutionReady());
        assertEquals(NS_STAGING, tracker.currentStatus().getNamespaceId());
        assertFalse(tracker.onGraphApplied(NS_PROD, GRAPH_ID, 5L));
        activate(tracker, NS_STAGING, GRAPH_ID, 1L);
        assertTrue(tracker.isExecutionReady());
    }

    @Test
    public void legacyReadinessIsUnblockedByUnusedInvalidOrEmptyGraphCandidates() {
        GraphExecutionReadinessTracker tracker = new GraphExecutionReadinessTracker(
                GraphActivationStatus.ExecutorMode.LEGACY, NS_PROD, null);

        assertFalse(tracker.isExecutionReady(), "LEGACY still waits for transport sync completion");
        assertTrue(tracker.onGraphApplied(NS_PROD, GRAPH_ID, 1L));
        assertTrue(tracker.onCompilationFailed(GRAPH_ID, 1L, "invalid graph candidate"));

        // Simulating HTTP long-polling initial fetch completing without any WebSocket latch.
        tracker.markTransportSyncCompleted(true);
        assertTrue(tracker.isExecutionReady(), "LEGACY must not be blocked by unused invalid graph candidate");
        assertFalse(tracker.currentStatus().isGraphPlanActive());

        tracker.onAuthoritativeEmptySnapshot(NS_PROD);
        assertTrue(tracker.isExecutionReady());
    }

    private void activate(final GraphExecutionReadinessTracker tracker,
                          final String namespaceId, final String graphId, final long revision) {
        assertTrue(tracker.onGraphApplied(namespaceId, graphId, revision));
        assertTrue(tracker.onPluginsReady(graphId, revision));
        assertTrue(tracker.onPlanCompiled(graphId, revision));
        assertTrue(tracker.onPlanActivated(graphId, revision));
    }
}

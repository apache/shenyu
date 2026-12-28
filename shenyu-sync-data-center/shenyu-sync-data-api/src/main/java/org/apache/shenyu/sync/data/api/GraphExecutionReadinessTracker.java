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

import java.util.Objects;

/**
 * Transport-agnostic tracker separating configuration sync completion from per-instance graph
 * execution readiness.
 *
 * <p>Both WebSocket (connection-local {@code InitialSyncState}) and HTTP long-polling transports
 * report sync completion through {@link #markTransportSyncCompleted(boolean)} without treating
 * transport receipt or initial sync completion as graph activation acknowledgment.</p>
 */
public final class GraphExecutionReadinessTracker {

    private final GraphActivationStatus.ExecutorMode executorMode;

    private final String requiredGraphId;

    private String namespaceId;

    private boolean transportSyncCompleted;

    private GraphSyncStage stage = GraphSyncStage.UNINITIALIZED;

    private String activeGraphId;

    private long activeRevision = GraphActivationStatus.NO_REVISION;

    private String candidateGraphId;

    private long candidateRevision = GraphActivationStatus.NO_REVISION;

    private String failureReason;

    /**
     * Create a readiness tracker for one gateway instance.
     *
     * @param executorMode    configured executor mode ({@code LEGACY} or {@code GRAPH})
     * @param namespaceId     bound namespace identifier
     * @param requiredGraphId bound graph identifier required in {@code GRAPH} mode, or {@code null}
     */
    public GraphExecutionReadinessTracker(final GraphActivationStatus.ExecutorMode executorMode,
                                          final String namespaceId,
                                          final String requiredGraphId) {
        this.executorMode = Objects.requireNonNull(executorMode, "executorMode must not be null");
        this.namespaceId = Objects.requireNonNull(namespaceId, "namespaceId must not be null");
        this.requiredGraphId = requiredGraphId;
    }

    /**
     * Record whether transport-level initial configuration sync completed.
     *
     * <p>In {@code GRAPH} mode, completing transport sync alone never marks execution ready until
     * a compiled plan is activated.</p>
     *
     * @param completed whether initial sync finished
     */
    public synchronized void markTransportSyncCompleted(final boolean completed) {
        this.transportSyncCompleted = completed;
    }

    /**
     * Record receipt of a candidate graph payload from a sync transport.
     *
     * @param targetNamespace payload namespace id
     * @param graphId         graph identifier
     * @param revision        monotonic revision number
     * @return true when accepted as the latest candidate; false when ignored as foreign or stale
     */
    public synchronized boolean onGraphReceived(final String targetNamespace, final String graphId, final long revision) {
        if (!acceptsCandidate(targetNamespace, graphId, revision)) {
            return false;
        }
        this.candidateGraphId = graphId;
        this.candidateRevision = revision;
        this.stage = GraphSyncStage.RECEIVED;
        return true;
    }

    /**
     * Record that a candidate graph payload has been applied to local gateway state.
     *
     * @param targetNamespace payload namespace id
     * @param graphId         graph identifier
     * @param revision        monotonic revision number
     * @return true when applied; false when ignored as foreign or stale
     */
    public synchronized boolean onGraphApplied(final String targetNamespace, final String graphId, final long revision) {
        if (!acceptsCandidate(targetNamespace, graphId, revision)) {
            return false;
        }
        this.candidateGraphId = graphId;
        this.candidateRevision = revision;
        this.stage = GraphSyncStage.APPLIED;
        return true;
    }

    /**
     * Record that all required plugin dependencies for the applied candidate are installed and enabled.
     *
     * @param graphId  candidate graph identifier
     * @param revision candidate revision number
     * @return true when the candidate matched and transitioned to {@link GraphSyncStage#PLUGIN_READY}
     */
    public synchronized boolean onPluginsReady(final String graphId, final long revision) {
        if (!matchesCurrentCandidate(graphId, revision)) {
            return false;
        }
        this.stage = GraphSyncStage.PLUGIN_READY;
        return true;
    }

    /**
     * Record that the candidate graph validated and compiled into an immutable plan.
     *
     * @param graphId  candidate graph identifier
     * @param revision candidate revision number
     * @return true when the candidate matched and transitioned to {@link GraphSyncStage#COMPILED}
     */
    public synchronized boolean onPlanCompiled(final String graphId, final long revision) {
        if (!matchesCurrentCandidate(graphId, revision)) {
            return false;
        }
        this.stage = GraphSyncStage.COMPILED;
        return true;
    }

    /**
     * Atomically record plan activation on this gateway instance.
     *
     * @param graphId  activated graph identifier
     * @param revision activated revision number
     * @return true when activation matched the bound graph and current candidate revision
     */
    public synchronized boolean onPlanActivated(final String graphId, final long revision) {
        if (!matchesCurrentCandidate(graphId, revision)) {
            return false;
        }
        this.activeGraphId = graphId;
        this.activeRevision = revision;
        this.failureReason = null;
        this.stage = GraphSyncStage.ACTIVE;
        return true;
    }

    /**
     * Record a candidate validation or compilation failure without discarding a previously active
     * plan and without falling back to legacy execution.
     *
     * @param graphId  candidate graph identifier
     * @param revision candidate revision number
     * @param reason   concise failure description
     * @return true when the failure was recorded for the current candidate
     */
    public synchronized boolean onCompilationFailed(final String graphId, final long revision, final String reason) {
        if (!matchesCurrentCandidate(graphId, revision)) {
            return false;
        }
        this.failureReason = reason;
        this.stage = GraphSyncStage.FAILED;
        return true;
    }

    /**
     * Apply an authoritative empty graph snapshot for the given namespace.
     *
     * <p>Clears active and candidate graph state for the bound namespace. In {@code GRAPH} mode,
     * execution immediately becomes not ready with no implicit fallback to {@code LEGACY}.</p>
     *
     * @param targetNamespace namespace id of the empty snapshot
     */
    public synchronized void onAuthoritativeEmptySnapshot(final String targetNamespace) {
        if (!Objects.equals(this.namespaceId, targetNamespace)) {
            return;
        }
        clearGraphState();
    }

    /**
     * Apply a graph deletion event for the given namespace and graph identifier.
     *
     * @param targetNamespace namespace id
     * @param graphId         deleted graph id
     */
    public synchronized void onGraphDeleted(final String targetNamespace, final String graphId) {
        if (!Objects.equals(this.namespaceId, targetNamespace) || Objects.isNull(graphId)) {
            return;
        }
        boolean matchesActive = Objects.equals(this.activeGraphId, graphId);
        boolean matchesCandidate = Objects.equals(this.candidateGraphId, graphId);
        if (matchesActive) {
            this.activeGraphId = null;
            this.activeRevision = GraphActivationStatus.NO_REVISION;
        }
        if (matchesCandidate) {
            this.candidateGraphId = null;
            this.candidateRevision = GraphActivationStatus.NO_REVISION;
            this.failureReason = null;
        }
        if (matchesActive || matchesCandidate) {
            this.stage = Objects.nonNull(this.activeGraphId) ? GraphSyncStage.ACTIVE : GraphSyncStage.UNINITIALIZED;
        }
    }

    /**
     * Replace the bound namespace and reset graph activation state until the new namespace syncs.
     *
     * @param newNamespaceId replacement namespace identifier
     */
    public synchronized void onNamespaceReplaced(final String newNamespaceId) {
        this.namespaceId = Objects.requireNonNull(newNamespaceId, "newNamespaceId must not be null");
        clearGraphState();
    }

    /**
     * Capture an immutable snapshot of current sync and activation readiness.
     *
     * @return current activation status
     */
    public synchronized GraphActivationStatus currentStatus() {
        return GraphActivationStatus.builder()
                .executorMode(executorMode)
                .transportSyncCompleted(transportSyncCompleted)
                .stage(stage)
                .namespaceId(namespaceId)
                .activeGraphId(activeGraphId)
                .activeRevision(activeRevision)
                .candidateGraphId(candidateGraphId)
                .candidateRevision(candidateRevision)
                .failureReason(failureReason)
                .build();
    }

    /**
     * Whether this instance is ready to serve requests under its configured executor mode.
     *
     * @return true when execution is ready
     */
    public synchronized boolean isExecutionReady() {
        return currentStatus().isExecutionReady();
    }

    private boolean acceptsCandidate(final String targetNamespace, final String graphId, final long revision) {
        if (!Objects.equals(this.namespaceId, targetNamespace) || Objects.isNull(graphId) || revision < 0L) {
            return false;
        }
        if (Objects.nonNull(requiredGraphId) && !Objects.equals(requiredGraphId, graphId)) {
            return false;
        }
        if (Objects.equals(this.candidateGraphId, graphId) && revision < this.candidateRevision) {
            return false;
        }
        return !Objects.equals(this.activeGraphId, graphId) || revision >= this.activeRevision;
    }

    private boolean matchesCurrentCandidate(final String graphId, final long revision) {
        return Objects.equals(this.candidateGraphId, graphId) && this.candidateRevision == revision;
    }

    private void clearGraphState() {
        this.activeGraphId = null;
        this.activeRevision = GraphActivationStatus.NO_REVISION;
        this.candidateGraphId = null;
        this.candidateRevision = GraphActivationStatus.NO_REVISION;
        this.failureReason = null;
        this.stage = GraphSyncStage.UNINITIALIZED;
    }
}

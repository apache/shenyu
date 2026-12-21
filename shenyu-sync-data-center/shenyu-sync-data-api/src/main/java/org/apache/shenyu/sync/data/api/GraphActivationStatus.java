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
 * Immutable per-instance snapshot distinguishing transport sync completion from graph plan
 * activation readiness.
 */
public final class GraphActivationStatus {

    /**
     * Sentinel revision indicating no active or candidate graph revision is present.
     */
    public static final long NO_REVISION = -1L;

    private final ExecutorMode executorMode;

    private final boolean transportSyncCompleted;

    private final GraphSyncStage stage;

    private final String namespaceId;

    private final String activeGraphId;

    private final long activeRevision;

    private final String candidateGraphId;

    private final long candidateRevision;

    private final String failureReason;

    private GraphActivationStatus(final Builder builder) {
        this.executorMode = Objects.requireNonNull(builder.executorMode, "executorMode must not be null");
        this.transportSyncCompleted = builder.transportSyncCompleted;
        this.stage = Objects.requireNonNull(builder.stage, "stage must not be null");
        this.namespaceId = builder.namespaceId;
        this.activeGraphId = builder.activeGraphId;
        this.activeRevision = builder.activeRevision;
        this.candidateGraphId = builder.candidateGraphId;
        this.candidateRevision = builder.candidateRevision;
        this.failureReason = builder.failureReason;
    }

    /**
     * Create a builder for {@link GraphActivationStatus}.
     *
     * @return new builder
     */
    public static Builder builder() {
        return new Builder();
    }

    /**
     * Gets the configured executor mode for this instance.
     *
     * @return executor mode
     */
    public ExecutorMode getExecutorMode() {
        return executorMode;
    }

    /**
     * Whether transport-level initial configuration sync completed.
     *
     * @return true when transport sync completed
     */
    public boolean isTransportSyncCompleted() {
        return transportSyncCompleted;
    }

    /**
     * Gets the current per-instance graph lifecycle stage.
     *
     * @return graph sync stage
     */
    public GraphSyncStage getStage() {
        return stage;
    }

    /**
     * Gets the bound namespace identifier.
     *
     * @return namespace id
     */
    public String getNamespaceId() {
        return namespaceId;
    }

    /**
     * Gets the currently active graph identifier, or {@code null} when no plan is active.
     *
     * @return active graph id
     */
    public String getActiveGraphId() {
        return activeGraphId;
    }

    /**
     * Gets the currently active graph revision, or {@link #NO_REVISION} when inactive.
     *
     * @return active revision
     */
    public long getActiveRevision() {
        return activeRevision;
    }

    /**
     * Gets the latest observed candidate graph identifier, or {@code null}.
     *
     * @return candidate graph id
     */
    public String getCandidateGraphId() {
        return candidateGraphId;
    }

    /**
     * Gets the latest observed candidate revision, or {@link #NO_REVISION}.
     *
     * @return candidate revision
     */
    public long getCandidateRevision() {
        return candidateRevision;
    }

    /**
     * Gets the latest candidate failure reason, or {@code null}.
     *
     * @return failure reason
     */
    public String getFailureReason() {
        return failureReason;
    }

    /**
     * Whether an immutable compiled graph plan is currently active on this instance.
     *
     * @return true when a graph plan is active
     */
    public boolean isGraphPlanActive() {
        return Objects.nonNull(activeGraphId) && activeRevision >= 0L;
    }

    /**
     * Whether this instance is ready to serve requests under its configured executor mode.
     *
     * <p>In {@link ExecutorMode#LEGACY}, unused or invalid graph candidates never block readiness.
     * In {@link ExecutorMode#GRAPH}, transport sync completion alone is insufficient: an active
     * compiled plan is mandatory, with no implicit fallback to legacy execution.</p>
     *
     * @return true when ready to serve requests
     */
    public boolean isExecutionReady() {
        if (executorMode == ExecutorMode.LEGACY) {
            return transportSyncCompleted;
        }
        return transportSyncCompleted && isGraphPlanActive();
    }

    /**
     * Configured gateway executor mode.
     */
    public enum ExecutorMode {

        /**
         * Sorted legacy plugin chain execution.
         */
        LEGACY,

        /**
         * Compiled plugin graph execution.
         */
        GRAPH
    }

    /**
     * Builder for {@link GraphActivationStatus}.
     */
    public static final class Builder {

        private ExecutorMode executorMode = ExecutorMode.LEGACY;

        private boolean transportSyncCompleted;

        private GraphSyncStage stage = GraphSyncStage.UNINITIALIZED;

        private String namespaceId;

        private String activeGraphId;

        private long activeRevision = NO_REVISION;

        private String candidateGraphId;

        private long candidateRevision = NO_REVISION;

        private String failureReason;

        /**
         * Sets executor mode.
         *
         * @param executorMode mode
         * @return this builder
         */
        public Builder executorMode(final ExecutorMode executorMode) {
            this.executorMode = executorMode;
            return this;
        }

        /**
         * Sets transport sync completion state.
         *
         * @param transportSyncCompleted completion flag
         * @return this builder
         */
        public Builder transportSyncCompleted(final boolean transportSyncCompleted) {
            this.transportSyncCompleted = transportSyncCompleted;
            return this;
        }

        /**
         * Sets graph lifecycle stage.
         *
         * @param stage lifecycle stage
         * @return this builder
         */
        public Builder stage(final GraphSyncStage stage) {
            this.stage = stage;
            return this;
        }

        /**
         * Sets bound namespace id.
         *
         * @param namespaceId namespace id
         * @return this builder
         */
        public Builder namespaceId(final String namespaceId) {
            this.namespaceId = namespaceId;
            return this;
        }

        /**
         * Sets active graph id.
         *
         * @param activeGraphId active graph id
         * @return this builder
         */
        public Builder activeGraphId(final String activeGraphId) {
            this.activeGraphId = activeGraphId;
            return this;
        }

        /**
         * Sets active graph revision.
         *
         * @param activeRevision active revision
         * @return this builder
         */
        public Builder activeRevision(final long activeRevision) {
            this.activeRevision = activeRevision;
            return this;
        }

        /**
         * Sets candidate graph id.
         *
         * @param candidateGraphId candidate graph id
         * @return this builder
         */
        public Builder candidateGraphId(final String candidateGraphId) {
            this.candidateGraphId = candidateGraphId;
            return this;
        }

        /**
         * Sets candidate graph revision.
         *
         * @param candidateRevision candidate revision
         * @return this builder
         */
        public Builder candidateRevision(final long candidateRevision) {
            this.candidateRevision = candidateRevision;
            return this;
        }

        /**
         * Sets candidate failure reason.
         *
         * @param failureReason failure reason
         * @return this builder
         */
        public Builder failureReason(final String failureReason) {
            this.failureReason = failureReason;
            return this;
        }

        /**
         * Build the immutable status snapshot.
         *
         * @return status snapshot
         */
        public GraphActivationStatus build() {
            return new GraphActivationStatus(this);
        }
    }
}

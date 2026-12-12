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

package org.apache.shenyu.web.diagnostics;

import java.util.Collections;
import java.util.List;
import java.util.Objects;

/**
 * Point-in-time diagnostic view of the gateway execution mode, active graph plan, and any
 * separately tracked rejected candidate.
 *
 * <p>Only bounded metadata (identifiers, revision numbers, content digests, plugin names, and
 * summarized rejection reasons) is modeled here so raw graph definitions, request conditions,
 * and plugin handles cannot enter diagnostic bundles.</p>
 */
public final class ExecutionPathSnapshot {

    private final Mode configuredMode;

    private final Mode activeMode;

    private final Readiness readiness;

    private final GraphSummary activeGraph;

    private final RejectedCandidate rejectedCandidate;

    /**
     * Create an execution path diagnostic snapshot.
     *
     * @param configuredMode    configured deployment executor mode
     * @param activeMode        executor mode actually serving traffic
     * @param readiness         whether the configured execution path is ready to serve requests
     * @param activeGraph       summary of the active compiled graph plan, or {@code null}
     * @param rejectedCandidate summary of the latest rejected candidate plan, or {@code null}
     */
    public ExecutionPathSnapshot(final Mode configuredMode,
                                 final Mode activeMode,
                                 final Readiness readiness,
                                 final GraphSummary activeGraph,
                                 final RejectedCandidate rejectedCandidate) {
        this.configuredMode = Objects.requireNonNull(configuredMode, "configuredMode must not be null");
        this.activeMode = Objects.requireNonNull(activeMode, "activeMode must not be null");
        this.readiness = Objects.requireNonNull(readiness, "readiness must not be null");
        this.activeGraph = activeGraph;
        this.rejectedCandidate = rejectedCandidate;
    }

    /**
     * Create a snapshot for a legacy-only deployment with no graph runtime active.
     *
     * @return legacy-only execution path snapshot
     */
    public static ExecutionPathSnapshot legacyOnly() {
        return new ExecutionPathSnapshot(Mode.LEGACY, Mode.LEGACY, Readiness.READY, null, null);
    }

    /**
     * Create a snapshot for a ready graph deployment, optionally carrying a separately tracked
     * rejected candidate while an older plan remains active.
     *
     * @param activeGraph       active graph plan serving traffic
     * @param rejectedCandidate optional rejected candidate kept separate from the active plan
     * @return ready graph execution path snapshot
     */
    public static ExecutionPathSnapshot graphReady(final GraphSummary activeGraph,
                                                   final RejectedCandidate rejectedCandidate) {
        Objects.requireNonNull(activeGraph, "activeGraph must not be null when GRAPH is ready");
        return new ExecutionPathSnapshot(Mode.GRAPH, Mode.GRAPH, Readiness.READY, activeGraph, rejectedCandidate);
    }

    /**
     * Create a snapshot for a graph deployment that is not ready to serve traffic.
     *
     * <p>Active mode is {@link Mode#NONE} because graph deployments never silently fall back
     * to {@link Mode#LEGACY}.</p>
     *
     * @param rejectedCandidate optional candidate rejection explaining why graph mode is not ready
     * @return graph-not-ready execution path snapshot
     */
    public static ExecutionPathSnapshot graphNotReady(final RejectedCandidate rejectedCandidate) {
        return new ExecutionPathSnapshot(Mode.GRAPH, Mode.NONE, Readiness.NOT_READY, null, rejectedCandidate);
    }

    /**
     * Gets configured deployment mode.
     *
     * @return configured mode
     */
    public Mode getConfiguredMode() {
        return configuredMode;
    }

    /**
     * Gets active mode serving traffic.
     *
     * @return active mode
     */
    public Mode getActiveMode() {
        return activeMode;
    }

    /**
     * Gets execution path readiness.
     *
     * @return readiness
     */
    public Readiness getReadiness() {
        return readiness;
    }

    /**
     * Gets active graph plan summary, if any.
     *
     * @return active graph summary or {@code null}
     */
    public GraphSummary getActiveGraph() {
        return activeGraph;
    }

    /**
     * Gets rejected candidate summary, kept separate from {@link #getActiveGraph()}.
     *
     * @return rejected candidate or {@code null}
     */
    public RejectedCandidate getRejectedCandidate() {
        return rejectedCandidate;
    }

    /**
     * Gateway executor mode.
     */
    public enum Mode {

        /**
         * Sorted legacy plugin chain execution.
         */
        LEGACY,

        /**
         * Compiled plugin graph execution.
         */
        GRAPH,

        /**
         * No executor is currently admitting traffic (for example, GRAPH not ready).
         */
        NONE
    }

    /**
     * Readiness of the configured execution path.
     */
    public enum Readiness {

        /**
         * Ready to accept traffic under the configured mode.
         */
        READY,

        /**
         * Configured path is not ready and rejects new requests.
         */
        NOT_READY
    }

    /**
     * Summary of the active graph plan serving requests.
     */
    public static final class GraphSummary {

        private final String graphId;

        private final long revision;

        private final String contentHash;

        private final List<String> activePlugins;

        /**
         * Create an active graph summary.
         *
         * @param graphId       graph identifier
         * @param revision      active revision number
         * @param contentHash   normalized content digest
         * @param activePlugins plugin names referenced by the active compiled plan
         */
        public GraphSummary(final String graphId,
                            final long revision,
                            final String contentHash,
                            final List<String> activePlugins) {
            this.graphId = graphId;
            this.revision = revision;
            this.contentHash = contentHash;
            this.activePlugins = Objects.isNull(activePlugins)
                    ? Collections.emptyList()
                    : List.copyOf(activePlugins);
        }

        /**
         * Gets graph id.
         *
         * @return graph id
         */
        public String getGraphId() {
            return graphId;
        }

        /**
         * Gets active revision number.
         *
         * @return revision
         */
        public long getRevision() {
            return revision;
        }

        /**
         * Gets normalized content hash.
         *
         * @return content hash
         */
        public String getContentHash() {
            return contentHash;
        }

        /**
         * Gets plugin names active in the compiled plan.
         *
         * @return unmodifiable list of plugin names
         */
        public List<String> getActivePlugins() {
            return activePlugins;
        }
    }

    /**
     * Summary of an inactive candidate revision rejected during validation or compilation.
     */
    public static final class RejectedCandidate {

        private final String graphId;

        private final long revision;

        private final String reason;

        /**
         * Create a rejected candidate summary.
         *
         * @param graphId  candidate graph identifier
         * @param revision candidate revision number
         * @param reason   concise validation/compilation failure reason
         */
        public RejectedCandidate(final String graphId, final long revision, final String reason) {
            this.graphId = graphId;
            this.revision = revision;
            this.reason = reason;
        }

        /**
         * Gets candidate graph id.
         *
         * @return graph id
         */
        public String getGraphId() {
            return graphId;
        }

        /**
         * Gets candidate revision number.
         *
         * @return revision
         */
        public long getRevision() {
            return revision;
        }

        /**
         * Gets concise rejection reason.
         *
         * @return rejection reason
         */
        public String getReason() {
            return reason;
        }
    }
}

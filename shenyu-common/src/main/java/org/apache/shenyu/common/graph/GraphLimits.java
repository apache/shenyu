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

package org.apache.shenyu.common.graph;

/**
 * The resource limits applied when validating and compiling a plugin orchestration graph.
 *
 * <p>Each instance is an immutable snapshot of the limits for one validation. The constants
 * supply fallback values for deployments without overrides. These limits bound compile cost, plan memory,
 * retained-revision memory and internal-dispatch recursion. The values mirror the limit table in
 * {@code docs/plugin-graph-orchestration.md} (issue #7994) section 8.</p>
 *
 * @since 2.7.3
 */
public final class GraphLimits {

    /**
     * default maximum number of nodes per graph.
     */
    public static final int DEFAULT_MAX_NODES = 128;

    /** Default maximum number of declared edges per graph. */
    public static final int DEFAULT_MAX_EDGES = 512;

    /** Default maximum number of conditions across all branches. */
    public static final int DEFAULT_MAX_CONDITIONS_PER_GRAPH = 1024;

    /**
     * default maximum CHOICE out-degree, including the default target.
     */
    public static final int DEFAULT_MAX_OUT_DEGREE = 16;

    /**
     * default maximum conditions per branch.
     */
    public static final int DEFAULT_MAX_CONDITIONS_PER_BRANCH = 32;

    /**
     * default maximum path length (prefix + branch + suffix).
     */
    public static final int DEFAULT_MAX_PATH_LENGTH = 64;

    /**
     * default maximum fork / internal-dispatch recursion depth.
     */
    public static final int DEFAULT_MAX_FORK_RECURSION_DEPTH = 8;

    /**
     * default maximum retained revisions per graph.
     */
    public static final int DEFAULT_MAX_RETAINED_REVISIONS = 8;

    /**
     * default maximum graphs per namespace.
     */
    public static final int DEFAULT_MAX_GRAPHS_PER_NAMESPACE = 32;

    private static final GraphLimits DEFAULT = builder().build();

    private final int maxNodes;

    private final int maxEdges;

    private final int maxConditionsPerGraph;

    private final int maxOutDegree;

    private final int maxConditionsPerBranch;

    private final int maxPathLength;

    private final int maxForkRecursionDepth;

    private final int maxRetainedRevisions;

    private final int maxGraphsPerNamespace;

    private GraphLimits(final Builder builder) {
        this.maxNodes = builder.maxNodes;
        this.maxEdges = builder.maxEdges;
        this.maxConditionsPerGraph = builder.maxConditionsPerGraph;
        this.maxOutDegree = builder.maxOutDegree;
        this.maxConditionsPerBranch = builder.maxConditionsPerBranch;
        this.maxPathLength = builder.maxPathLength;
        this.maxForkRecursionDepth = builder.maxForkRecursionDepth;
        this.maxRetainedRevisions = builder.maxRetainedRevisions;
        this.maxGraphsPerNamespace = builder.maxGraphsPerNamespace;
    }

    /**
     * Start with the default limits and override individual budgets by name.
     *
     * @return a new builder
     */
    public static Builder builder() {
        return new Builder();
    }

    /**
     * The shared default limits.
     *
     * @return the default {@link GraphLimits}
     */
    public static GraphLimits defaults() {
        return DEFAULT;
    }

    /**
     * Get the maximum declared edges per graph.
     *
     * @return maximum edges
     */
    public int getMaxEdges() {
        return maxEdges;
    }

    /**
     * Get the maximum conditions across all branches.
     *
     * @return maximum conditions per graph
     */
    public int getMaxConditionsPerGraph() {
        return maxConditionsPerGraph;
    }

    /**
     * get maxNodes.
     *
     * @return maxNodes
     */
    public int getMaxNodes() {
        return maxNodes;
    }

    /**
     * get maxOutDegree.
     *
     * @return maxOutDegree
     */
    public int getMaxOutDegree() {
        return maxOutDegree;
    }

    /**
     * get maxConditionsPerBranch.
     *
     * @return maxConditionsPerBranch
     */
    public int getMaxConditionsPerBranch() {
        return maxConditionsPerBranch;
    }

    /**
     * get maxPathLength.
     *
     * @return maxPathLength
     */
    public int getMaxPathLength() {
        return maxPathLength;
    }

    /**
     * get maxForkRecursionDepth.
     *
     * @return maxForkRecursionDepth
     */
    public int getMaxForkRecursionDepth() {
        return maxForkRecursionDepth;
    }

    /**
     * get maxRetainedRevisions.
     *
     * @return maxRetainedRevisions
     */
    public int getMaxRetainedRevisions() {
        return maxRetainedRevisions;
    }

    /**
     * get maxGraphsPerNamespace.
     *
     * @return maxGraphsPerNamespace
     */
    public int getMaxGraphsPerNamespace() {
        return maxGraphsPerNamespace;
    }

    /**
     * Per-deployment limits. Each build captures an independent immutable snapshot.
     */
    public static final class Builder {

        private int maxNodes = DEFAULT_MAX_NODES;

        private int maxEdges = DEFAULT_MAX_EDGES;

        private int maxConditionsPerGraph = DEFAULT_MAX_CONDITIONS_PER_GRAPH;

        private int maxOutDegree = DEFAULT_MAX_OUT_DEGREE;

        private int maxConditionsPerBranch = DEFAULT_MAX_CONDITIONS_PER_BRANCH;

        private int maxPathLength = DEFAULT_MAX_PATH_LENGTH;

        private int maxForkRecursionDepth = DEFAULT_MAX_FORK_RECURSION_DEPTH;

        private int maxRetainedRevisions = DEFAULT_MAX_RETAINED_REVISIONS;

        private int maxGraphsPerNamespace = DEFAULT_MAX_GRAPHS_PER_NAMESPACE;

        private Builder() {
        }

        /**
         * Limit the number of nodes per graph.
         *
         * @param value maximum nodes per graph
         * @return this builder
         */
        public Builder maxNodes(final int value) {
            this.maxNodes = value;
            return this;
        }

        /**
         * Limit the number of declared edges per graph.
         *
         * @param value maximum declared edges per graph
         * @return this builder
         */
        public Builder maxEdges(final int value) {
            this.maxEdges = value;
            return this;
        }

        /**
         * Limit the number of conditions per graph.
         *
         * @param value maximum conditions per graph
         * @return this builder
         */
        public Builder maxConditionsPerGraph(final int value) {
            this.maxConditionsPerGraph = value;
            return this;
        }

        /**
         * Limit the number of outgoing edges per CHOICE.
         *
         * @param value maximum outgoing edges per CHOICE
         * @return this builder
         */
        public Builder maxOutDegree(final int value) {
            this.maxOutDegree = value;
            return this;
        }

        /**
         * Limit the number of conditions per branch.
         *
         * @param value maximum conditions per branch
         * @return this builder
         */
        public Builder maxConditionsPerBranch(final int value) {
            this.maxConditionsPerBranch = value;
            return this;
        }

        /**
         * Limit the number of nodes on a path.
         *
         * @param value maximum nodes on a path
         * @return this builder
         */
        public Builder maxPathLength(final int value) {
            this.maxPathLength = value;
            return this;
        }

        /**
         * Limit the number of levels of fork recursion.
         *
         * @param value maximum levels of fork recursion
         * @return this builder
         */
        public Builder maxForkRecursionDepth(final int value) {
            this.maxForkRecursionDepth = value;
            return this;
        }

        /**
         * Limit the number of retained revisions per graph.
         *
         * @param value maximum retained revisions per graph
         * @return this builder
         */
        public Builder maxRetainedRevisions(final int value) {
            this.maxRetainedRevisions = value;
            return this;
        }

        /**
         * Limit the number of graphs per namespace.
         *
         * @param value maximum graphs per namespace
         * @return this builder
         */
        public Builder maxGraphsPerNamespace(final int value) {
            this.maxGraphsPerNamespace = value;
            return this;
        }

        /**
         * Build the limits for a validation.
         *
         * @return immutable limits
         */
        public GraphLimits build() {
            return new GraphLimits(this);
        }
    }
}

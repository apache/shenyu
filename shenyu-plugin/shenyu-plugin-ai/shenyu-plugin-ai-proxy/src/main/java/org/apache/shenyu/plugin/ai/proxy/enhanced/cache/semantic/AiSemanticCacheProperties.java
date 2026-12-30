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

package org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic;

import java.util.Objects;

/**
 * Startup-only limits for the opt-in, local semantic response index.
 */
public final class AiSemanticCacheProperties {

    private static final long MAX_TTL_SECONDS = 86_400L;

    private static final int MAX_ENTRIES_PER_SCOPE = 100_000;

    private static final int MAX_SCOPES = 10_000;

    private static final int MAX_DIMENSIONS = 16_384;

    private static final long MAX_WEIGHT_BYTES = 1024L * 1024 * 1024;

    private static final long MAX_LOOKUP_TIMEOUT_MILLIS = 10_000L;

    private boolean enabled;

    private double similarityThreshold = 0.95D;

    private long ttlSeconds = 300L;

    private int maxEntriesPerScope = 1_024;

    private int maxScopes = 1_024;

    private int maxVectorDimensions = 3_072;

    private long maxWeightBytes = 64L * 1024 * 1024;

    private long lookupTimeoutMillis = 500L;

    private AiSemanticFailureMode failureMode = AiSemanticFailureMode.BYPASS;

    private String knowledgeRevision = "";

    /**
     * Whether semantic matching is enabled.
     *
     * @return enabled, false by default
     */
    public boolean isEnabled() {
        return enabled;
    }

    /**
     * Enable semantic matching only with an explicitly configured embedding provider.
     *
     * @param enabled whether semantic matching is enabled
     */
    public void setEnabled(final boolean enabled) {
        this.enabled = enabled;
    }

    /**
     * Get the minimum cosine similarity for a semantic hit.
     *
     * @return threshold in the range (0, 1]
     */
    public double getSimilarityThreshold() {
        return similarityThreshold;
    }

    /**
     * Set the minimum cosine similarity for a semantic hit.
     *
     * @param similarityThreshold threshold greater than zero and at most one
     */
    public void setSimilarityThreshold(final double similarityThreshold) {
        if (!(similarityThreshold > 0D && similarityThreshold <= 1D)) {
            throw new IllegalArgumentException("Semantic similarity threshold must be within (0, 1]");
        }
        this.similarityThreshold = similarityThreshold;
    }

    /**
     * Get the time to live for one indexed vector.
     *
     * @return seconds
     */
    public long getTtlSeconds() {
        return ttlSeconds;
    }

    /**
     * Set the time to live for one indexed vector.
     *
     * @param ttlSeconds positive seconds, at most one day
     */
    public void setTtlSeconds(final long ttlSeconds) {
        if (ttlSeconds <= 0 || ttlSeconds > MAX_TTL_SECONDS) {
            throw new IllegalArgumentException("Semantic cache TTL must be between 1 and 86400 seconds");
        }
        this.ttlSeconds = ttlSeconds;
    }

    /**
     * Get the maximum indexed vectors per partition.
     *
     * @return entries per partition
     */
    public int getMaxEntriesPerScope() {
        return maxEntriesPerScope;
    }

    /**
     * Set the maximum indexed vectors per partition.
     *
     * @param maxEntriesPerScope positive entries, at most 100000
     */
    public void setMaxEntriesPerScope(final int maxEntriesPerScope) {
        if (maxEntriesPerScope <= 0 || maxEntriesPerScope > MAX_ENTRIES_PER_SCOPE) {
            throw new IllegalArgumentException("Semantic entries per partition must be between 1 and 100000");
        }
        this.maxEntriesPerScope = maxEntriesPerScope;
    }

    /**
     * Get the maximum number of live partitions.
     *
     * @return partition count
     */
    public int getMaxScopes() {
        return maxScopes;
    }

    /**
     * Set the maximum number of live partitions.
     *
     * @param maxScopes positive partitions, at most 10000
     */
    public void setMaxScopes(final int maxScopes) {
        if (maxScopes <= 0 || maxScopes > MAX_SCOPES) {
            throw new IllegalArgumentException("Semantic partitions must be between 1 and 10000");
        }
        this.maxScopes = maxScopes;
    }

    /**
     * Get the maximum accepted vector dimension.
     *
     * @return dimensions
     */
    public int getMaxVectorDimensions() {
        return maxVectorDimensions;
    }

    /**
     * Set the maximum accepted vector dimension.
     *
     * @param maxVectorDimensions positive dimensions, at most 16384
     */
    public void setMaxVectorDimensions(final int maxVectorDimensions) {
        if (maxVectorDimensions <= 0 || maxVectorDimensions > MAX_DIMENSIONS) {
            throw new IllegalArgumentException("Semantic vector dimensions must be between 1 and 16384");
        }
        this.maxVectorDimensions = maxVectorDimensions;
    }

    /**
     * Get the aggregate retention budget across all partitions.
     *
     * @return bytes
     */
    public long getMaxWeightBytes() {
        return maxWeightBytes;
    }

    /**
     * Set the aggregate retention budget across all partitions.
     *
     * @param maxWeightBytes positive bytes, at most 1 GiB
     */
    public void setMaxWeightBytes(final long maxWeightBytes) {
        if (maxWeightBytes <= 0 || maxWeightBytes > MAX_WEIGHT_BYTES) {
            throw new IllegalArgumentException("Semantic cache weight must be between 1 byte and 1 GiB");
        }
        this.maxWeightBytes = maxWeightBytes;
    }

    /**
     * Get the deadline for one embedding and index lookup.
     *
     * @return milliseconds
     */
    public long getLookupTimeoutMillis() {
        return lookupTimeoutMillis;
    }

    /**
     * Set the deadline for one embedding and index lookup.
     *
     * @param lookupTimeoutMillis positive milliseconds, at most ten seconds
     */
    public void setLookupTimeoutMillis(final long lookupTimeoutMillis) {
        if (lookupTimeoutMillis <= 0 || lookupTimeoutMillis > MAX_LOOKUP_TIMEOUT_MILLIS) {
            throw new IllegalArgumentException("Semantic lookup timeout must be between 1 and 10000 milliseconds");
        }
        this.lookupTimeoutMillis = lookupTimeoutMillis;
    }

    /**
     * Get the behavior when an embedding or index lookup fails.
     *
     * @return failure mode
     */
    public AiSemanticFailureMode getFailureMode() {
        return failureMode;
    }

    /**
     * Set the behavior when an embedding or index lookup fails.
     *
     * @param failureMode failure mode, never null
     */
    public void setFailureMode(final AiSemanticFailureMode failureMode) {
        this.failureMode = Objects.requireNonNull(failureMode, "failureMode must not be null");
    }

    /**
     * Get the deployed knowledge-base revision bound into every partition.
     *
     * @return knowledge revision, empty when not bound
     */
    public String getKnowledgeRevision() {
        return knowledgeRevision;
    }

    /**
     * Set the deployed knowledge-base revision bound into every partition.
     *
     * @param knowledgeRevision knowledge revision, null is treated as empty
     */
    public void setKnowledgeRevision(final String knowledgeRevision) {
        this.knowledgeRevision = Objects.isNull(knowledgeRevision) ? "" : knowledgeRevision;
    }
}

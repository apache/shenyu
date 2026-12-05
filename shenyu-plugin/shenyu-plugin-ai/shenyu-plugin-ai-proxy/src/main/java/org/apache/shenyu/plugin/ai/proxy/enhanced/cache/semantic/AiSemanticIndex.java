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

import com.github.benmanes.caffeine.cache.Cache;
import com.github.benmanes.caffeine.cache.Caffeine;

import java.nio.charset.StandardCharsets;
import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.util.ArrayDeque;
import java.util.HexFormat;
import java.util.Iterator;
import java.util.Objects;
import java.util.Optional;
import java.util.function.LongSupplier;

/**
 * Local, bounded semantic index of exact-response-cache keys.
 *
 * <p>Entries are partitioned by {@link AiSemanticScope} and never compared
 * across partitions. Only vectors, exact cache keys and insertion timestamps
 * are retained; prompts, responses and credentials are never stored here.</p>
 */
public final class AiSemanticIndex {

    private static final String HASH_ALGORITHM = "SHA-256";

    private static final long NANOS_PER_SECOND = 1_000_000_000L;

    private final AiSemanticCacheProperties properties;

    private final LongSupplier nanoClock;

    private final Cache<String, ScopeBucket> partitions;

    /**
     * Create an index using the system monotonic clock.
     *
     * @param properties bounded index configuration
     */
    public AiSemanticIndex(final AiSemanticCacheProperties properties) {
        this(properties, System::nanoTime);
    }

    AiSemanticIndex(final AiSemanticCacheProperties properties, final LongSupplier nanoClock) {
        this.properties = Objects.requireNonNull(properties, "properties must not be null");
        this.nanoClock = Objects.requireNonNull(nanoClock, "nanoClock must not be null");
        this.partitions = Caffeine.newBuilder()
                .maximumSize(properties.getMaxScopes())
                .build();
    }

    /**
     * Find the exact cache key of the most similar vector in the same partition.
     *
     * @param scope complete partition identity
     * @param query query vector
     * @return exact cache key at or above the configured threshold, or empty
     */
    public Optional<String> lookup(final AiSemanticScope scope, final float[] query) {
        if (!properties.isEnabled() || Objects.isNull(scope) || !validVector(query)) {
            return Optional.empty();
        }
        ScopeBucket bucket = partitions.getIfPresent(partitionKey(scope));
        return Objects.isNull(bucket) ? Optional.empty() : bucket.best(query, nanoClock.getAsLong());
    }

    /**
     * Index one vector for a published exact cache entry.
     *
     * @param scope complete partition identity
     * @param vector embedded question
     * @param exactKey digest key of the published exact entry
     * @return whether the vector was accepted
     */
    public boolean record(final AiSemanticScope scope, final float[] vector, final String exactKey) {
        if (!properties.isEnabled() || Objects.isNull(scope) || !validVector(vector)
                || Objects.isNull(exactKey) || exactKey.isBlank()) {
            return false;
        }
        ScopeBucket bucket = partitions.get(partitionKey(scope), key -> new ScopeBucket());
        bucket.add(vector, exactKey, nanoClock.getAsLong());
        return true;
    }

    /**
     * Drop every partition and indexed vector.
     */
    public void invalidateAll() {
        partitions.invalidateAll();
    }

    int partitionCount() {
        return (int) partitions.estimatedSize();
    }

    private boolean validVector(final float[] vector) {
        if (Objects.isNull(vector) || vector.length == 0 || vector.length > properties.getMaxVectorDimensions()) {
            return false;
        }
        for (float value : vector) {
            if (!Float.isFinite(value)) {
                return false;
            }
        }
        return true;
    }

    private String partitionKey(final AiSemanticScope scope) {
        StringBuilder canonical = new StringBuilder();
        append(canonical, scope.isolation().tenant());
        append(canonical, scope.isolation().subject());
        append(canonical, scope.isolation().accessScope());
        append(canonical, scope.isolation().policyRevision());
        append(canonical, scope.isolation().promptVersion());
        append(canonical, scope.route().selectorId());
        append(canonical, scope.route().ruleId());
        append(canonical, scope.route().provider());
        append(canonical, scope.route().model());
        append(canonical, scope.vectorSpace().embeddingModel());
        append(canonical, scope.vectorSpace().embeddingVersion());
        append(canonical, scope.vectorSpace().knowledgeRevision());
        try {
            byte[] digest = MessageDigest.getInstance(HASH_ALGORITHM)
                    .digest(canonical.toString().getBytes(StandardCharsets.UTF_8));
            return HexFormat.of().formatHex(digest);
        } catch (NoSuchAlgorithmException error) {
            throw new IllegalStateException("SHA-256 is not available", error);
        }
    }

    private static void append(final StringBuilder canonical, final String value) {
        canonical.append(value.length()).append(':').append(value).append('|');
    }

    private static double cosine(final float[] left, final float[] right) {
        double dot = 0D;
        double leftNorm = 0D;
        double rightNorm = 0D;
        for (int index = 0; index < left.length; index++) {
            dot += left[index] * right[index];
            leftNorm += left[index] * left[index];
            rightNorm += right[index] * right[index];
        }
        if (leftNorm == 0D || rightNorm == 0D) {
            return 0D;
        }
        return dot / (Math.sqrt(leftNorm) * Math.sqrt(rightNorm));
    }

    /**
     * Indexed vectors for one partition.
     */
    private final class ScopeBucket {

        private final ArrayDeque<Entry> entries = new ArrayDeque<>();

        synchronized Optional<String> best(final float[] query, final long now) {
            long ttlNanos = properties.getTtlSeconds() * NANOS_PER_SECOND;
            String bestKey = null;
            double bestSimilarity = -1D;
            Iterator<Entry> iterator = entries.iterator();
            while (iterator.hasNext()) {
                Entry entry = iterator.next();
                if (now - entry.createdAtNanos() > ttlNanos) {
                    iterator.remove();
                    continue;
                }
                if (entry.vector().length != query.length) {
                    continue;
                }
                double similarity = cosine(query, entry.vector());
                if (similarity >= properties.getSimilarityThreshold() && similarity > bestSimilarity) {
                    bestSimilarity = similarity;
                    bestKey = entry.exactKey();
                }
            }
            return Optional.ofNullable(bestKey);
        }

        synchronized void add(final float[] vector, final String exactKey, final long now) {
            while (entries.size() >= properties.getMaxEntriesPerScope()) {
                entries.removeFirst();
            }
            entries.addLast(new Entry(vector.clone(), exactKey, now));
        }
    }

    /**
     * One indexed vector and its published exact cache key.
     */
    private record Entry(float[] vector, String exactKey, long createdAtNanos) {
    }
}

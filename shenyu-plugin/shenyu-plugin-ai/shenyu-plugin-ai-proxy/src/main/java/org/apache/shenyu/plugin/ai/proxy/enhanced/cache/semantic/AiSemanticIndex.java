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
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.Iterator;
import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.LongSupplier;

/**
 * Local, bounded semantic index of exact-response-cache keys.
 *
 * <p>Entries are partitioned by {@link AiSemanticScope} and never compared
 * across partitions. The partition map is bounded by count and by retained
 * bytes, each partition is bounded by entry count, and entries expire by TTL.
 * Only vectors, exact cache keys and insertion timestamps are retained;
 * prompts, responses and credentials are never stored here.</p>
 */
public final class AiSemanticIndex {

    private static final String HASH_ALGORITHM = "SHA-256";

    private static final long NANOS_PER_SECOND = 1_000_000_000L;

    private static final int ENTRY_OVERHEAD = 128;

    private final AiSemanticCacheProperties properties;

    private final LongSupplier nanoClock;

    private final Cache<String, ScopeBucket> partitions;

    private final long ttlNanos;

    private final double similarityThreshold;

    private final int maxVectorDimensions;

    private final int maxEntriesPerScope;

    private final long partitionShare;

    private final AtomicLong generation = new AtomicLong();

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
        this.ttlNanos = properties.getTtlSeconds() * NANOS_PER_SECOND;
        this.similarityThreshold = properties.getSimilarityThreshold();
        this.maxVectorDimensions = properties.getMaxVectorDimensions();
        this.maxEntriesPerScope = properties.getMaxEntriesPerScope();
        this.partitionShare = Math.max(1L, properties.getMaxWeightBytes() / properties.getMaxScopes());
        this.partitions = Caffeine.newBuilder()
                .maximumWeight(properties.getMaxWeightBytes())
                .weigher((final String key, final ScopeBucket bucket) -> (int) Math.min(
                        bucket.weight() + partitionShare, Integer.MAX_VALUE))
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
     * @return whether the vector was accepted and remains in the index
     */
    public boolean record(final AiSemanticScope scope, final float[] vector, final String exactKey) {
        if (!properties.isEnabled() || Objects.isNull(scope) || !validVector(vector)
                || Objects.isNull(exactKey) || exactKey.isBlank()) {
            return false;
        }
        final long epoch = generation.get();
        final String key = partitionKey(scope);
        ScopeBucket bucket = partitions.get(key, ignored -> new ScopeBucket(epoch));
        if (bucket.generation != epoch) {
            return false;
        }
        bucket.add(vector, exactKey, nanoClock.getAsLong());
        partitions.put(key, bucket);
        if (generation.get() != epoch) {
            partitions.asMap().remove(key, bucket);
            return false;
        }
        return partitions.getIfPresent(key) == bucket;
    }

    /**
     * Drop every partition and indexed vector.
     */
    public void invalidateAll() {
        generation.incrementAndGet();
        partitions.invalidateAll();
    }

    int partitionCount() {
        return (int) partitions.estimatedSize();
    }

    void cleanUp() {
        partitions.cleanUp();
    }

    long retainedWeight() {
        return partitions.asMap().values().stream().mapToLong(ScopeBucket::weight).sum();
    }

    private boolean validVector(final float[] vector) {
        if (Objects.isNull(vector) || vector.length == 0 || vector.length > maxVectorDimensions) {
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
        append(canonical, scope.requestDigest());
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

        private final long generation;

        private final ArrayDeque<Entry> entries = new ArrayDeque<>();

        private ScopeBucket(final long generation) {
            this.generation = generation;
        }

        Optional<String> best(final float[] query, final long now) {
            List<Entry> candidates = snapshot(now);
            String bestKey = null;
            double bestSimilarity = -1D;
            for (Entry entry : candidates) {
                if (entry.vector().length != query.length) {
                    continue;
                }
                double similarity = cosine(query, entry.vector());
                if (similarity >= similarityThreshold && similarity > bestSimilarity) {
                    bestSimilarity = similarity;
                    bestKey = entry.exactKey();
                }
            }
            return Optional.ofNullable(bestKey);
        }

        synchronized void add(final float[] vector, final String exactKey, final long now) {
            while (entries.size() >= maxEntriesPerScope) {
                entries.removeFirst();
            }
            entries.addLast(new Entry(vector.clone(), exactKey, now));
        }

        synchronized long weight() {
            long weight = 0L;
            for (Entry entry : entries) {
                weight += entry.weight();
            }
            return weight;
        }

        private synchronized List<Entry> snapshot(final long now) {
            List<Entry> candidates = new ArrayList<>(entries.size());
            Iterator<Entry> iterator = entries.iterator();
            while (iterator.hasNext()) {
                Entry entry = iterator.next();
                if (now - entry.createdAtNanos() > ttlNanos) {
                    iterator.remove();
                } else {
                    candidates.add(entry);
                }
            }
            return candidates;
        }
    }

    /**
     * One indexed vector and its published exact cache key.
     */
    private record Entry(float[] vector, String exactKey, long createdAtNanos) {

        private long weight() {
            return (long) ENTRY_OVERHEAD + (long) Float.BYTES * vector.length + (long) Character.BYTES * exactKey.length();
        }
    }
}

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

import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiResponseCacheScope;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;
import java.util.Optional;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.LongSupplier;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test for {@link AiSemanticIndex}.
 */
class AiSemanticIndexTest {

    private static final long NANOS_PER_SECOND = 1_000_000_000L;

    @Test
    void shouldReturnMostSimilarEntryWithinPartition() {
        AiSemanticIndex index = index(new AiSemanticCacheProperties());
        AiSemanticScope scope = scope("tenant-a");
        index.record(scope, new float[]{1F, 0F}, "key-a");
        index.record(scope, new float[]{0.9F, 0.1F}, "key-b");

        assertEquals(Optional.of("key-b"), index.lookup(scope, new float[]{0.91F, 0.09F}));
    }

    @Test
    void shouldIgnoreEntriesBelowThreshold() {
        AiSemanticCacheProperties properties = new AiSemanticCacheProperties();
        properties.setSimilarityThreshold(0.99D);
        AiSemanticIndex index = index(properties);
        AiSemanticScope scope = scope("tenant-a");
        index.record(scope, new float[]{1F, 0F}, "key-a");

        assertTrue(index.lookup(scope, new float[]{0F, 1F}).isEmpty());
    }

    @Test
    void shouldNeverCompareAcrossPartitions() {
        AiSemanticIndex index = index(new AiSemanticCacheProperties());
        float[] vector = {1F, 0F};
        index.record(scope("tenant-a"), vector, "key-a");

        assertTrue(index.lookup(scope("tenant-b"), vector).isEmpty());
        assertTrue(index.lookup(scopeWithModel("tenant-a", "other-model"), vector).isEmpty());
        assertTrue(index.lookup(scopeWithKnowledgeRevision("tenant-a", "rev-2"), vector).isEmpty());
        assertTrue(index.lookup(scopeWithDigest("tenant-a", "digest-2"), vector).isEmpty());
        assertEquals(Optional.of("key-a"), index.lookup(scope("tenant-a"), vector));
    }

    @Test
    void shouldExpireEntriesAfterTtl() {
        AiSemanticCacheProperties properties = new AiSemanticCacheProperties();
        properties.setTtlSeconds(10L);
        properties.setEnabled(true);
        AtomicLong clock = new AtomicLong();
        AiSemanticIndex index = new AiSemanticIndex(properties, clock::get);
        AiSemanticScope scope = scope("tenant-a");
        float[] vector = {1F, 0F};
        index.record(scope, vector, "key-a");

        clock.set(10L * NANOS_PER_SECOND);
        assertEquals(Optional.of("key-a"), index.lookup(scope, vector));
        clock.addAndGet(1L);
        assertTrue(index.lookup(scope, vector).isEmpty());
    }

    @Test
    void shouldRetainEntriesExactlyAtTheLimit() {
        AiSemanticCacheProperties properties = new AiSemanticCacheProperties();
        properties.setMaxEntriesPerScope(2);
        AiSemanticIndex index = index(properties);
        AiSemanticScope scope = scope("tenant-a");

        index.record(scope, new float[]{1F, 0F}, "key-a");
        index.record(scope, new float[]{0.9F, 0.1F}, "key-b");

        assertEquals(Optional.of("key-a"), index.lookup(scope, new float[]{1F, 0F}));
        assertEquals(Optional.of("key-b"), index.lookup(scope, new float[]{0.9F, 0.1F}));
    }

    @Test
    void shouldEvictOldestEntryWhenPartitionIsFull() {
        AiSemanticCacheProperties properties = new AiSemanticCacheProperties();
        properties.setMaxEntriesPerScope(1);
        AiSemanticIndex index = index(properties);
        AiSemanticScope scope = scope("tenant-a");
        index.record(scope, new float[]{1F, 0F}, "key-a");
        index.record(scope, new float[]{0F, 1F}, "key-b");

        assertTrue(index.lookup(scope, new float[]{1F, 0F}).isEmpty());
        assertEquals(Optional.of("key-b"), index.lookup(scope, new float[]{0F, 1F}));
    }

    @Test
    void shouldBoundPartitionCount() {
        AiSemanticCacheProperties properties = new AiSemanticCacheProperties();
        properties.setMaxScopes(2);
        properties.setMaxWeightBytes(1_000L);
        AiSemanticIndex index = index(properties);

        index.record(scope("tenant-a"), new float[]{1F}, "key-a");
        index.record(scope("tenant-b"), new float[]{1F}, "key-b");
        index.record(scope("tenant-c"), new float[]{1F}, "key-c");
        index.cleanUp();

        assertTrue(index.partitionCount() <= 2);
        assertTrue(index.retainedWeight() <= 1_000L);
    }

    @Test
    void shouldBoundRetainedWeight() {
        AiSemanticCacheProperties properties = new AiSemanticCacheProperties();
        properties.setMaxWeightBytes(1_000L);
        AiSemanticIndex index = index(properties);
        AiSemanticScope scope = scope("tenant-a");

        for (int round = 0; round < 20; round++) {
            index.record(scope, new float[]{1F, (float) round}, "key-" + round);
        }
        index.cleanUp();

        assertTrue(index.retainedWeight() <= 1_000L);
    }

    @Test
    void shouldRejectInvalidVectorsAndKeys() {
        AiSemanticCacheProperties properties = new AiSemanticCacheProperties();
        properties.setMaxVectorDimensions(2);
        AiSemanticIndex index = index(properties);
        AiSemanticScope scope = scope("tenant-a");

        assertFalse(index.record(scope, new float[]{1F, 0F, 0F}, "key-a"));
        assertFalse(index.record(scope, new float[]{Float.NaN}, "key-a"));
        assertFalse(index.record(scope, new float[]{1F}, " "));
        assertTrue(index.lookup(scope, new float[]{Float.POSITIVE_INFINITY}).isEmpty());
    }

    @Test
    void shouldIgnoreEverythingWhenDisabled() {
        AiSemanticIndex index = new AiSemanticIndex(new AiSemanticCacheProperties());
        AiSemanticScope scope = scope("tenant-a");

        assertFalse(index.record(scope, new float[]{1F}, "key-a"));
        assertTrue(index.lookup(scope, new float[]{1F}).isEmpty());
        assertEquals(0, index.partitionCount());
    }

    @Test
    void shouldDropAllPartitions() {
        AiSemanticIndex index = index(new AiSemanticCacheProperties());
        AiSemanticScope scope = scope("tenant-a");
        index.record(scope, new float[]{1F}, "key-a");

        index.invalidateAll();

        assertTrue(index.lookup(scope, new float[]{1F}).isEmpty());
        assertEquals(0, index.partitionCount());
    }

    @Test
    void shouldRejectRecordRacingInvalidation() {
        AtomicReference<AiSemanticIndex> reference = new AtomicReference<>();
        LongSupplier invalidatingClock = new LongSupplier() {
            private boolean first = true;

            @Override
            public long getAsLong() {
                if (first) {
                    first = false;
                    reference.get().invalidateAll();
                }
                return 0L;
            }
        };
        AiSemanticCacheProperties properties = enabled(new AiSemanticCacheProperties());
        AiSemanticIndex index = new AiSemanticIndex(properties, invalidatingClock);
        reference.set(index);
        AiSemanticScope scope = scope("tenant-a");

        assertFalse(index.record(scope, new float[]{1F}, "key-a"));
        assertTrue(index.lookup(scope, new float[]{1F}).isEmpty());
    }

    @Test
    void shouldSupportConcurrentRecordAndLookup() throws Exception {
        AiSemanticIndex index = index(new AiSemanticCacheProperties());
        AiSemanticScope scope = scope("tenant-a");
        ExecutorService executor = Executors.newFixedThreadPool(4);
        CountDownLatch start = new CountDownLatch(1);
        List<Future<?>> futures = new ArrayList<>();
        try {
            for (int worker = 0; worker < 4; worker++) {
                final int offset = worker;
                futures.add(executor.submit(() -> {
                    start.await();
                    for (int round = 0; round < 100; round++) {
                        float[] vector = {1F, (float) ((offset + round) % 10)};
                        index.record(scope, vector, "key-" + offset + "-" + round);
                        index.lookup(scope, vector);
                    }
                    return null;
                }));
            }
            start.countDown();
            for (Future<?> future : futures) {
                future.get(10, TimeUnit.SECONDS);
            }
        } finally {
            executor.shutdownNow();
        }
        assertTrue(index.lookup(scope, new float[]{1F, 9F}).isPresent());
    }

    private static AiSemanticIndex index(final AiSemanticCacheProperties properties) {
        return new AiSemanticIndex(enabled(properties));
    }

    private static AiSemanticCacheProperties enabled(final AiSemanticCacheProperties properties) {
        properties.setEnabled(true);
        return properties;
    }

    private static AiSemanticScope scope(final String tenant) {
        return new AiSemanticScope(
                new AiResponseCacheScope(tenant, "subject", "access", "policy-1", "prompt-1", "selector", "rule"),
                new AiSemanticRoute("selector", "rule", "OpenAI", "gpt-4o"),
                new AiSemanticVectorSpace("text-embedding-3-small", "2024-01", "rev-1"), "digest-1");
    }

    private static AiSemanticScope scopeWithModel(final String tenant, final String model) {
        return new AiSemanticScope(
                new AiResponseCacheScope(tenant, "subject", "access", "policy-1", "prompt-1", "selector", "rule"),
                new AiSemanticRoute("selector", "rule", "OpenAI", model),
                new AiSemanticVectorSpace("text-embedding-3-small", "2024-01", "rev-1"), "digest-1");
    }

    private static AiSemanticScope scopeWithKnowledgeRevision(final String tenant, final String revision) {
        return new AiSemanticScope(
                new AiResponseCacheScope(tenant, "subject", "access", "policy-1", "prompt-1", "selector", "rule"),
                new AiSemanticRoute("selector", "rule", "OpenAI", "gpt-4o"),
                new AiSemanticVectorSpace("text-embedding-3-small", "2024-01", revision), "digest-1");
    }

    private static AiSemanticScope scopeWithDigest(final String tenant, final String digest) {
        return new AiSemanticScope(
                new AiResponseCacheScope(tenant, "subject", "access", "policy-1", "prompt-1", "selector", "rule"),
                new AiSemanticRoute("selector", "rule", "OpenAI", "gpt-4o"),
                new AiSemanticVectorSpace("text-embedding-3-small", "2024-01", "rev-1"), digest);
    }
}

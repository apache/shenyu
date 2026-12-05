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

import org.junit.jupiter.api.Test;

import java.util.Optional;
import java.util.concurrent.atomic.AtomicLong;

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

        clock.addAndGet(9L * NANOS_PER_SECOND);
        assertEquals(Optional.of("key-a"), index.lookup(scope, vector));
        clock.addAndGet(2L * NANOS_PER_SECOND);
        assertTrue(index.lookup(scope, vector).isEmpty());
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

    private static AiSemanticIndex index(final AiSemanticCacheProperties properties) {
        properties.setEnabled(true);
        return new AiSemanticIndex(properties);
    }

    private static AiSemanticScope scope(final String tenant) {
        return new AiSemanticScope(
                new AiSemanticIsolation(tenant, "user", "access", "policy-1", "prompt-1"),
                new AiSemanticRoute("selector", "rule", "OpenAI", "gpt-4o"),
                new AiSemanticVectorSpace("text-embedding-3-small", "2024-01", "rev-1"));
    }

    private static AiSemanticScope scopeWithModel(final String tenant, final String model) {
        return new AiSemanticScope(
                new AiSemanticIsolation(tenant, "user", "access", "policy-1", "prompt-1"),
                new AiSemanticRoute("selector", "rule", "OpenAI", model),
                new AiSemanticVectorSpace("text-embedding-3-small", "2024-01", "rev-1"));
    }

    private static AiSemanticScope scopeWithKnowledgeRevision(final String tenant, final String revision) {
        return new AiSemanticScope(
                new AiSemanticIsolation(tenant, "user", "access", "policy-1", "prompt-1"),
                new AiSemanticRoute("selector", "rule", "OpenAI", "gpt-4o"),
                new AiSemanticVectorSpace("text-embedding-3-small", "2024-01", revision));
    }
}

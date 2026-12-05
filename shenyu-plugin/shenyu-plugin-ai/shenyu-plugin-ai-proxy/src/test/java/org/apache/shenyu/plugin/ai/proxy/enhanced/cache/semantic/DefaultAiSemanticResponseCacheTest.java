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
import org.apache.shenyu.plugin.ai.proxy.enhanced.embedding.AiEmbeddingProvider;
import org.apache.shenyu.plugin.ai.proxy.enhanced.embedding.AiEmbeddingRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.embedding.AiEmbeddingResult;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test for {@link DefaultAiSemanticResponseCache}.
 */
class DefaultAiSemanticResponseCacheTest {

    private static final AiResponseCacheScope CACHE_SCOPE =
            new AiResponseCacheScope("tenant", "subject", "access", "policy", "prompt", "selector", "rule");

    private static final String BODY = "{\"model\":\"gpt-4o\",\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}";

    @Test
    void shouldLookUpRecordedVectorWithinTheSamePartition() {
        AiSemanticCacheProperties properties = enabled();
        AiSemanticIndex index = new AiSemanticIndex(properties);
        FakeEmbeddingProvider provider = new FakeEmbeddingProvider();
        DefaultAiSemanticResponseCache semantic =
                new DefaultAiSemanticResponseCache(provider, index, properties);
        index.record(scope(provider, properties), new float[]{1F, 0F}, "key-a");

        Optional<String> key = semantic.lookup(CACHE_SCOPE, request(BODY)).block();

        assertEquals(Optional.of("key-a"), key);
    }

    @Test
    void shouldIgnoreRequestsWithoutAUserMessage() {
        AiSemanticCacheProperties properties = enabled();
        AiSemanticIndex index = new AiSemanticIndex(properties);
        FakeEmbeddingProvider provider = new FakeEmbeddingProvider();
        DefaultAiSemanticResponseCache semantic =
                new DefaultAiSemanticResponseCache(provider, index, properties);
        String body = "{\"model\":\"gpt-4o\",\"messages\":[{\"role\":\"system\",\"content\":\"rules\"}]}";

        assertTrue(semantic.lookup(CACHE_SCOPE, request(body)).block().isEmpty());
    }

    @Test
    void shouldPropagateEmbeddingFailure() {
        AiSemanticCacheProperties properties = enabled();
        AiSemanticIndex index = new AiSemanticIndex(properties);
        FakeEmbeddingProvider provider = new FakeEmbeddingProvider();
        provider.failure.set(new IllegalStateException("embedding down"));
        DefaultAiSemanticResponseCache semantic =
                new DefaultAiSemanticResponseCache(provider, index, properties);

        StepVerifier.create(semantic.lookup(CACHE_SCOPE, request(BODY)))
                .expectError(IllegalStateException.class)
                .verify();
    }

    @Test
    void shouldIndexPublishedEntryAsynchronously() throws InterruptedException {
        AiSemanticCacheProperties properties = enabled();
        AiSemanticIndex index = new AiSemanticIndex(properties);
        FakeEmbeddingProvider provider = new FakeEmbeddingProvider();
        DefaultAiSemanticResponseCache semantic =
                new DefaultAiSemanticResponseCache(provider, index, properties);

        semantic.record(CACHE_SCOPE, request(BODY), "key-a");

        long deadline = System.currentTimeMillis() + 2_000L;
        while (index.lookup(scope(provider, properties), new float[]{1F, 0F}).isEmpty()
                && System.currentTimeMillis() < deadline) {
            Thread.sleep(10L);
        }
        assertEquals(Optional.of("key-a"), index.lookup(scope(provider, properties), new float[]{1F, 0F}));
    }

    private static AiSemanticCacheProperties enabled() {
        AiSemanticCacheProperties properties = new AiSemanticCacheProperties();
        properties.setEnabled(true);
        return properties;
    }

    private static AiSemanticScope scope(final AiEmbeddingProvider provider, final AiSemanticCacheProperties properties) {
        return new AiSemanticScope(
                CACHE_SCOPE,
                new AiSemanticRoute("selector", "rule", "OpenAI", "gpt-4o"),
                new AiSemanticVectorSpace(provider.model(), provider.version(), properties.getKnowledgeRevision()));
    }

    private static AiSemanticRequest request(final String body) {
        AiUpstreamRequest prepared = new AiUpstreamRequest();
        prepared.setUri(URI.create("https://upstream.example/v1/chat/completions"));
        prepared.setMethod("POST");
        prepared.setHeaders(Map.of("Authorization", List.of("Bearer secret")));
        prepared.setBody(body.getBytes(StandardCharsets.UTF_8));
        return new AiSemanticRequest(body, prepared, "OpenAI");
    }

    private static final class FakeEmbeddingProvider implements AiEmbeddingProvider {

        private final AtomicReference<Throwable> failure = new AtomicReference<>();

        @Override
        public String model() {
            return "test-embedding";
        }

        @Override
        public String version() {
            return "v1";
        }

        @Override
        public Mono<AiEmbeddingResult> embed(final AiEmbeddingRequest request) {
            Throwable error = failure.get();
            if (Objects.nonNull(error)) {
                return Mono.error(error);
            }
            return Mono.just(new AiEmbeddingResult(new float[]{1F, 0F}, model(), version(), 2));
        }
    }
}

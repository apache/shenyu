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

import org.apache.shenyu.common.ai.AiPromptRequestFacts;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiExactResponseCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiResponseCacheProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiResponseCacheScope;
import org.apache.shenyu.plugin.ai.proxy.enhanced.embedding.AiEmbeddingProvider;
import org.apache.shenyu.plugin.ai.proxy.enhanced.embedding.AiEmbeddingRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.embedding.AiEmbeddingResult;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test for {@link DefaultAiSemanticResponseCache}.
 */
class DefaultAiSemanticResponseCacheTest {

    private static final AiResponseCacheScope CACHE_SCOPE =
            new AiResponseCacheScope("tenant", "subject", "access", "policy", "prompt", "selector", "rule");

    private static final String BODY = "{\"model\":\"gpt-4o\",\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}";

    private static final String OTHER_QUESTION =
            "{\"model\":\"gpt-4o\",\"messages\":[{\"role\":\"user\",\"content\":\"hello there\"}]}";

    private static final String SYSTEM_CHANGED = "{\"model\":\"gpt-4o\",\"messages\":["
            + "{\"role\":\"system\",\"content\":\"answer in French\"},{\"role\":\"user\",\"content\":\"hello\"}]}";

    private static final String TEMPERATURE_CHANGED = "{\"model\":\"gpt-4o\",\"temperature\":1.5,"
            + "\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}";

    private static final String HISTORY_CHANGED = "{\"model\":\"gpt-4o\",\"messages\":["
            + "{\"role\":\"user\",\"content\":\"earlier\"},{\"role\":\"assistant\",\"content\":\"ok\"},"
            + "{\"role\":\"user\",\"content\":\"hello\"}]}";

    @Test
    void shouldLookUpRecordedVectorWithinTheSamePartition() throws InterruptedException {
        AiSemanticCacheProperties properties = enabled();
        AiSemanticIndex index = new AiSemanticIndex(properties);
        FakeEmbeddingProvider provider = new FakeEmbeddingProvider();
        DefaultAiSemanticResponseCache semantic =
                new DefaultAiSemanticResponseCache(provider, index, properties);

        semantic.record(CACHE_SCOPE, request(BODY), "key-a");

        assertEquals(Optional.of("key-a"), awaitLookup(semantic, request(OTHER_QUESTION)));
    }

    @Test
    void semanticReuseRequiresTheSameBoundPromptEvenWhenTheRenderedTextIsIdentical() {
        AiSemanticCacheProperties properties = enabled();
        AiSemanticIndex index = new AiSemanticIndex(properties);
        AiResponseCacheProperties exact = new AiResponseCacheProperties();
        exact.setEnabled(true);
        AiExactResponseCache cache = new AiExactResponseCache(exact,
                new DefaultAiSemanticResponseCache(new FakeEmbeddingProvider(), index, properties));
        AiPromptRequestFacts first = prompt("edge", "tenant", "v1", "digest-a");
        AtomicInteger calls = new AtomicInteger();
        execute(cache, BODY, first, calls);
        await().until(() -> index.partitionCount() == 1);
        execute(cache, OTHER_QUESTION, first, calls);
        assertEquals(1, calls.get());
        assertEquals(1, cache.semanticStats().hits());

        execute(cache, OTHER_QUESTION, prompt("edge", "tenant", "v2", "digest-a"), calls);
        execute(cache, OTHER_QUESTION, prompt("edge", "tenant", "v1", "digest-b"), calls);
        execute(cache, OTHER_QUESTION, prompt("other", "tenant", "v1", "digest-a"), calls);
        execute(cache, OTHER_QUESTION, null, calls);
        assertEquals(5, calls.get());
        assertEquals(5, cache.semanticStats().writes());
        execute(cache, OTHER_QUESTION, prompt("edge", "different-tenant", "v1", "digest-a"), calls);
        assertEquals(6, calls.get());
        assertEquals(5, cache.semanticStats().writes());
        assertEquals(1, cache.semanticStats().hits());
    }

    private static AiPromptRequestFacts prompt(final String namespace, final String tenant, final String version, final String digest) {
        return new AiPromptRequestFacts(namespace, tenant, new AiPromptRequestFacts.Revision("summary", version, digest, "family", Map.of()),
                Set.of("gpt-4o"), 1);
    }

    private static void execute(final AiExactResponseCache cache, final String body, final AiPromptRequestFacts prompt, final AtomicInteger calls) {
        AiSemanticRequest request = request(body);
        AiExactResponseCache.CacheRequest input = new AiExactResponseCache.CacheRequest(
                new AiExactResponseCache.CacheKeySource(body, request.prepared()),
                new AiExactResponseCache.CacheIdentity(request.provider(), request.clientProtocol(), request.targetProtocol()), true, prompt);
        String response = "{\"choices\":[{\"message\":{\"role\":\"assistant\",\"content\":\"answer\"},\"finish_reason\":\"stop\"}]}";
        cache.execute(input, value -> value.getBody().then(), writer -> {
            calls.incrementAndGet();
            return writer.apply(new AiUpstreamResponse(200, Map.of("Content-Type", List.of("application/json")),
                    Flux.just(response.getBytes(StandardCharsets.UTF_8))));
        }).contextWrite(context -> context.put(AiResponseCacheScope.REACTOR_KEY, CACHE_SCOPE)).block();
    }

    @Test
    void shouldNotMatchWhenAnswerChangingDimensionsChange() throws InterruptedException {
        AiSemanticCacheProperties properties = enabled();
        AiSemanticIndex index = new AiSemanticIndex(properties);
        FakeEmbeddingProvider provider = new FakeEmbeddingProvider();
        DefaultAiSemanticResponseCache semantic =
                new DefaultAiSemanticResponseCache(provider, index, properties);
        semantic.record(CACHE_SCOPE, request(BODY), "key-a");
        assertEquals(Optional.of("key-a"), awaitLookup(semantic, request(OTHER_QUESTION)));

        assertTrue(semantic.lookup(CACHE_SCOPE, request(SYSTEM_CHANGED)).block().isEmpty());
        assertTrue(semantic.lookup(CACHE_SCOPE, request(TEMPERATURE_CHANGED)).block().isEmpty());
        assertTrue(semantic.lookup(CACHE_SCOPE, request(HISTORY_CHANGED)).block().isEmpty());
        assertTrue(semantic.lookup(CACHE_SCOPE,
                request(BODY, "OpenAI", "anthropic-messages", "openai-chat")).block().isEmpty());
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
        assertEquals(0, provider.calls.get());
    }

    @Test
    void shouldBeInertWhenDisabled() {
        AiSemanticIndex index = new AiSemanticIndex(new AiSemanticCacheProperties());
        FakeEmbeddingProvider provider = new FakeEmbeddingProvider();
        DefaultAiSemanticResponseCache semantic =
                new DefaultAiSemanticResponseCache(provider, index, new AiSemanticCacheProperties());

        assertTrue(semantic.lookup(CACHE_SCOPE, request(BODY)).block().isEmpty());
        assertEquals(0, provider.calls.get());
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

        assertEquals(Optional.of("key-a"), awaitLookup(semantic, request(OTHER_QUESTION)));
    }

    private static Optional<String> awaitLookup(final DefaultAiSemanticResponseCache semantic,
                                                final AiSemanticRequest request) throws InterruptedException {
        long deadline = System.currentTimeMillis() + 2_000L;
        Optional<String> found = semantic.lookup(CACHE_SCOPE, request).block();
        while (found.isEmpty() && System.currentTimeMillis() < deadline) {
            Thread.sleep(10L);
            found = semantic.lookup(CACHE_SCOPE, request).block();
        }
        return found;
    }

    private static AiSemanticCacheProperties enabled() {
        AiSemanticCacheProperties properties = new AiSemanticCacheProperties();
        properties.setEnabled(true);
        return properties;
    }

    private static AiSemanticRequest request(final String body) {
        return request(body, "OpenAI", "openai-chat", "openai-chat");
    }

    private static AiSemanticRequest request(final String body, final String provider,
                                             final String clientProtocol, final String targetProtocol) {
        AiUpstreamRequest prepared = new AiUpstreamRequest();
        prepared.setUri(URI.create("https://upstream.example/v1/chat/completions"));
        prepared.setMethod("POST");
        prepared.setHeaders(Map.of("Authorization", List.of("Bearer secret")));
        prepared.setBody(body.getBytes(StandardCharsets.UTF_8));
        return new AiSemanticRequest(body, prepared, provider, clientProtocol, targetProtocol);
    }

    private static final class FakeEmbeddingProvider implements AiEmbeddingProvider {

        private final AtomicReference<Throwable> failure = new AtomicReference<>();

        private final AtomicInteger calls = new AtomicInteger();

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
            calls.incrementAndGet();
            return Mono.just(new AiEmbeddingResult(new float[]{1F, 0F}, model(), version(), 2));
        }
    }
}

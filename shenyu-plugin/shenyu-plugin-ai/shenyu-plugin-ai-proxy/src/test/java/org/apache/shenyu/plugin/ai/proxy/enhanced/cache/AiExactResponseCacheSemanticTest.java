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

package org.apache.shenyu.plugin.ai.proxy.enhanced.cache;

import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic.AiSemanticFailureMode;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic.AiSemanticRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.semantic.AiSemanticResponseCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;
import reactor.util.context.Context;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Function;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;

/**
 * Test for semantic lookup integration in {@link AiExactResponseCache}.
 */
class AiExactResponseCacheSemanticTest {

    private static final String REQUEST = "{\"model\":\"test-model\",\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}";

    private static final String RESPONSE = "{\"id\":\"chatcmpl-test\",\"choices\":[{\"index\":0,\"message\":{\"role\":\"assistant\",\"content\":\"hello back\"},"
            + "\"finish_reason\":\"stop\"}],\"usage\":{\"prompt_tokens\":5,\"completion_tokens\":3,\"total_tokens\":8}}";

    private static final AiResponseCacheScope SCOPE =
            new AiResponseCacheScope("tenant", "subject", "access", "policy", "prompt", "selector", "rule");

    @Test
    void shouldReplaySemanticKeyAfterExactMiss() {
        FakeSemantic semantic = new FakeSemantic();
        AiExactResponseCache cache = new AiExactResponseCache(enabled(), semantic);
        AtomicInteger calls = new AtomicInteger();
        complete(call(cache, REQUEST, request(REQUEST), SCOPE, success(), calls));
        assertEquals(1, calls.get());
        assertNotNull(semantic.recordedKey.get());

        String similar = "{\"model\":\"test-model\",\"messages\":[{\"role\":\"user\",\"content\":\"hello there\"}]}";
        AtomicReference<byte[]> replayed = new AtomicReference<>();
        complete(call(cache, similar, request(similar), SCOPE, success(), value -> {
            return value.getBody().doOnNext(replayed::set).then();
        }, calls));

        assertEquals(1, calls.get());
        assertArrayEquals(RESPONSE.getBytes(StandardCharsets.UTF_8), replayed.get());
        assertEquals(new AiExactResponseCache.SemanticSnapshot(1, 0, 1), cache.semanticStats());
    }

    @Test
    void shouldBypassUpstreamWhenLookupFailsInBypassMode() {
        FakeSemantic semantic = new FakeSemantic();
        semantic.failure.set(new IllegalStateException("embedding down"));
        AiExactResponseCache cache = new AiExactResponseCache(enabled(), semantic);
        AtomicInteger calls = new AtomicInteger();

        complete(call(cache, REQUEST, request(REQUEST), SCOPE, success(), calls));

        assertEquals(1, calls.get());
        assertEquals(1, cache.semanticStats().lookupFailures());
        assertEquals(0, cache.semanticStats().hits());
    }

    @Test
    void shouldPropagateLookupFailureInFailRequestMode() {
        FakeSemantic semantic = new FakeSemantic();
        semantic.mode = AiSemanticFailureMode.FAIL_REQUEST;
        semantic.failure.set(new IllegalStateException("embedding down"));
        AiExactResponseCache cache = new AiExactResponseCache(enabled(), semantic);
        AtomicInteger calls = new AtomicInteger();

        StepVerifier.create(call(cache, REQUEST, request(REQUEST), SCOPE, success(), calls))
                .expectError(IllegalStateException.class)
                .verify();

        assertEquals(0, calls.get());
        assertEquals(1, cache.semanticStats().lookupFailures());
    }

    @Test
    void shouldFillUpstreamWhenSemanticKeyIsNoLongerStored() {
        FakeSemantic semantic = new FakeSemantic();
        semantic.recordedKey.set("missing");
        AiExactResponseCache cache = new AiExactResponseCache(enabled(), semantic);
        AtomicInteger calls = new AtomicInteger();

        complete(call(cache, REQUEST, request(REQUEST), SCOPE, success(), calls));

        assertEquals(1, calls.get());
        assertEquals(0, cache.semanticStats().hits());
    }

    @Test
    void shouldIgnoreSynchronousRecordFailureAfterSuccessfulFill() {
        FakeSemantic semantic = new FakeSemantic();
        semantic.recordFailure = new IllegalStateException("record boom");
        AiExactResponseCache cache = new AiExactResponseCache(enabled(), semantic);
        AtomicInteger calls = new AtomicInteger();

        complete(call(cache, REQUEST, request(REQUEST), SCOPE, success(), calls));

        assertEquals(1, calls.get());
        assertEquals(1, cache.semanticStats().writes());
    }

    private AiResponseCacheProperties enabled() {
        AiResponseCacheProperties properties = new AiResponseCacheProperties();
        properties.setEnabled(true);
        return properties;
    }

    private AiUpstreamRequest request(final String body) {
        AiUpstreamRequest request = new AiUpstreamRequest();
        request.setUri(URI.create("https://upstream.example/v1/chat/completions"));
        request.setMethod("POST");
        request.setHeaders(Map.of("Authorization", List.of("Bearer secret")));
        request.setBody(body.getBytes(StandardCharsets.UTF_8));
        return request;
    }

    private AiUpstreamResponse success() {
        return new AiUpstreamResponse(200, Map.of("Content-Type", List.of("application/json; charset=utf-8")),
                Flux.defer(() -> Flux.just(RESPONSE.getBytes(StandardCharsets.UTF_8))));
    }

    private Mono<Void> call(final AiExactResponseCache cache, final String original, final AiUpstreamRequest prepared,
                            final AiResponseCacheScope scope, final AiUpstreamResponse response,
                            final AtomicInteger calls) {
        return call(cache, original, prepared, scope, response, value -> value.getBody().then(), calls);
    }

    private Mono<Void> call(final AiExactResponseCache cache, final String original, final AiUpstreamRequest prepared,
                            final AiResponseCacheScope scope, final AiUpstreamResponse response,
                            final Function<AiUpstreamResponse, Mono<Void>> consumer, final AtomicInteger calls) {
        return cache.execute(
                        new AiExactResponseCache.CacheRequest(
                                new AiExactResponseCache.CacheKeySource(original, prepared),
                                new AiExactResponseCache.CacheIdentity("OpenAI", "openai-chat", "openai-chat"), true),
                        consumer,
                        upstream -> {
                            calls.incrementAndGet();
                            return upstream.apply(response);
                        })
                .contextWrite(Context.of(AiResponseCacheScope.REACTOR_KEY, scope));
    }

    private void complete(final Mono<Void> operation) {
        StepVerifier.create(operation).verifyComplete();
    }

    private static final class FakeSemantic implements AiSemanticResponseCache {

        private final AtomicReference<String> recordedKey = new AtomicReference<>();

        private final AtomicReference<Throwable> failure = new AtomicReference<>();

        private volatile Throwable recordFailure;

        private AiSemanticFailureMode mode = AiSemanticFailureMode.BYPASS;

        @Override
        public AiSemanticFailureMode failureMode() {
            return mode;
        }

        @Override
        public Mono<Optional<String>> lookup(final AiResponseCacheScope scope, final AiSemanticRequest request) {
            Throwable error = failure.get();
            if (Objects.nonNull(error)) {
                return Mono.error(error);
            }
            return Mono.just(Optional.ofNullable(recordedKey.get()));
        }

        @Override
        public void record(final AiResponseCacheScope scope, final AiSemanticRequest request, final String exactKey) {
            if (Objects.nonNull(recordFailure)) {
                throw (RuntimeException) recordFailure;
            }
            recordedKey.set(exactKey);
        }
    }
}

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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service;

import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiCallOutcome;
import org.apache.shenyu.common.metrics.AiFallbackFacts;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiTransportException;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import static org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyTestUtils.protocolRouteResolver;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests for the fallback transition facts carried by an actually started fallback attempt.
 */
class AiProxyFallbackFactsTest {

    private static final String BODY = "{\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}";

    /**
     * The number of upstream calls that fail before the fallback target is reached. It is one more
     * than the configured retry allowance so that the retries are exhausted first.
     */
    private static final int FAILURES_BEFORE_FALLBACK = 2;

    @Test
    void primaryThenRetryThenFallbackCarriesTheTransitionFacts() throws InterruptedException {
        final Sink sink = new Sink();
        final AtomicInteger calls = new AtomicInteger();
        final AiProxyEngine engine = engine(request -> Mono.just(response(calls.incrementAndGet() <= FAILURES_BEFORE_FALLBACK
                ? 503 : 200, Flux.just(bytes("{}")))), sink);
        engine.execute(BODY, config("primary-model"), Optional.of(config("fallback-model")),
                result -> result.getBody().then()).block();
        assertTrue(sink.finished.await(5, TimeUnit.SECONDS));
        assertEquals(List.of(AiAttemptEvent.Kind.PRIMARY, AiAttemptEvent.Kind.RETRY, AiAttemptEvent.Kind.FALLBACK),
                sink.attempts.stream().map(AiAttemptEvent::kind).toList());

        // The attempt that failed is published before the fallback decision, so it carries no facts.
        assertNull(sink.attempts.get(0).fallbackFacts());
        assertNull(sink.attempts.get(1).fallbackFacts());

        // Only the attempt that actually started the fallback carries the transition facts.
        final AiFallbackFacts facts = sink.attempts.get(2).fallbackFacts();
        assertNotNull(facts);
        assertEquals("primary-model", facts.fromModel());
        assertEquals("fallback-model", facts.toModel());
        assertEquals(AiFallbackFacts.Reason.UPSTREAM_STATUS, facts.reason());
    }

    @Test
    void theFailingAttemptIsPublishedBeforeTheFallbackFactsExist() throws InterruptedException {
        final Sink sink = new Sink();
        final AtomicInteger calls = new AtomicInteger();
        final AiProxyEngine engine = engine(request -> Mono.just(response(calls.incrementAndGet() <= FAILURES_BEFORE_FALLBACK
                ? 503 : 200, Flux.just(bytes("{}")))), sink);
        engine.execute(BODY, config("primary-model"), Optional.of(config("fallback-model")),
                result -> result.getBody().then()).block();
        assertTrue(sink.finished.await(5, TimeUnit.SECONDS));
        assertEquals(3, sink.attempts.size());
        // The published order is the registration order: the failed attempts, then the fallback.
        assertEquals(AiAttemptEvent.Kind.PRIMARY, sink.attempts.get(0).kind());
        assertEquals(AiAttemptEvent.Kind.RETRY, sink.attempts.get(1).kind());
        assertEquals(AiAttemptEvent.Kind.FALLBACK, sink.attempts.get(2).kind());
        assertNull(sink.attempts.get(0).fallbackFacts());
        assertNull(sink.attempts.get(1).fallbackFacts());
        assertNotNull(sink.attempts.get(2).fallbackFacts());
    }

    @Test
    void aSuppressedFallbackCreatesNoAttemptAndNoFacts() throws InterruptedException {
        final Sink sink = new Sink();
        final AtomicInteger calls = new AtomicInteger();
        final AiProxyRetryProperties properties = new AiProxyRetryProperties(1, 1, Duration.ZERO);
        properties.getReplay().setResponseStatus(AiProxyRetryProperties.ReplayMode.NEVER);
        final AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi())),
                protocolRouteResolver(),
                request -> {
                    calls.incrementAndGet();
                    return Mono.just(response(503, Flux.just(bytes("{}"))));
                })
                .retryProperties(properties)
                .observer(sink)
                .build();
        engine.execute(BODY, config("primary-model"), Optional.of(config("fallback-model")),
                result -> result.getBody().then()).block();
        assertTrue(sink.finished.await(5, TimeUnit.SECONDS));
        // The replay policy forbade the fallback, so only the primary attempt ran and no facts exist.
        assertEquals(1, calls.get());
        assertEquals(1, sink.attempts.size());
        assertEquals(AiAttemptEvent.Kind.PRIMARY, sink.attempts.get(0).kind());
        assertNull(sink.attempts.get(0).fallbackFacts());
        assertTrue(sink.attempts.stream().noneMatch(attempt -> attempt.kind() == AiAttemptEvent.Kind.FALLBACK));
    }

    @Test
    void aFailedFallbackPreparationCreatesNoFallbackAttempt() throws InterruptedException {
        final Sink sink = new Sink();
        final AtomicInteger calls = new AtomicInteger();
        // Every upstream call fails, so the request reaches the fallback and fails there.
        final AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            return Mono.just(response(503, Flux.just(bytes("{}"))));
        }, sink);
        final AiCommonConfig invalidFallback = config("fallback-model");
        invalidFallback.setMaxTokens(0);
        StepVerifier.create(engine.execute(BODY, config("primary-model"), Optional.of(invalidFallback),
                        result -> result.getBody().then()))
                .expectErrorSatisfies(this::assertFallbackPreparationFailure)
                .verify();
        assertTrue(sink.finished.await(5, TimeUnit.SECONDS));
        // The fallback target could not be prepared, so no fallback attempt and no facts exist.
        // The attempts that ran before the fallback was prepared are still reported, so an
        // unusable fallback target does not hide the upstream attempts that really happened.
        assertEquals(FAILURES_BEFORE_FALLBACK, calls.get());
        assertEquals(FAILURES_BEFORE_FALLBACK, sink.attempts.size());
        assertEquals(AiAttemptEvent.Kind.PRIMARY, sink.attempts.get(0).kind());
        assertEquals(AiAttemptEvent.Kind.RETRY, sink.attempts.get(1).kind());
        assertTrue(sink.attempts.stream().noneMatch(attempt -> attempt.kind() == AiAttemptEvent.Kind.FALLBACK));
        assertTrue(sink.attempts.stream().allMatch(attempt -> Objects.isNull(attempt.fallbackFacts())));
    }

    private void assertFallbackPreparationFailure(final Throwable error) {
        assertTrue(error instanceof AiProxyException);
        assertEquals(AiProxyException.Kind.PROVIDER, ((AiProxyException) error).getKind());
        assertEquals("Invalid AI provider configuration", error.getMessage());
        assertEquals("maxTokens.nonPositive", error.getCause().getMessage());
    }

    @Test
    void aCancelledRequestCarriesNoFallbackFacts() {
        final Sink sink = new Sink();
        StepVerifier.withVirtualTime(() -> {
            final AiProxyEngine engine = engine(request -> Mono.just(response(503, Flux.just(bytes("{}")))), sink);
            return engine.execute(BODY, config("primary-model"), Optional.empty(), result -> result.getBody().then());
        }).then(() -> assertEquals(2, sink.attempts.size())).thenCancel().verify();
        assertEquals(1, sink.events.size());
        assertEquals(AiCallOutcome.CANCELLED, sink.events.get(0).outcome());
        assertTrue(sink.attempts.stream().allMatch(attempt -> Objects.isNull(attempt.fallbackFacts())));
    }

    @Test
    void anUnknownModelStaysAbsentInsteadOfBeingFabricated() throws InterruptedException {
        final Sink sink = new Sink();
        final AtomicInteger calls = new AtomicInteger();
        final AiProxyEngine engine = engine(request -> Mono.just(response(calls.incrementAndGet() <= FAILURES_BEFORE_FALLBACK
                ? 503 : 200, Flux.just(bytes("{}")))), sink);
        final AiCommonConfig primary = config("primary-model");
        primary.setModel(null);
        final AiCommonConfig fallback = config("fallback-model");
        fallback.setModel(null);
        engine.execute(BODY, primary, Optional.of(fallback), result -> result.getBody().then()).block();
        assertTrue(sink.finished.await(5, TimeUnit.SECONDS));
        assertEquals(3, sink.attempts.size());
        final AiFallbackFacts facts = sink.attempts.get(2).fallbackFacts();
        assertNotNull(facts);
        assertNull(facts.fromModel());
        assertNull(facts.toModel());
        assertEquals(AiFallbackFacts.Reason.UPSTREAM_STATUS, facts.reason());
    }

    @Test
    void aTransportFailureIsClassifiedAsAnUpstreamTransportReason() throws InterruptedException {
        final Sink sink = new Sink();
        final AtomicInteger calls = new AtomicInteger();
        final AiProxyEngine engine = engine(request -> {
            if (calls.incrementAndGet() <= FAILURES_BEFORE_FALLBACK) {
                return Mono.error(new AiTransportException(AiTransportException.Kind.CONNECT_TIMEOUT, "fixture", null));
            }
            return Mono.just(response(200, Flux.just(bytes("{}"))));
        }, sink);
        engine.execute(BODY, config("primary-model"), Optional.of(config("fallback-model")),
                result -> result.getBody().then()).block();
        assertTrue(sink.finished.await(5, TimeUnit.SECONDS));
        assertEquals(3, sink.attempts.size());
        final AiFallbackFacts facts = sink.attempts.get(2).fallbackFacts();
        assertNotNull(facts);
        assertEquals(AiFallbackFacts.Reason.UPSTREAM_TRANSPORT, facts.reason());
    }

    @Test
    void theLogicalRecordCarriesNoFallbackFacts() throws InterruptedException {
        final Sink sink = new Sink();
        final AtomicInteger calls = new AtomicInteger();
        final AiProxyEngine engine = engine(request -> Mono.just(response(calls.incrementAndGet() <= FAILURES_BEFORE_FALLBACK
                ? 503 : 200, Flux.just(bytes("{}")))), sink);
        engine.execute(BODY, config("primary-model"), Optional.of(config("fallback-model")),
                result -> result.getBody().then()).block();
        assertTrue(sink.finished.await(5, TimeUnit.SECONDS));
        assertEquals(1, sink.events.size());
        assertEquals(AiCallOutcome.SUCCESS, sink.events.get(0).outcome());
        assertEquals(3, sink.events.get(0).attemptCount());
        // The logical record describes the request rather than one transition, so it carries no
        // fallback facts. The attempt that actually started the fallback carries the transition.
        assertTrue(sink.attempts.stream().filter(attempt -> attempt.kind() != AiAttemptEvent.Kind.FALLBACK)
                .allMatch(attempt -> Objects.isNull(attempt.fallbackFacts())));
        assertNotNull(sink.attempts.stream().filter(attempt -> attempt.kind() == AiAttemptEvent.Kind.FALLBACK)
                .findFirst().orElseThrow().fallbackFacts());
    }

    private AiProxyEngine engine(final AiProxyTransport transport, final AiCallObserver observer) {
        return AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                        new AiProxyProviderFactory(List.of(new OpenAi())), protocolRouteResolver(), transport)
                .retryProperties(new AiProxyRetryProperties(1, 1, Duration.ZERO))
                .observer(observer)
                .build();
    }

    private AiCommonConfig config(final String model) {
        final AiCommonConfig config = new AiCommonConfig();
        config.setProvider("OpenAI");
        config.setBaseUrl("https://fixture.invalid");
        config.setApiKey("fixture-key");
        config.setModel(model);
        config.setStream(false);
        return config;
    }

    private AiUpstreamResponse response(final int status, final Flux<byte[]> body) {
        return new AiUpstreamResponse(status, Map.of(), body);
    }

    private byte[] bytes(final String text) {
        return text.getBytes(StandardCharsets.UTF_8);
    }

    private static final class Sink implements AiCallObserver {

        private final List<AiAttemptEvent> attempts = new ArrayList<>();

        private final List<AiTerminalEvent> events = new ArrayList<>();

        private final CountDownLatch finished = new CountDownLatch(1);

        @Override
        public void record(final AiTerminalEvent event) {
            events.add(event);
            finished.countDown();
        }

        @Override
        public void recordAttempt(final AiAttemptEvent event) {
            attempts.add(event);
        }
    }
}

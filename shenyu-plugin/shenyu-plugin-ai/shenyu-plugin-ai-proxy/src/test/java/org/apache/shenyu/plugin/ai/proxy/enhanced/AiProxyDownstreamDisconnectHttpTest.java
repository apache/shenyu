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

package org.apache.shenyu.plugin.ai.proxy.enhanced;

import io.netty.channel.ChannelOption;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.ProxyApiKeyData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.AiProxyHandle;
import org.apache.shenyu.common.metrics.AgentRuntimeMetrics;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiCallOutcome;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiProxyPluginHandler;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiStreamRetirement;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyEngine;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyRetryProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.config.AiProxyConfigService;
import org.apache.shenyu.plugin.ai.proxy.enhanced.subscriber.CommonAiProxyApiKeyDataSubscriber;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransportProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.NettyAiProxyTransport;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.client.reactive.ReactorClientHttpConnector;
import org.springframework.http.server.reactive.ReactorHttpHandlerAdapter;
import org.springframework.web.reactive.function.client.WebClient;
import org.springframework.web.reactive.function.client.WebClientResponseException;
import org.springframework.web.server.adapter.WebHttpHandlerBuilder;
import reactor.core.Disposable;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.netty.DisposableServer;
import reactor.netty.http.client.HttpClient;
import reactor.netty.http.server.HttpServer;
import reactor.test.StepVerifier;

import java.io.IOException;
import java.io.InputStream;
import java.net.InetSocketAddress;
import java.net.Socket;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyTestUtils.protocolRouteResolver;

/**
 * Downstream disconnect and configuration retirement across the AI proxy terminal boundary.
 *
 * <p>Every case runs a real WebClient client against a real WebFlux gateway whose response writer
 * proxies a real Reactor Netty SSE upstream, so a peer disconnect is a socket fact instead of a
 * mocked exchange signal.</p>
 */
class AiProxyDownstreamDisconnectHttpTest {

    private static final Duration TIMEOUT = Duration.ofSeconds(10);

    private static final int SOCKET_BUFFER_BYTES = 32 * 1024;

    private static final long POLL_MILLIS = 20L;

    private static final int STABLE_POLLS = 4;

    private static final String FIRST_CHUNK = "data: {\"choices\":[{\"delta\":{\"content\":\"hello\"}}]}\n\n";

    private static final String TERMINAL_CHUNK = "data: [DONE]\n\n";

    private static final String REQUEST_BODY = "{\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}],\"stream\":true}";

    @Test
    void anotherNamespacesDefaultsCannotRedirectOrInterruptTheStream() {
        Sinks.One<String> finish = Sinks.one();
        try (AiStreamRetirement retirement = new AiStreamRetirement(Duration.ZERO, 1);
                Probe probe = new Probe(Flux.just(FIRST_CHUNK).concatWith(finish.asMono()), null, null, retirement)) {
            PluginData original = PluginData.builder().namespaceId("test").enabled(true).config(probe.selector.getHandle()).build();
            probe.handler.handlerPlugin(original);
            probe.selector.setHandle("{}");
            probe.handler.handlerSelector(probe.selector);
            PluginData other = PluginData.builder().namespaceId("other").enabled(true).config("{\"model\":\"other\"}").build();
            probe.handler.handlerPlugin(other);
            StepVerifier.create(probe.events())
                    .expectNextMatches(event -> event.contains("hello"))
                    .then(() -> {
                        other.setConfig("{\"model\":\"updated\"}");
                        probe.handler.handlerPlugin(other);
                        probe.handler.handlerPlugin(original);
                        assertEquals(1, retirement.size());
                        finish.tryEmitValue(TERMINAL_CHUNK);
                    })
                    .expectNext("[DONE]").expectComplete().verify(TIMEOUT);
            probe.awaitTerminal();
            assertEquals(AiCallOutcome.SUCCESS, probe.terminal().outcome());
            assertEquals(1, probe.upstreamCalls());
            await().atMost(TIMEOUT).until(() -> retirement.size() == 0);
        }
    }

    @Test
    void replacementRoutesNewRequestsWhileTheOriginalStreamFinishes() {
        Sinks.One<String> finish = Sinks.one();
        DisposableServer replacement = HttpServer.create().host("127.0.0.1").port(0)
                .handle((request, response) -> response.header("Content-Type", "text/event-stream")
                        .sendString(Flux.just(FIRST_CHUNK.replace("hello", "new"), TERMINAL_CHUNK))).bindNow();
        try (AiStreamRetirement retirement = new AiStreamRetirement(Duration.ofMinutes(1), 2);
                Probe probe = new Probe(Flux.just(FIRST_CHUNK).concatWith(finish.asMono()), null, null, retirement)) {
            StepVerifier.create(probe.events())
                    .expectNextMatches(event -> event.contains("hello"))
                    .then(() -> {
                        probe.publish(replacement.port(), "new-model");
                        assertEquals(1, retirement.snapshot().retiring());
                        assertTrue(retirement.snapshot().remainingMillis() > 0);
                        StepVerifier.create(probe.events()).expectNextMatches(event -> event.contains("new"))
                                .expectNext("[DONE]").expectComplete().verify(TIMEOUT);
                        assertEquals(1, retirement.snapshot().retiring());
                        finish.tryEmitValue(TERMINAL_CHUNK);
                    })
                    .expectNext("[DONE]").expectComplete().verify(TIMEOUT);
            assertEquals(1, probe.upstreamCalls());
            await().atMost(TIMEOUT).until(() -> retirement.size() == 0 && probe.terminals().size() == 2);
            probe.terminals().forEach(event -> assertEquals(AiCallOutcome.SUCCESS, event.outcome()));
        } finally {
            replacement.disposeNow();
        }
    }

    @Test
    void repeatedReloadCannotExtendGraceOrReplayCommittedOutput() {
        try (AiStreamRetirement retirement = new AiStreamRetirement(Duration.ofSeconds(1), 1);
                Probe probe = new Probe(Flux.just(FIRST_CHUNK).concatWith(Flux.never()), null, null, retirement)) {
            StepVerifier.create(probe.events())
                    .expectNextMatches(event -> event.contains("hello"))
                    .then(() -> probe.publish(probe.upstream.port(), "second"))
                    .expectNoEvent(Duration.ofMillis(150))
                    .then(() -> {
                        long remaining = retirement.snapshot().remainingMillis();
                        assertTrue(remaining > 0);
                        probe.publish(probe.upstream.port(), "third");
                        assertEquals(1, retirement.snapshot().retiring());
                        assertTrue(retirement.snapshot().remainingMillis() <= remaining);
                    })
                    .expectError().verify(TIMEOUT);
            assertNotSuccess(probe);
            assertTrue(probe.awaitUpstreamCancelled());
            assertEquals(0, retirement.size());
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void ruleDeletionInterruptsAStreamAlreadyInGrace(final boolean nativeMode) {
        AiProxyTransportProperties nativeProperties = nativeMode ? new AiProxyTransportProperties() : null;
        try (AiStreamRetirement retirement = new AiStreamRetirement(Duration.ofMinutes(1), 1);
                Probe probe = new Probe(Flux.just(FIRST_CHUNK).concatWith(Flux.never()), nativeProperties, null, retirement)) {
            StepVerifier.create(probe.events())
                    .expectNextMatches(event -> event.contains("hello"))
                    .then(() -> {
                        probe.publish(probe.upstream.port(), "second");
                        assertEquals(1, retirement.snapshot().retiring());
                        probe.handler.removeRule(probe.rule);
                    })
                    .expectError().verify(TIMEOUT);
            assertNotSuccess(probe);
            assertTrue(probe.awaitUpstreamCancelled());
            assertEquals(0, retirement.size());
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void deletingProxyKeyStopsCommittedOutputAndRejectsNewAdmission(final boolean bearer) {
        try (AiStreamRetirement retirement = new AiStreamRetirement(Duration.ofMinutes(1), 2);
                Probe probe = new Probe(Flux.just(FIRST_CHUNK).concatWith(Flux.never()), null, null, retirement)) {
            final CommonAiProxyApiKeyDataSubscriber keys = new CommonAiProxyApiKeyDataSubscriber(retirement);
            final ProxyApiKeyData key = ProxyApiKeyData.builder().id("mapping").selectorId(probe.selectorId).namespaceId("test")
                    .proxyApiKey("client-key").realApiKey("provider-key").enabled(true).build();
            probe.handle.setProxyEnabled("true");
            probe.handle.setProxyBearerEnabled(bearer);
            probe.publish(probe.upstream.port(), "protected");
            WebClient client = WebClient.builder().defaultHeader(bearer ? HttpHeaders.AUTHORIZATION : Constants.X_API_KEY,
                    bearer ? "Bearer " + key.getProxyApiKey() : key.getProxyApiKey()).build();
            keys.onSubscribe(key);
            try {
                StepVerifier.create(probe.post(client).bodyToFlux(String.class))
                        .expectNextMatches(event -> event.contains("hello"))
                        .then(() -> keys.unSubscribe(key))
                        .expectError().verify(TIMEOUT);
                assertTrue(probe.awaitUpstreamCancelled());
                StepVerifier.create(probe.post(client).bodyToFlux(String.class))
                        .expectError(WebClientResponseException.Unauthorized.class).verify(TIMEOUT);
                assertEquals(1, probe.upstreamCalls());
                await().atMost(TIMEOUT).until(() -> retirement.size() == 0);
            } finally {
                keys.unSubscribe(key);
            }
        }
    }

    @Test
    void disconnectDuringGraceReleasesTrackingAndCancelsTheOriginalCall() {
        try (AiStreamRetirement retirement = new AiStreamRetirement(Duration.ofMinutes(1), 1);
                Probe probe = new Probe(Flux.just(FIRST_CHUNK).concatWith(Flux.never()), null, null, retirement)) {
            StepVerifier.create(probe.events())
                    .expectNextMatches(event -> event.contains("hello"))
                    .then(() -> {
                        probe.publish(probe.upstream.port(), "second");
                        assertEquals(1, retirement.snapshot().retiring());
                    })
                    .thenCancel().verify(TIMEOUT);
            assertInterrupted(probe);
            assertEquals(0, retirement.size());
        }
    }

    @Test
    void pendingCallOccupiesCapacityAndCanBeRevokedBeforeTheFirstEvent() {
        try (AiStreamRetirement retirement = new AiStreamRetirement(Duration.ofMinutes(1), 1);
                Probe probe = new Probe(Flux.never(), null, null, retirement)) {
            StepVerifier.create(probe.events())
                    .then(() -> {
                        assertTrue(Probe.await(probe.upstreamStarted));
                        StepVerifier.create(probe.events()).expectError(WebClientResponseException.ServiceUnavailable.class).verify(TIMEOUT);
                        probe.handler.removeRule(probe.rule);
                    })
                    .expectError(WebClientResponseException.ServiceUnavailable.class).verify(TIMEOUT);
            assertTrue(probe.awaitUpstreamCancelled());
            assertEquals(1, probe.upstreamCalls());
            await().atMost(TIMEOUT).until(() -> retirement.size() == 0);
        }
    }

    @Test
    void clientDisconnectBeforeFirstChunkIsReportedAsCancelled() {
        try (Probe probe = new Probe(Flux.never())) {
            probe.disconnectBeforeFirstChunk();
            assertInterrupted(probe);
            assertNull(probe.terminal().downstreamFlushMillis());
        }
    }

    @Test
    void clientDisconnectAfterFirstChunkIsReportedAsCancelled() {
        try (Probe probe = new Probe(Flux.just(FIRST_CHUNK).concatWith(Flux.never()))) {
            probe.disconnectAfterFirstChunk();
            assertInterrupted(probe);
            assertNotNull(probe.terminal().downstreamFlushMillis());
        }
    }

    @Test
    void nativeDisconnectCancelsThePendingUpstream() {
        try (Probe probe = new Probe(Flux.never(), new AiProxyTransportProperties())) {
            probe.disconnectBeforeFirstChunk();
            assertSingleObservation(probe);
            assertEquals(AiCallOutcome.CANCELLED, probe.terminal().outcome());
            assertTrue(probe.awaitUpstreamCancelled(), "the original pending vendor call must be cancelled");
            assertTrue(Probe.await(probe.vendorConnectionClosed), "the gateway must release its original vendor connection");
            assertEquals(1, probe.upstreamCalls());
        }
    }

    @Test
    void nativeDisconnectCancelsTheOpenResponseBody() {
        try (Probe probe = new Probe(Flux.just(FIRST_CHUNK).concatWith(Flux.never()), new AiProxyTransportProperties())) {
            probe.disconnectAfterFirstChunk();
            assertInterrupted(probe);
            assertTrue(Probe.await(probe.vendorConnectionClosed), "the gateway must release its original vendor connection");
        }
    }

    @Test
    void nativeClientReceivesFirstEventBeforeVendorDisconnectsWithoutReplay() {
        Sinks.Empty<Void> disconnect = Sinks.empty();
        Flux<String> stream = Flux.just(FIRST_CHUNK).concatWith(disconnect.asMono().then(Mono.error(new IOException("vendor disconnected"))));
        try (Probe probe = new Probe(stream, new AiProxyTransportProperties())) {
            StringBuilder received = new StringBuilder();
            probe.incoming().doOnNext(buffer -> {
                try {
                    received.append(buffer.toString(StandardCharsets.UTF_8));
                    if (received.length() >= FIRST_CHUNK.length()) {
                        disconnect.tryEmitEmpty();
                    }
                } finally {
                    DataBufferUtils.release(buffer);
                }
            }).onErrorResume(ignored -> Flux.empty()).then().block(TIMEOUT);
            probe.awaitTerminal();
            assertEquals(FIRST_CHUNK, received.toString());
            assertEquals(1, probe.upstreamCalls());
            assertEquals(1, probe.terminal().attemptCount());
        }
    }

    @Test
    void nativeUploadOverflowReturnsPayloadTooLargeToDownstream() {
        final AiProxyTransportProperties properties = new AiProxyTransportProperties();
        properties.setMaxRequestBytes(3);
        try (Probe probe = new Probe(Flux.never(), properties)) {
            assertEquals(413, probe.statusForChunkedUpload());
            probe.awaitTerminal();
            assertEquals(1, probe.terminal().attemptCount(), "a streaming overflow stops an attempt already in progress");
        }
    }

    @Test
    void terminalMarkerStreamStaysSuccessful() {
        try (Probe probe = new Probe(Flux.just(FIRST_CHUNK, TERMINAL_CHUNK))) {
            probe.consumeFully();
            assertSingleObservation(probe);
            assertEquals(AiCallOutcome.SUCCESS, probe.terminal().outcome());
            assertEquals("UPSTREAM_MARKER", probe.terminal().completion().evidence().name());
            assertTrue(probe.metricOutcomes().stream().map(Enum::name).anyMatch("SUCCESS"::equals),
                    "runtime metrics must observe the successful outcome");
            assertFalse(probe.metricOutcomes().stream().map(Enum::name).anyMatch("CANCELLED"::equals),
                    "a protocol terminal marker must not be reported as cancelled");
        }
    }

    @Test
    void cleanEofWithoutTerminalMarkerStaysSuccessful() {
        try (Probe probe = new Probe(Flux.just(FIRST_CHUNK))) {
            probe.consumeFully();
            assertSingleObservation(probe);
            assertEquals(AiCallOutcome.SUCCESS, probe.terminal().outcome());
            assertFalse("SOURCE_CANCELLED".equals(probe.terminal().completion().evidence().name()),
                    "a clean EOF must not be conflated with a cancellation");
            assertFalse(probe.metricOutcomes().stream().map(Enum::name).anyMatch("CANCELLED"::equals),
                    "a clean EOF must not be reported as cancelled");
        }
    }

    @Test
    void clientAbortInTheMiddleOfTheStreamIsNeverReportedAsSuccess() {
        try (Probe probe = new Probe(Flux.just(FIRST_CHUNK)
                .concatWith(Flux.interval(Duration.ofMillis(20L)).map(index -> FIRST_CHUNK)))) {
            probe.abortMidStream();
            assertNotSuccess(probe);
        }
    }

    @Test
    void writeFailureAfterCommitKeepsTheStrongEvidenceAndIsAnError() {
        Sinks.One<String> upstreamFailure = Sinks.one();
        try (Probe probe = new Probe(Flux.just(FIRST_CHUNK)
                .concatWith(upstreamFailure.asMono()))) {
            probe.consumeToleratingFailure(() -> upstreamFailure.tryEmitError(new IllegalStateException("private upstream text")));
            assertSingleObservation(probe);
            assertEquals(AiCallOutcome.ERROR, probe.terminal().outcome(), "a failed write is not a success");
            assertEquals(AiCallOutcome.ERROR, probe.attempts().get(0).outcome(), "attempt outcome");
            assertEquals("TRANSPORT_FAILURE", probe.attempts().get(0).completion().evidence().name(),
                    "truncation and transport failure evidence must survive the cancellation path");
            assertEquals(1, probe.upstreamCalls(), "a failed write must not start another attempt");
            assertFalse(probe.metricOutcomes().stream().map(Enum::name).anyMatch("SUCCESS"::equals),
                    "a failed write must not increment the success outcome");
        }
    }

    @Test
    void pausedDownstreamResumesWithoutAnUpstreamIdleTimeout() {
        final AiProxyTransportProperties properties = new AiProxyTransportProperties();
        properties.setStreamingIdleTimeout(Duration.ofSeconds(1));
        final int maxEvents = 512;
        final String event = FIRST_CHUNK.replace("hello", "a".repeat(64 * 1024));
        final AtomicInteger sent = new AtomicInteger();
        final AtomicBoolean readerResuming = new AtomicBoolean();
        final Flux<String> stream = Flux.range(0, maxEvents).takeUntil(ignored -> readerResuming.get()).map(index -> event)
                .doOnNext(ignored -> sent.incrementAndGet()).concatWithValues(TERMINAL_CHUNK);
        try (Probe probe = new Probe(stream, null, properties)) {
            long bytesRead = probe.consumeWithPausedDemand(Duration.ofSeconds(2), () -> {
                assertTrue(sent.get() < maxEvents, "the paused reader must backpressure the upstream");
                readerResuming.set(true);
            });
            assertEquals((long) event.length() * sent.get() + TERMINAL_CHUNK.length(), bytesRead);
            assertSingleObservation(probe);
            assertEquals(AiCallOutcome.SUCCESS, probe.terminal().outcome());
        }
    }

    private static void assertNotSuccess(final Probe probe) {
        assertSingleObservation(probe);
        assertNotEquals(AiCallOutcome.SUCCESS, probe.terminal().outcome(), "a broken write is never a success");
        assertNotEquals(AiCallOutcome.SUCCESS, probe.attempts().get(0).outcome(), "attempt outcome");
        assertEquals(1, probe.upstreamCalls(), "a broken write must not start another attempt or fallback");
        assertFalse(probe.metricOutcomes().stream().map(Enum::name).anyMatch("SUCCESS"::equals),
                "a broken write must not increment the success outcome");
    }

    private static void assertInterrupted(final Probe probe) {
        assertSingleObservation(probe);
        AiTerminalEvent terminal = probe.terminal();
        assertNotNull(terminal, "no terminal event recorded");
        assertEquals(AiCallOutcome.CANCELLED, terminal.outcome(), "logical outcome");
        assertEquals("SOURCE_CANCELLED", terminal.completion().evidence().name(),
                "the interrupted stream must keep the cancelled evidence");
        assertEquals("SOURCE_CANCELLED", probe.attempts().get(0).completion().evidence().name(),
                "attempt evidence");
        assertEquals(Integer.valueOf(200), terminal.httpStatus(), "the assigned HTTP status stays a separate fact");
        assertEquals("UNKNOWN", terminal.usage().status().name(), "usage must stay unknown");
        assertEquals(1, probe.attempts().size(), "one event per real attempt");
        assertEquals(AiCallOutcome.CANCELLED, probe.attempts().get(0).outcome(), "attempt outcome");
        assertEquals(1, probe.upstreamCalls(), "cancellation must not start another attempt or fallback");
        assertTrue(probe.awaitUpstreamCancelled(), "the original upstream must be cancelled");
        assertTrue(probe.metricOutcomes().stream().map(Enum::name).anyMatch("CANCELLED"::equals),
                "runtime metrics must observe CANCELLED");
        assertFalse(probe.metricOutcomes().stream().map(Enum::name).anyMatch("SUCCESS"::equals),
                "an interrupted request must not increment the success outcome");
    }

    private static void assertSingleObservation(final Probe probe) {
        probe.awaitTerminal();
        probe.awaitStableEvents();
        assertEquals(1, probe.terminals().size(), "exactly one terminal event");
        assertEquals(1, probe.attempts().size(), "one event per real attempt");
    }

    /**
     * Loopback fixture with a real upstream, a real gateway and a real downstream client.
     */
    private static final class Probe implements AutoCloseable {

        private static final AtomicInteger SEQUENCE = new AtomicInteger();

        private final String selectorId;

        private final AiProxyPluginHandler handler;

        private final AiProxyHandle handle = new AiProxyHandle();

        private final RuleData rule;

        private volatile SelectorData selector;

        private final String path;

        private final DisposableServer upstream;

        private final DisposableServer gateway;

        private final List<AiTerminalEvent> terminals = new CopyOnWriteArrayList<>();

        private final List<AiAttemptEvent> attempts = new CopyOnWriteArrayList<>();

        private final List<AgentRuntimeMetrics.Outcome> metricOutcomes = new CopyOnWriteArrayList<>();

        private final AtomicInteger upstreamCalls = new AtomicInteger();

        private final CountDownLatch upstreamStarted = new CountDownLatch(1);

        private final CountDownLatch upstreamCancelled = new CountDownLatch(1);

        private final CountDownLatch vendorConnectionClosed = new CountDownLatch(1);

        private final CountDownLatch terminalRecorded = new CountDownLatch(1);

        private volatile Disposable client;

        Probe(final Flux<String> upstreamBody) {
            this(upstreamBody, null);
        }

        Probe(final Flux<String> upstreamBody, final AiProxyTransportProperties nativeProperties) {
            this(upstreamBody, nativeProperties, null);
        }

        Probe(final Flux<String> upstreamBody, final AiProxyTransportProperties nativeProperties,
              final AiProxyTransportProperties transportProperties) {
            this(upstreamBody, nativeProperties, transportProperties, null);
        }

        Probe(final Flux<String> upstreamBody, final AiProxyTransportProperties nativeProperties,
              final AiProxyTransportProperties transportProperties, final AiStreamRetirement retirement) {
            this.selectorId = "downstream-disconnect-" + SEQUENCE.incrementAndGet();
            this.rule = new RuleData().setId("chat").setSelectorId(selectorId).setNamespaceId("test").setEnabled(true);
            this.path = Objects.isNull(nativeProperties) ? "/chat" : "/v1/chat/completions";
            this.upstream = HttpServer.create().host("127.0.0.1").port(0)
                    .handle((request, response) -> {
                        upstreamCalls.incrementAndGet();
                        final Mono<Void> write = response.header("Content-Type", "text/event-stream")
                                .sendString(upstreamBody
                                        .doOnSubscribe(ignored -> upstreamStarted.countDown())
                                        .doOnCancel(upstreamCancelled::countDown)).then();
                        return Objects.isNull(nativeProperties) ? write : Mono.when(request.receive().then(), write);
                    })
                    .bindNow();
            final AiCallObserver observer = new AiCallObserver() {
                @Override
                public void record(final AiTerminalEvent event) {
                    terminals.add(event);
                    terminalRecorded.countDown();
                }

                @Override
                public void recordAttempt(final AiAttemptEvent event) {
                    attempts.add(event);
                }
            };
            final AgentRuntimeMetrics metrics = new AgentRuntimeMetrics() {
                @Override
                public void finished(final Traffic traffic, final Outcome outcome, final Reason reason, final long elapsedMillis) {
                    metricOutcomes.add(outcome);
                }
            };
            handle.setProvider("OpenAI");
            handle.setApiKey("fixture-key");
            handle.setStream(true);
            NettyAiProxyTransport transport = new NettyAiProxyTransport(HttpClient.create(),
                    Objects.requireNonNullElseGet(transportProperties, AiProxyTransportProperties::new));
            if (Objects.nonNull(nativeProperties)) {
                handle.setMode("passthrough");
                final HttpClient client = HttpClient.create().disableRetry(true).followRedirect(false).compress(false)
                        .doOnRequest((request, connection) -> connection.channel().closeFuture().addListener(ignored -> vendorConnectionClosed.countDown()));
                transport = new NettyAiProxyTransport(client, nativeProperties);
            }
            AiProxyProtocolFactory protocols = new AiProxyProtocolFactory(List.of(new OpenAiChat()));
            AiProxyProviderFactory providers = new AiProxyProviderFactory(List.of(new OpenAi()));
            this.handler = new AiProxyPluginHandler(providers, protocols, null, retirement);
            publish(upstream.port(), "fixture-model");
            AiProxyEngine engine = AiProxyEngine.builder(protocols, providers, protocolRouteResolver(), transport)
                    .retryProperties(new AiProxyRetryProperties(3, 1, Duration.ZERO))
                    .observer(observer)
                    .build();
            AiProxyPlugin plugin = new AiProxyPlugin(new AiProxyConfigService(handler), engine, handler, observer);
            ReactorHttpHandlerAdapter adapter = new ReactorHttpHandlerAdapter(WebHttpHandlerBuilder.webHandler(exchange -> {
                exchange.getAttributes().put(AgentRuntimeMetrics.KEY, metrics);
                return plugin.doExecute(exchange, ignored -> Mono.empty(), selector, rule);
            }).build());
            final DisposableServer bound;
            try {
                HttpServer server = HttpServer.create().host("127.0.0.1").port(0);
                if (Objects.nonNull(transportProperties)) {
                    server = server.childOption(ChannelOption.SO_SNDBUF, SOCKET_BUFFER_BYTES);
                }
                bound = server.handle(adapter).bindNow();
            } catch (RuntimeException error) {
                this.upstream.disposeNow();
                throw error;
            }
            this.gateway = bound;
        }

        void publish(final int port, final String model) {
            handle.setBaseUrl("http://127.0.0.1:" + port);
            handle.setModel(model);
            SelectorData updated = new SelectorData();
            updated.setId(selectorId);
            updated.setNamespaceId(rule.getNamespaceId());
            updated.setEnabled(true);
            updated.setHandle(GsonUtils.getInstance().toJson(handle));
            handler.handlerSelector(updated);
            selector = updated;
        }

        Flux<String> events() {
            return post(WebClient.create()).bodyToFlux(String.class);
        }

        void disconnectBeforeFirstChunk() {
            this.client = incoming().doOnNext(DataBufferUtils::release).subscribe();
            assertTrue(await(upstreamStarted), "the upstream stream was never subscribed");
            this.client.dispose();
        }

        void disconnectAfterFirstChunk() {
            incoming().doOnNext(DataBufferUtils::release).take(1).then().block(TIMEOUT);
        }

        void consumeFully() {
            incoming().doOnNext(DataBufferUtils::release).then().block(TIMEOUT);
        }

        long consumeWithPausedDemand(final Duration pause, final Runnable checkPressure) {
            AtomicLong bytesRead = new AtomicLong();
            HttpClient httpClient = HttpClient.create().option(ChannelOption.SO_RCVBUF, SOCKET_BUFFER_BYTES);
            WebClient downstream = WebClient.builder().clientConnector(new ReactorClientHttpConnector(httpClient)).build();
            StepVerifier.create(incoming(downstream).map(buffer -> {
                try {
                    return bytesRead.addAndGet(buffer.readableByteCount());
                } finally {
                    DataBufferUtils.release(buffer);
                }
            }), 1)
                    .expectNextMatches(bytes -> bytes > 0)
                    .then(() -> {
                        assertFalse(await(terminalRecorded, pause), () -> "stream terminated during the downstream pause: " + terminal());
                        checkPressure.run();
                    })
                    .thenRequest(Long.MAX_VALUE)
                    .thenConsumeWhile(bytes -> true)
                    .expectComplete()
                    .verify(TIMEOUT);
            return bytesRead.get();
        }

        void consumeToleratingFailure(final Runnable afterFirstChunk) {
            final AtomicBoolean received = new AtomicBoolean();
            incoming().doOnNext(buffer -> {
                DataBufferUtils.release(buffer);
                if (received.compareAndSet(false, true)) {
                    afterFirstChunk.run();
                }
            }).onErrorResume(ignored -> Flux.empty()).then().block(TIMEOUT);
            assertTrue(received.get(), "the client must receive part of the response before the upstream fails");
        }

        void abortMidStream() {
            try (Socket socket = new Socket()) {
                socket.connect(new InetSocketAddress("127.0.0.1", this.gateway.port()), (int) TIMEOUT.toMillis());
                byte[] request = ("POST /chat HTTP/1.1\r\nHost: 127.0.0.1\r\nContent-Type: application/json\r\n"
                        + "Content-Length: " + REQUEST_BODY.length() + "\r\n\r\n" + REQUEST_BODY)
                        .getBytes(StandardCharsets.US_ASCII);
                socket.getOutputStream().write(request);
                socket.getOutputStream().flush();
                byte[] head = new byte[64];
                InputStream input = socket.getInputStream();
                assertTrue(input.read(head) > 0, "the response was never started");
                assertTrue(await(this.upstreamStarted), "the upstream stream was never subscribed");
                socket.setSoLinger(true, 0);
            } catch (IOException error) {
                throw new IllegalStateException("could not abort the downstream connection", error);
            }
        }

        private Flux<DataBuffer> incoming() {
            return incoming(WebClient.create());
        }

        private Flux<DataBuffer> incoming(final WebClient downstream) {
            return post(downstream).bodyToFlux(DataBuffer.class);
        }

        private WebClient.ResponseSpec post(final WebClient downstream) {
            return downstream.post().uri("http://127.0.0.1:" + gateway.port() + path)
                    .header("Content-Type", "application/json")
                    .bodyValue(REQUEST_BODY)
                    .retrieve();
        }

        int statusForChunkedUpload() {
            return WebClient.create().post().uri("http://127.0.0.1:" + gateway.port() + path)
                    .body(Flux.just("ab", "cd"), String.class)
                    .exchangeToMono(response -> Mono.just(response.statusCode().value())).block(TIMEOUT);
        }

        void awaitTerminal() {
            assertTrue(await(terminalRecorded), "no terminal observation was recorded");
        }

        boolean awaitUpstreamCancelled() {
            return await(upstreamCancelled);
        }

        void awaitStableEvents() {
            final long deadline = System.nanoTime() + TIMEOUT.toNanos();
            int previous = -1;
            int stable = 0;
            while (System.nanoTime() < deadline) {
                final int current = this.terminals.size() + this.attempts.size();
                stable = current == previous ? stable + 1 : 0;
                previous = current;
                if (stable >= STABLE_POLLS) {
                    return;
                }
                try {
                    Thread.sleep(POLL_MILLIS);
                } catch (InterruptedException error) {
                    Thread.currentThread().interrupt();
                    throw new IllegalStateException("interrupted while waiting for quiescence", error);
                }
            }
            throw new IllegalStateException("the observation did not settle within " + TIMEOUT);
        }

        private static boolean await(final CountDownLatch latch) {
            return await(latch, TIMEOUT);
        }

        private static boolean await(final CountDownLatch latch, final Duration timeout) {
            try {
                return latch.await(timeout.toMillis(), TimeUnit.MILLISECONDS);
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
                return false;
            }
        }

        int upstreamCalls() {
            return upstreamCalls.get();
        }

        AiTerminalEvent terminal() {
            return terminals.isEmpty() ? null : terminals.get(0);
        }

        List<AiTerminalEvent> terminals() {
            return terminals;
        }

        List<AiAttemptEvent> attempts() {
            return attempts;
        }

        List<AgentRuntimeMetrics.Outcome> metricOutcomes() {
            return metricOutcomes;
        }

        @Override
        public void close() {
            if (Objects.nonNull(this.client)) {
                this.client.dispose();
            }
            gateway.disposeNow();
            upstream.disposeNow();
        }
    }
}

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

import org.apache.shenyu.common.audit.AgentInvocationAuditBridge;
import org.apache.shenyu.common.audit.AgentInvocationAuditEvent;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.PreparedAiRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.ShenyuAiRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProviderCapabilities;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProvider;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAiCompatible;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAiProviderOptions;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransportProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiTransportException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.WebClientAiProxyTransport;
import org.junit.jupiter.api.Test;
import org.springframework.core.io.buffer.DefaultDataBufferFactory;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.web.reactive.function.client.ClientResponse;
import org.springframework.web.reactive.function.client.WebClient;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicInteger;

import static org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyTestUtils.protocolRouteResolver;
import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Regression coverage for a request the transport refuses before any
 * upstream attempt starts, and for the contrast case that really did reach the upstream.
 */
class AiProxyLocalRefusalTest {

    private static final String BODY = "{\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}]}";

    private static final Duration VERIFY_TIMEOUT = Duration.ofSeconds(10);

    private static final String NON_HTTP_PROVIDER = "NonHttp";

    private static final String POST = "POST";

    private static final String EMPTY_BODY = "{}";

    private static final int ALLOWED_RETRIES = 3;

    @Test
    void oversizedRequestIsRefusedBeforeAnyUpstreamAttemptAndKeepsTheCountAbsent() {
        final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        final AtomicInteger upstreamCalls = new AtomicInteger();
        final WebClient webClient = WebClient.builder().exchangeFunction(request -> {
            upstreamCalls.incrementAndGet();
            return Mono.just(okResponse());
        }).build();
        final AiProxyTransportProperties properties = new AiProxyTransportProperties();
        properties.setMaxRequestBytes(1);

        StepVerifier.create(exchange(webClient, properties, audits,
                        List.of(new OpenAi(), new OpenAiCompatible("DeepSeek")), "OpenAI"))
                .expectError().verify(Duration.ofSeconds(10));

        assertEquals(0, upstreamCalls.get(), "the upstream must not be contacted");
        assertNoAttemptStarted(audits);
    }

    @Test
    void aRequestThatReachedTheUpstreamProducesExactlyOneAttempt() {
        final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        final AtomicInteger upstreamCalls = new AtomicInteger();
        final WebClient webClient = WebClient.builder().exchangeFunction(request -> {
            upstreamCalls.incrementAndGet();
            return Mono.just(okResponse());
        }).build();
        final AiProxyTransportProperties properties = new AiProxyTransportProperties();
        properties.setMaxRequestBytes(65536);

        StepVerifier.create(exchange(webClient, properties, audits,
                        List.of(new OpenAi(), new OpenAiCompatible("DeepSeek")), "OpenAI"))
                .verifyComplete();

        assertEquals(1, upstreamCalls.get(), "the upstream must be contacted");
        // A request that reached the upstream is the contrast case of a refusal: it produced
        // exactly one attempt, and that attempt is the first one.
        final AgentInvocationAuditEvent attempt = singleAttempt(audits);
        assertEquals(Optional.of(1), attempt.getAttempt(), "the only attempt is the first one");
        assertEquals("SUCCESS", attempt.getOutcome(), "the only attempt reached the upstream successfully");
        logicalRecord(audits);
    }

    @Test
    void aRequestWithoutAnHttpMethodNeverBecomesAnAttempt() {
        final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        final AtomicInteger upstreamCalls = new AtomicInteger();
        final WebClient webClient = WebClient.builder().exchangeFunction(request -> {
            upstreamCalls.incrementAndGet();
            return Mono.just(okResponse());
        }).build();
        final AiProxyTransportProperties properties = new AiProxyTransportProperties();

        StepVerifier.create(exchange(webClient, properties, audits,
                        List.of(new MethodlessProvider(), new OpenAiCompatible("DeepSeek")), "Methodless"))
                .expectError().verify(Duration.ofSeconds(10));

        assertEquals(0, upstreamCalls.get(), "the upstream must not be contacted");
        assertNoAttemptStarted(audits);
    }

    @Test
    void aRequestWithoutHeadersIsSentBecauseHeadersAreOptional() {
        // Headers are optional, so a provider that sets none still produces a request the
        // transport can send. The request reaches the upstream and is a real attempt.
        final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        final AtomicInteger upstreamCalls = new AtomicInteger();
        final WebClient webClient = WebClient.builder().exchangeFunction(request -> {
            upstreamCalls.incrementAndGet();
            return Mono.just(okResponse());
        }).build();
        final AiProxyTransportProperties properties = new AiProxyTransportProperties();

        StepVerifier.create(exchange(webClient, properties, audits,
                        List.of(new HeaderlessProvider(), new OpenAiCompatible("DeepSeek")), "Headerless"))
                .verifyComplete();

        assertEquals(1, upstreamCalls.get(), "the upstream must be contacted");
        // The request was sent, so it is an attempt, exactly like a request with headers.
        final AgentInvocationAuditEvent attempt = singleAttempt(audits);
        assertEquals(Optional.of(1), attempt.getAttempt(), "the only attempt is the first one");
        assertEquals("SUCCESS", attempt.getOutcome(), "the only attempt reached the upstream successfully");
        logicalRecord(audits);
    }

    @Test
    void aRequestWithANonHttpDestinationNeverBecomesAnAttempt() {
        final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        final AtomicInteger upstreamCalls = new AtomicInteger();
        final WebClient webClient = WebClient.builder().exchangeFunction(request -> {
            upstreamCalls.incrementAndGet();
            return Mono.just(okResponse());
        }).build();
        final AiProxyTransportProperties properties = new AiProxyTransportProperties();

        StepVerifier.create(exchange(webClient, properties, audits,
                        List.of(new NonHttpProvider(), new OpenAiCompatible("DeepSeek")), NON_HTTP_PROVIDER))
                .expectError().verify(VERIFY_TIMEOUT);

        assertEquals(0, upstreamCalls.get(), "the upstream must not be contacted");
        assertNoAttemptStarted(audits);
    }

    @Test
    void aRequestWithADestinationPortOutOfRangeNeverBecomesAnAttempt() {
        // The port is knowable locally, so the refusal happens before the attempt is
        // registered and no attempt record is produced.
        final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        final AtomicInteger upstreamCalls = new AtomicInteger();
        final WebClient webClient = WebClient.builder().exchangeFunction(request -> {
            upstreamCalls.incrementAndGet();
            return Mono.just(okResponse());
        }).build();
        final AiProxyTransportProperties properties = new AiProxyTransportProperties();

        StepVerifier.create(exchange(webClient, properties, audits,
                        List.of(new OutOfRangePortProvider(), new OpenAiCompatible("DeepSeek")), "OutOfRangePort"))
                .expectError().verify(VERIFY_TIMEOUT);

        assertEquals(0, upstreamCalls.get(), "the upstream must not be contacted");
        assertNoAttemptStarted(audits);
    }

    @Test
    void aLocalRefusalIsNotRetried() {
        // The gateway allows three retries. A refusal the transport makes before contacting
        // the upstream is not a transport failure, so the retry policy never sees it and the
        // request is not sent again.
        final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        final AtomicInteger upstreamCalls = new AtomicInteger();
        final WebClient webClient = WebClient.builder().exchangeFunction(request -> {
            upstreamCalls.incrementAndGet();
            return Mono.just(okResponse());
        }).build();
        final AiProxyTransportProperties properties = new AiProxyTransportProperties();

        StepVerifier.create(exchange(webClient, properties, audits,
                        List.of(new NonHttpProvider(), new OpenAiCompatible("DeepSeek")), NON_HTTP_PROVIDER))
                .expectError().verify(VERIFY_TIMEOUT);

        assertEquals(0, upstreamCalls.get(), "a refused request is never sent again");
        assertNoAttemptStarted(audits);
    }

    @Test
    void aLocalRefusalCreatesNoSpan() {
        // The span describes one upstream attempt. A request the transport refuses before the
        // attempt is registered never reached the upstream, so it must not leave a span
        // behind either: a span that reports a refused request as an upstream call would
        // show an upstream request the gateway never made.
        //
        // The tracer is asked for a span before the attempt starts, so counting the requests
        // for a span is the direct observation. A refused request that asked for a span would
        // be counted here even though no attempt record exists.
        final AtomicInteger precheckCalls = new AtomicInteger();
        final AtomicInteger upstreamCalls = new AtomicInteger();
        final AtomicInteger spans = new AtomicInteger();
        final AiProxyTransport transport = refusingTransport(precheckCalls, upstreamCalls);
        final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        final AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                        new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"))),
                        protocolRouteResolver(), transport)
                .retryProperties(new AiProxyRetryProperties(ALLOWED_RETRIES, 1, Duration.ZERO))
                .tracer((identity, parentContext) -> {
                    spans.incrementAndGet();
                    return (outcome, httpStatus) -> {
                    };
                })
                .observer(AgentInvocationAuditBridge.ai(null, audits::add))
                .build();

        StepVerifier.create(engine.execute(BODY, config("OpenAI"), Optional.empty(), response -> response.getBody().then()))
                .expectError().verify(VERIFY_TIMEOUT);

        assertEquals(1, precheckCalls.get(), "the transport refuses the request once");
        assertEquals(0, upstreamCalls.get(), "the upstream must not be contacted");
        assertEquals(0, spans.get(), "a request that never reached the upstream must not create a span");
        assertNoAttemptStarted(audits);
    }

    @Test
    void aRefusalIsCheckedOnceBecauseItNeverReachesTheRetryPolicy() {
        // Zero upstream requests do not prove that a request was not retried: a retry would
        // ask the transport again, and the transport would refuse again without sending
        // anything. The number of precheck calls is therefore counted directly.
        //
        // The refusal carries a transport failure kind the retry policy would replay, so a
        // refusal that reached the retry classification would be asked again. A refusal the
        // transport makes before the attempt is registered bypasses that classification, so
        // the precheck runs exactly once.
        final AtomicInteger precheckCalls = new AtomicInteger();
        final AtomicInteger upstreamCalls = new AtomicInteger();
        final AiProxyTransport transport = refusingTransport(precheckCalls, upstreamCalls);
        final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        final AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                        new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"))),
                        protocolRouteResolver(), transport)
                .retryProperties(new AiProxyRetryProperties(ALLOWED_RETRIES, 1, Duration.ZERO))
                .observer(AgentInvocationAuditBridge.ai(null, audits::add))
                .build();

        StepVerifier.create(engine.execute(BODY, config("OpenAI"), Optional.empty(), response -> response.getBody().then()))
                .expectError().verify(VERIFY_TIMEOUT);

        assertEquals(1, precheckCalls.get(),
                "a refusal before the attempt is registered bypasses the retry classification");
        assertEquals(0, upstreamCalls.get(), "the upstream must not be contacted");
        assertNoAttemptStarted(audits);
    }

    @Test
    void aLocalRefusalDoesNotReachAConfiguredFallback() {
        // The transport refuses the request before the attempt is registered. A fallback
        // is configured and would answer normally, but the refusal happens before the
        // attempt exists, so the fallback decision is never reached and the fallback
        // target is never contacted.
        final AtomicInteger precheckCalls = new AtomicInteger();
        final AtomicInteger upstreamCalls = new AtomicInteger();
        final AiProxyTransport transport = refusingTransport(precheckCalls, upstreamCalls);
        final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        final AiCommonConfig fallback = new AiCommonConfig();
        fallback.setProvider("OpenAI");
        fallback.setBaseUrl("https://fallback.example");
        fallback.setApiKey("fallback-key");
        fallback.setModel("fallback-model");

        StepVerifier.create(exchangeWithFallback(transport, audits, "OpenAI", fallback))
                .expectError().verify(VERIFY_TIMEOUT);

        assertEquals(1, precheckCalls.get(), "the transport refuses the request once");
        assertEquals(0, upstreamCalls.get(),
                "a locally refused request never reaches the upstream, and the fallback is never used either");
        assertNoAttemptStarted(audits);
    }


    /**
     * A transport that refuses every request with a failure kind the retry policy replays.
     *
     * @param precheckCalls counter of the precheck calls
     * @param upstreamCalls counter of the upstream calls
     * @return the refusing transport
     */
    private AiProxyTransport refusingTransport(final AtomicInteger precheckCalls, final AtomicInteger upstreamCalls) {
        return new AiProxyTransport() {
            @Override
            public Mono<AiUpstreamResponse> execute(final AiUpstreamRequest request) {
                upstreamCalls.incrementAndGet();
                return Mono.just(new AiUpstreamResponse(HttpStatus.OK.value(), Map.of(),
                        Flux.just(EMPTY_BODY.getBytes(StandardCharsets.UTF_8))));
            }

            @Override
            public void precheck(final AiUpstreamRequest request) {
                precheckCalls.incrementAndGet();
                throw new AiTransportException(AiTransportException.Kind.CONNECT_TIMEOUT,
                        "AI upstream request must declare a reachable destination", null);
            }
        };
    }

    private void assertNoAttemptStarted(final List<AgentInvocationAuditEvent> audits) {
        // The logical audit record is delivered after the call settles, so wait for it.
        logicalRecord(audits);
        assertTrue(audits.stream().noneMatch(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.ATTEMPT),
                "a request that never reached the upstream must not produce an attempt record");
    }

    private AgentInvocationAuditEvent singleAttempt(final List<AgentInvocationAuditEvent> audits) {
        // The logical audit record is delivered after the call settles, so wait for it.
        logicalRecord(audits);
        final List<AgentInvocationAuditEvent> attempts = audits.stream()
                .filter(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.ATTEMPT)
                .toList();
        assertEquals(1, attempts.size(), "exactly one attempt record is expected, but was: " + attempts);
        return attempts.get(0);
    }

    private AgentInvocationAuditEvent logicalRecord(final List<AgentInvocationAuditEvent> audits) {
        await().atMost(Duration.ofSeconds(5)).until(() -> audits.stream()
                .anyMatch(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.LOGICAL));
        return audits.stream()
                .filter(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.LOGICAL)
                .findFirst().orElseThrow();
    }

    private Mono<Void> exchangeWithFallback(final AiProxyTransport transport,
                                            final List<AgentInvocationAuditEvent> audits,
                                            final String provider, final AiCommonConfig fallback) {
        final AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                        new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"))),
                        protocolRouteResolver(), transport)
                .retryProperties(new AiProxyRetryProperties(ALLOWED_RETRIES, 1, Duration.ZERO))
                .observer(AgentInvocationAuditBridge.ai(null, audits::add))
                .build();
        return engine.execute(BODY, config(provider), Optional.of(fallback), response -> response.getBody().then());
    }


    private Mono<Void> exchange(final WebClient webClient, final AiProxyTransportProperties properties,
                                final List<AgentInvocationAuditEvent> audits, final List<AiProxyProvider> providers,
                                final String provider) {
        final AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                        new AiProxyProviderFactory(providers),
                        protocolRouteResolver(), new WebClientAiProxyTransport(webClient, properties, null))
                .retryProperties(new AiProxyRetryProperties(ALLOWED_RETRIES, 1, Duration.ZERO))
                .observer(AgentInvocationAuditBridge.ai(null, audits::add))
                .build();
        return engine.execute(BODY, config(provider), Optional.empty(), response -> response.getBody().then());
    }

    private static ClientResponse okResponse() {
        return ClientResponse.create(HttpStatus.OK)
                .header(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_JSON_VALUE)
                .body(Flux.just(DefaultDataBufferFactory.sharedInstance
                        .wrap(EMPTY_BODY.getBytes(StandardCharsets.UTF_8))))
                .build();
    }

    private AiCommonConfig config(final String provider) {
        final AiCommonConfig config = new AiCommonConfig();
        config.setProvider(provider);
        config.setBaseUrl("https://main.example");
        config.setApiKey("main-key");
        config.setModel("main");
        config.setStream(false);
        return config;
    }

    /**
     * A provider that builds an upstream request without an HTTP method, which the transport
     * cannot send.
     */
    private static final class MethodlessProvider implements AiProxyProvider {

        private final AiProviderCapabilities capabilities = OpenAiProviderOptions.openAi().capabilities();

        @Override
        public String name() {
            return "Methodless";
        }

        @Override
        public AiProviderCapabilities capabilities() {
            return capabilities;
        }

        @Override
        public PreparedAiRequest prepareRequest(final ShenyuAiRequest request, final AiCommonConfig config) {
            final AiUpstreamRequest upstream = new AiUpstreamRequest();
            upstream.setUri(java.net.URI.create("https://main.example/v1/chat/completions"));
            upstream.setBody(EMPTY_BODY.getBytes(StandardCharsets.UTF_8));
            return PreparedAiRequest.identity(upstream);
        }
    }

    /**
     * A provider that builds a sendable upstream request without any header, which is
     * legitimate and must reach the upstream.
     */
    private static final class HeaderlessProvider implements AiProxyProvider {

        private final AiProviderCapabilities capabilities = OpenAiProviderOptions.openAi().capabilities();

        @Override
        public String name() {
            return "Headerless";
        }

        @Override
        public AiProviderCapabilities capabilities() {
            return capabilities;
        }

        @Override
        public PreparedAiRequest prepareRequest(final ShenyuAiRequest request, final AiCommonConfig config) {
            final AiUpstreamRequest upstream = new AiUpstreamRequest();
            upstream.setMethod(POST);
            upstream.setUri(java.net.URI.create("https://main.example/v1/chat/completions"));
            upstream.setBody(EMPTY_BODY.getBytes(StandardCharsets.UTF_8));
            return PreparedAiRequest.identity(upstream);
        }
    }

    /**
     * A provider that builds an upstream request for a destination the transport does not
     * speak, which the transport cannot send.
     */
    private static final class NonHttpProvider implements AiProxyProvider {

        private final AiProviderCapabilities capabilities = OpenAiProviderOptions.openAi().capabilities();

        @Override
        public String name() {
            return NON_HTTP_PROVIDER;
        }

        @Override
        public AiProviderCapabilities capabilities() {
            return capabilities;
        }

        @Override
        public PreparedAiRequest prepareRequest(final ShenyuAiRequest request, final AiCommonConfig config) {
            final AiUpstreamRequest upstream = new AiUpstreamRequest();
            upstream.setMethod(POST);
            upstream.setUri(java.net.URI.create("ftp://main.example/v1/chat/completions"));
            upstream.setBody(EMPTY_BODY.getBytes(StandardCharsets.UTF_8));
            return PreparedAiRequest.identity(upstream);
        }
    }

    /**
     * A provider that builds an upstream request for a destination whose port is above the
     * highest port, which the transport cannot send.
     */
    private static final class OutOfRangePortProvider implements AiProxyProvider {

        private final AiProviderCapabilities capabilities = OpenAiProviderOptions.openAi().capabilities();

        @Override
        public String name() {
            return "OutOfRangePort";
        }

        @Override
        public AiProviderCapabilities capabilities() {
            return capabilities;
        }

        @Override
        public PreparedAiRequest prepareRequest(final ShenyuAiRequest request, final AiCommonConfig config) {
            final AiUpstreamRequest upstream = new AiUpstreamRequest();
            upstream.setMethod(POST);
            upstream.setUri(java.net.URI.create("https://main.example:65536/v1/chat/completions"));
            upstream.setBody(EMPTY_BODY.getBytes(StandardCharsets.UTF_8));
            return PreparedAiRequest.identity(upstream);
        }
    }
}

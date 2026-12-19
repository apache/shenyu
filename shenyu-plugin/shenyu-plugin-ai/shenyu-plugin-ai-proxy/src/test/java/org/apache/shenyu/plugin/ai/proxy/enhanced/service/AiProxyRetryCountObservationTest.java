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
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProvider;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAiCompatible;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransportProperties;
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
import java.util.Optional;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicInteger;

import static org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyTestUtils.protocolRouteResolver;
import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Regression coverage for the retry count of a logical request.
 *
 * <p>The count distinguishes three states, and each one has its own meaning. A request
 * that never registered an attempt has no observed count, so the field stays absent. A
 * request that registered an attempt and never retried reports a real zero. A request
 * that registered retries reports how many of them started.</p>
 *
 * <p>An attempt is registered when the gateway hands the prepared request to the
 * transport, so a request that fails before that point leaves no attempt behind and
 * therefore no observed count. A request that fails after that point has an attempt,
 * and the count is observed.</p>
 */
class AiProxyRetryCountObservationTest {

    private static final String BODY = "{\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}]}";

    private static final Duration VERIFY_TIMEOUT = Duration.ofSeconds(10);

    private static final String EMPTY_BODY = "{}";

    private static final int ALLOWED_RETRIES = 3;

    @Test
    void aRequestRefusedBeforeTheAttemptIsRegisteredKeepsTheCountAbsent() {
        // A body that is not valid JSON is refused while the request is planned, before the
        // gateway hands it to the transport. No attempt is registered, so the count was
        // never observed and the field stays absent rather than becoming a zero.
        final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        final AtomicInteger upstreamCalls = new AtomicInteger();
        final WebClient webClient = WebClient.builder().exchangeFunction(request -> {
            upstreamCalls.incrementAndGet();
            return Mono.just(okResponse());
        }).build();

        StepVerifier.create(exchange(webClient, new AiProxyTransportProperties(), audits, "OpenAI", "not json"))
                .expectError().verify(VERIFY_TIMEOUT);

        assertEquals(0, upstreamCalls.get(), "the upstream must not be contacted");
        assertNoAttemptStarted(audits);
    }

    @Test
    void aRequestThatReachedTheUpstreamWithoutRetryingReportsZero() {
        final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        final AtomicInteger upstreamCalls = new AtomicInteger();
        final WebClient webClient = WebClient.builder().exchangeFunction(request -> {
            upstreamCalls.incrementAndGet();
            return Mono.just(okResponse());
        }).build();
        final AiProxyTransportProperties properties = new AiProxyTransportProperties();
        properties.setMaxRequestBytes(65536);

        StepVerifier.create(exchange(webClient, properties, audits, "OpenAI", BODY))
                .verifyComplete();

        assertEquals(1, upstreamCalls.get(), "the upstream must be contacted");
        final AgentInvocationAuditEvent logical = logicalRecord(audits);
        assertEquals(Optional.of(0), logical.getRetryCount(),
                "a request that reached the upstream reports a real zero");
    }

    @Test
    void aRequestRefusedAfterTheAttemptIsRegisteredReportsZero() {
        // The connection to the upstream fails once the transport sends the request, which
        // happens after the gateway registered the attempt. The attempt exists, so the
        // count was observed and is a real zero rather than an absence. The upstream is
        // never reached, but that does not make the count unobserved.
        final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        final AtomicInteger upstreamCalls = new AtomicInteger();
        final WebClient webClient = WebClient.builder().exchangeFunction(request -> {
            upstreamCalls.incrementAndGet();
            return Mono.error(new IllegalStateException("the upstream connection failed"));
        }).build();
        final AiProxyTransportProperties properties = new AiProxyTransportProperties();

        StepVerifier.create(exchange(webClient, properties, audits, "OpenAI", BODY))
                .expectError().verify(VERIFY_TIMEOUT);

        assertEquals(1, upstreamCalls.get(), "the upstream must be contacted");
        assertTrue(audits.stream().anyMatch(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.ATTEMPT),
                "a failure after the transport took the request leaves an attempt behind");
        final AgentInvocationAuditEvent logical = logicalRecord(audits);
        assertEquals(Optional.of(0), logical.getRetryCount(),
                "a registered attempt makes the count a real zero rather than an absence");
    }

    private void assertNoAttemptStarted(final List<AgentInvocationAuditEvent> audits) {
        // The logical audit record is delivered after the call settles, so wait for it.
        final AgentInvocationAuditEvent logical = logicalRecord(audits);
        assertTrue(audits.stream().noneMatch(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.ATTEMPT),
                "a request refused before the attempt is registered must not produce an attempt record");
        assertEquals(Optional.empty(), logical.getRetryCount(),
                "a request refused before any attempt keeps the retry count absent");
    }

    private AgentInvocationAuditEvent logicalRecord(final List<AgentInvocationAuditEvent> audits) {
        await().atMost(Duration.ofSeconds(5)).until(() -> audits.stream()
                .anyMatch(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.LOGICAL));
        return audits.stream()
                .filter(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.LOGICAL)
                .findFirst().orElseThrow();
    }

    private Mono<Void> exchange(final WebClient webClient, final AiProxyTransportProperties properties,
                                final List<AgentInvocationAuditEvent> audits, final String provider,
                                final String body) {
        final List<AiProxyProvider> providers = List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"));
        final AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                        new AiProxyProviderFactory(providers),
                        protocolRouteResolver(), new WebClientAiProxyTransport(webClient, properties, null))
                .retryProperties(new AiProxyRetryProperties(ALLOWED_RETRIES, 1, Duration.ZERO))
                .observer(AgentInvocationAuditBridge.ai(null, audits::add))
                .build();
        return engine.execute(body, config(provider), Optional.empty(), response -> response.getBody().then());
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
}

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

/**
 * Regression coverage for the retry count of a request the transport refuses before any
 * upstream attempt starts, and for the contrast case that really did reach the upstream.
 */
class AiProxyRetryCountRefusalTest {

    private static final String BODY = "{\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}]}";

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

        StepVerifier.create(engine(webClient, properties, audits)
                .execute(BODY, config(), Optional.empty(), response -> response.getBody().then()))
                .expectError().verify(Duration.ofSeconds(10));

        assertEquals(0, upstreamCalls.get(), "the upstream must not be contacted");
        final AgentInvocationAuditEvent logical = logicalRecord(audits);
        assertEquals(Optional.empty(), logical.getRetryCount(),
                "a request refused before any attempt keeps the retry count absent");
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

        StepVerifier.create(engine(webClient, properties, audits)
                .execute(BODY, config(), Optional.empty(), response -> response.getBody().then()))
                .verifyComplete();

        assertEquals(1, upstreamCalls.get(), "the upstream must be contacted");
        final AgentInvocationAuditEvent logical = logicalRecord(audits);
        assertEquals(Optional.of(0), logical.getRetryCount(),
                "a request that reached the upstream reports a real zero");
    }

    private AiProxyEngine engine(final WebClient webClient, final AiProxyTransportProperties properties,
                                 final List<AgentInvocationAuditEvent> audits) {
        return AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                        new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"))),
                        protocolRouteResolver(), new WebClientAiProxyTransport(webClient, properties, null))
                .retryProperties(new AiProxyRetryProperties(3, 1, Duration.ZERO))
                .observer(AgentInvocationAuditBridge.ai(null, audits::add))
                .build();
    }

    private AgentInvocationAuditEvent logicalRecord(final List<AgentInvocationAuditEvent> audits) {
        // The logical audit record is delivered after the call settles, so wait for it.
        await().atMost(Duration.ofSeconds(5)).until(() -> audits.stream()
                .anyMatch(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.LOGICAL));
        return audits.stream()
                .filter(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.LOGICAL)
                .findFirst().orElseThrow();
    }

    private static ClientResponse okResponse() {
        return ClientResponse.create(HttpStatus.OK)
                .header(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_JSON_VALUE)
                .body(Flux.just(DefaultDataBufferFactory.sharedInstance
                        .wrap("{}".getBytes(StandardCharsets.UTF_8))))
                .build();
    }

    private AiCommonConfig config() {
        final AiCommonConfig config = new AiCommonConfig();
        config.setProvider("OpenAI");
        config.setBaseUrl("https://main.example");
        config.setApiKey("main-key");
        config.setModel("main");
        config.setStream(false);
        return config;
    }
}

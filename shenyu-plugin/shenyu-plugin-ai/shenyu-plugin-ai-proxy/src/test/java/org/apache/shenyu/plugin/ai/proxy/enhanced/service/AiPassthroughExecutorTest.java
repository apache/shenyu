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

import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiCallOutcome;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.common.metrics.AiUsage;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiRetrySettings;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.junit.jupiter.api.Test;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DefaultDataBufferFactory;
import org.springframework.http.HttpHeaders;
import org.springframework.http.MediaType;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiPassthroughExecutor}.
 */
class AiPassthroughExecutorTest {

    private static final AiUpstreamRequest REQUEST = upstreamRequest();

    private static AiUpstreamRequest upstreamRequest() {
        AiUpstreamRequest request = new AiUpstreamRequest();
        request.setUri(URI.create("https://api.openai.com/v1/chat/completions"));
        request.setMethod("POST");
        request.setHeaders(Map.of());
        request.setBody(new byte[0]);
        return request;
    }

    @Test
    void testReplaysEligibleRateLimitedUploadAndExtractsUsageOnSuccess() {
        List<AiAttemptEvent> attempts = new ArrayList<>();
        List<String> uploadedPayloads = new ArrayList<>();
        List<String> writtenBodies = new ArrayList<>();
        AtomicInteger calls = new AtomicInteger();

        AiProxyRetryProperties retryProps = new AiProxyRetryProperties(
                1, 1, Duration.ZERO, Duration.ofMillis(10), 0d, Duration.ofSeconds(5), Duration.ofSeconds(5));
        AiProxyTransport transport = new AiProxyTransport() {
            @Override
            public Mono<AiUpstreamResponse> execute(final AiUpstreamRequest request) {
                return Mono.error(new UnsupportedOperationException());
            }

            @Override
            public Mono<AiUpstreamResponse> prepareStreaming(final AiUpstreamRequest request, final Flux<DataBuffer> body) {
                return body.map(buf -> buf.toString(StandardCharsets.UTF_8))
                        .reduce("", String::concat)
                        .map(payload -> {
                            uploadedPayloads.add(payload);
                            if (calls.incrementAndGet() == 1) {
                                return new AiUpstreamResponse(429, Map.of("Retry-After", List.of("0")),
                                        Flux.just("{\"error\":\"rate_limited\"}".getBytes(StandardCharsets.UTF_8)));
                            }
                            return new AiUpstreamResponse(200,
                                    Map.of(HttpHeaders.CONTENT_TYPE, List.of(MediaType.APPLICATION_JSON_VALUE)),
                                    Flux.just("{\"usage\":{\"prompt_tokens\":3,\"completion_tokens\":4,\"total_tokens\":7}}"
                                            .getBytes(StandardCharsets.UTF_8)));
                        });
            }
        };

        AiPassthroughExecutor executor = new AiPassthroughExecutor(
                transport, retryProps, new AiRetrySettings(retryProps));
        AiRequestObservation observation = observation(attempts);

        StepVerifier.create(executor.forwardNative(
                REQUEST,
                Flux.just(buffer("{\"messages\":[]}")),
                OpenAiChat.NAME,
                observation,
                response -> response.getBody()
                        .map(bytes -> new String(bytes, StandardCharsets.UTF_8))
                        .doOnNext(writtenBodies::add)
                        .then()))
                .verifyComplete();

        assertEquals(List.of("{\"messages\":[]}", "{\"messages\":[]}"), uploadedPayloads);
        assertEquals(1, writtenBodies.size());
        assertEquals(2, attempts.size());
        assertEquals(AiAttemptEvent.Kind.PRIMARY, attempts.get(0).kind());
        assertEquals(AiCallOutcome.RATE_LIMITED, attempts.get(0).outcome());
        assertEquals(AiAttemptEvent.Kind.RETRY, attempts.get(1).kind());
        assertEquals(AiCallOutcome.SUCCESS, attempts.get(1).outcome());
        assertEquals(Long.valueOf(7L), attempts.get(1).usage().totalTokens());
    }

    @Test
    void testUnknownProtocolAndUnacceptableRetryAfterForwardWithoutReplay() {
        List<AiAttemptEvent> attempts = new ArrayList<>();
        List<Integer> writtenStatuses = new ArrayList<>();
        AiProxyRetryProperties retryProps = new AiProxyRetryProperties(
                1, 1, Duration.ZERO, Duration.ofMillis(10), 0d, Duration.ofSeconds(1), Duration.ofSeconds(5));

        AiProxyTransport sseTransport = new AiProxyTransport() {
            @Override
            public Mono<AiUpstreamResponse> execute(final AiUpstreamRequest request) {
                return Mono.error(new UnsupportedOperationException());
            }

            @Override
            public Mono<AiUpstreamResponse> prepareStreaming(final AiUpstreamRequest request, final Flux<DataBuffer> body) {
                return body.then(Mono.just(new AiUpstreamResponse(200,
                        Map.of(HttpHeaders.CONTENT_TYPE, List.of("text/event-stream; charset=utf-8")),
                        Flux.just("data: {}\n\n".getBytes(StandardCharsets.UTF_8)))));
            }
        };
        AiPassthroughExecutor executor = new AiPassthroughExecutor(
                sseTransport, retryProps, new AiRetrySettings(retryProps));

        StepVerifier.create(executor.forwardNative(REQUEST, Flux.just(buffer("raw")), "unknown",
                observation(attempts), response -> {
                    writtenStatuses.add(response.getStatusCode());
                    return response.getBody().then();
                })).verifyComplete();

        assertEquals(List.of(200), writtenStatuses);
        assertEquals(1, attempts.size());
        assertTrue(attempts.get(0).streaming());
        assertNull(attempts.get(0).route().targetProtocol());
        assertEquals(AiUsage.Status.UNSUPPORTED, attempts.get(0).usage().status());

        List<AiAttemptEvent> blockedAttempts = new ArrayList<>();
        AiProxyTransport rateLimitedTransport = new AiProxyTransport() {
            @Override
            public Mono<AiUpstreamResponse> execute(final AiUpstreamRequest request) {
                return Mono.error(new UnsupportedOperationException());
            }

            @Override
            public Mono<AiUpstreamResponse> prepareStreaming(final AiUpstreamRequest request, final Flux<DataBuffer> body) {
                return body.then(Mono.just(new AiUpstreamResponse(429,
                        Map.of("Retry-After", List.of("30")),
                        Flux.just("too-slow".getBytes(StandardCharsets.UTF_8)))));
            }
        };
        AiPassthroughExecutor blockedExecutor = new AiPassthroughExecutor(
                rateLimitedTransport, retryProps, new AiRetrySettings(retryProps));
        List<String> forwardedRateLimit = new ArrayList<>();

        StepVerifier.create(blockedExecutor.forwardNative(REQUEST, Flux.just(buffer("raw")), OpenAiChat.NAME,
                observation(blockedAttempts), response -> response.getBody()
                        .map(bytes -> new String(bytes, StandardCharsets.UTF_8))
                        .doOnNext(forwardedRateLimit::add)
                        .then())).verifyComplete();

        assertEquals(List.of("too-slow"), forwardedRateLimit);
        assertEquals(1, blockedAttempts.size());
    }

    private static DataBuffer buffer(final String text) {
        return DefaultDataBufferFactory.sharedInstance.wrap(text.getBytes(StandardCharsets.UTF_8));
    }

    private static AiRequestObservation observation(final List<AiAttemptEvent> attempts) {
        AiCallObserver observer = new AiCallObserver() {
            @Override
            public void record(final AiTerminalEvent event) {
            }

            @Override
            public void recordAttempt(final AiAttemptEvent event) {
                attempts.add(event);
            }
        };
        return new AiRequestObservation(observer, new AgentRequestContext("req", "llm", "sel", "rule"));
    }
}

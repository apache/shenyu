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
import org.apache.shenyu.common.metrics.AiBudgetFacts;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiRetrySettings;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.junit.jupiter.api.Test;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.http.HttpHeaders;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;
import reactor.test.StepVerifier;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;

/**
 * Test cases for the request budget the native passthrough path publishes.
 *
 * <p>Every record that describes an execution carries the effective request budget, so the
 * passthrough path publishes it as well, where it owns the deadline.</p>
 */
class AiPassthroughBudgetTest {

    private static final Duration BUDGET = Duration.ofSeconds(7);

    @Test
    void theNativeAttemptReportsTheBudgetItRanUnder() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);

        StepVerifier.create(executor(transport(200)).forwardNative(request(), Flux.empty(), OpenAiChat.NAME,
                        observation, response -> response.getBody().then()))
                .verifyComplete();

        assertEquals(1, sink.attempts.size());
        final AiBudgetFacts facts = sink.attempts.get(0).budgetFacts();
        assertNotNull(facts, "the native attempt must report the budget it ran under");
        assertEquals(Long.valueOf(BUDGET.toMillis()), facts.timeoutBudgetMillis(),
                "the native attempt must report the initial budget of the logical request");
    }

    @Test
    void theNativeLogicalRequestReportsTheBudgetItRanUnder() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);

        StepVerifier.create(executor(transport(200)).forwardNative(request(), Flux.empty(), OpenAiChat.NAME,
                        observation, response -> response.getBody().then()))
                .verifyComplete();

        // The logical record is produced where the gateway observes the request settled.
        observation.finish(SignalType.ON_COMPLETE, 200);

        assertEquals(1, sink.terminals.size());
        final AiBudgetFacts facts = sink.terminals.get(0).budgetFacts();
        assertNotNull(facts, "the native logical request must report the budget it ran under");
        assertEquals(Long.valueOf(BUDGET.toMillis()), facts.timeoutBudgetMillis(),
                "the logical record and the attempt records carry the same effective budget");
    }

    @Test
    void everyNativeAttemptOfARetryReportsTheSameBudget() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);

        StepVerifier.create(executor(transport(429, 200)).forwardNative(request(), Flux.empty(),
                        OpenAiChat.NAME, observation, response -> response.getBody().then()))
                .verifyComplete();

        assertEquals(2, sink.attempts.size(), "the rate limited attempt is retried");
        for (final AiAttemptEvent attempt : sink.attempts) {
            final AiBudgetFacts facts = attempt.budgetFacts();
            assertNotNull(facts, "every native attempt must report the budget it ran under");
            assertEquals(Long.valueOf(BUDGET.toMillis()), facts.timeoutBudgetMillis(),
                    "a retry reports the same effective budget, because the budget belongs to the logical request");
        }
    }

    private static AiPassthroughExecutor executor(final AiProxyTransport transport) {
        final AiProxyRetryProperties retryProperties = new AiProxyRetryProperties(
                1, 1, Duration.ZERO, Duration.ofMillis(10), 0d, Duration.ofSeconds(5), BUDGET);
        return new AiPassthroughExecutor(transport, retryProperties, new AiRetrySettings(retryProperties));
    }

    private static AiProxyTransport transport(final int... statuses) {
        final AtomicInteger calls = new AtomicInteger();
        return new AiProxyTransport() {
            @Override
            public Mono<AiUpstreamResponse> execute(final AiUpstreamRequest request) {
                return Mono.error(new UnsupportedOperationException());
            }

            @Override
            public Mono<AiUpstreamResponse> prepareStreaming(final AiUpstreamRequest request, final Flux<DataBuffer> body) {
                // The upload body is consumed, so the replay buffer is complete and a rate
                // limited response is eligible for a retry.
                return body.then(Mono.defer(() -> {
                    final int status = statuses[Math.min(calls.getAndIncrement(), statuses.length - 1)];
                    final Map<String, List<String>> headers = status == 429
                            ? Map.of(HttpHeaders.RETRY_AFTER, List.of("0")) : Map.of();
                    return Mono.just(new AiUpstreamResponse(status, headers,
                            Flux.just("{}".getBytes(StandardCharsets.UTF_8))));
                }));
            }
        };
    }

    private static AiUpstreamRequest request() {
        final AiUpstreamRequest request = new AiUpstreamRequest();
        request.setUri(URI.create("https://api.openai.com/v1/chat/completions"));
        request.setMethod("POST");
        request.setHeaders(Map.of());
        request.setBody(new byte[0]);
        return request;
    }

    private static AiRequestObservation observation(final Sink sink) {
        return new AiRequestObservation(sink, new AgentRequestContext("req", "llm", "sel", "rule"));
    }

    private static final class Sink implements AiCallObserver {

        private final List<AiTerminalEvent> terminals = new ArrayList<>();

        private final List<AiAttemptEvent> attempts = new ArrayList<>();

        @Override
        public void record(final AiTerminalEvent event) {
            terminals.add(event);
        }

        @Override
        public void recordAttempt(final AiAttemptEvent event) {
            attempts.add(event);
        }
    }
}

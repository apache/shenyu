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
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for the remaining budget the native passthrough path publishes.
 *
 * <p>The passthrough path makes its own admission decision, so it publishes the
 * remaining budget it observed there, under the same rounding rule as the
 * coordinated path.</p>
 */
class AiPassthroughRemainingBudgetTest {

    private static final Duration BUDGET = Duration.ofSeconds(10);

    @Test
    void theNativeAttemptReportsTheRemainingBudgetItWasAdmittedAgainst() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);

        StepVerifier.create(executor(transport(200)).forwardNative(request(), Flux.empty(), OpenAiChat.NAME,
                        observation, response -> response.getBody().then()))
                .verifyComplete();

        assertEquals(1, sink.attempts.size());
        final AiBudgetFacts facts = sink.attempts.get(0).budgetFacts();
        assertNotNull(facts, "the native attempt must report the remaining budget it was admitted against");
        assertNotNull(facts.remainingBudgetMillis(), "the admission decision must report what was left");
        assertTrue(facts.remainingBudgetMillis() > 0L,
                "the deadline had not passed, so a budget was left and it must not be reported as zero");
        assertTrue(facts.remainingBudgetMillis() <= BUDGET.toMillis(),
                "the remaining budget must not exceed the initial budget");
    }

    @Test
    void theNativeLogicalRequestReportsTheRemainingBudgetOfItsMostRecentDecision() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);

        StepVerifier.create(executor(transport(200)).forwardNative(request(), Flux.empty(), OpenAiChat.NAME,
                        observation, response -> response.getBody().then()))
                .verifyComplete();

        // The logical record is produced where the gateway observes the request settled.
        observation.finish(SignalType.ON_COMPLETE, 200);

        assertEquals(1, sink.terminals.size());
        final AiBudgetFacts facts = sink.terminals.get(0).budgetFacts();
        assertNotNull(facts, "the native logical request must report the remaining budget of its most recent decision");
        assertNotNull(facts.remainingBudgetMillis(), "the logical record must report what was left");
        assertTrue(facts.remainingBudgetMillis() > 0L,
                "the deadline had not passed, so a budget was left and it must not be reported as zero");
    }

    @Test
    void everyNativeAttemptOfARetryReportsItsOwnRemainingBudget() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);

        StepVerifier.create(executor(transport(429, 200)).forwardNative(request(), Flux.empty(),
                        OpenAiChat.NAME, observation, response -> response.getBody().then()))
                .verifyComplete();

        assertEquals(2, sink.attempts.size(), "the rate limited attempt is retried");
        for (final AiAttemptEvent attempt : sink.attempts) {
            final AiBudgetFacts facts = attempt.budgetFacts();
            assertNotNull(facts, "every native attempt must report the remaining budget it was admitted against");
            assertNotNull(facts.remainingBudgetMillis(),
                    "each attempt reports the remaining budget of the decision that admitted it");
            assertTrue(facts.remainingBudgetMillis() > 0L,
                    "the deadline had not passed, so a budget was left and it must not be reported as zero");
        }
    }

    @Test
    void aNativeAttemptThatIsNeverAdmittedReportsNoRemainingBudget() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);
        // The deadline is already gone, so no admission decision is made and no attempt
        // is started. The logical record therefore reports no remaining budget, because
        // a decision that was never made observed nothing.
        final AiProxyRetryProperties expired = new AiProxyRetryProperties(
                0, 0, Duration.ZERO, Duration.ofMillis(10), 0d, Duration.ofSeconds(5), Duration.ofNanos(1L));

        StepVerifier.create(new AiPassthroughExecutor(transport(200), expired, new AiRetrySettings(expired))
                        .forwardNative(request(), Flux.empty(), OpenAiChat.NAME, observation,
                                response -> response.getBody().then()))
                .expectError()
                .verify();

        assertEquals(0, sink.attempts.size(), "an attempt that was never admitted leaves no attempt record");
        observation.finish(SignalType.ON_ERROR, null);
        assertEquals(1, sink.terminals.size());
        final AiBudgetFacts facts = sink.terminals.get(0).budgetFacts();
        assertNotNull(facts, "the logical record still reports the effective budget it ran under");
        assertNull(facts.remainingBudgetMillis(),
                "no admission decision was made, so no remaining budget was observed");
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

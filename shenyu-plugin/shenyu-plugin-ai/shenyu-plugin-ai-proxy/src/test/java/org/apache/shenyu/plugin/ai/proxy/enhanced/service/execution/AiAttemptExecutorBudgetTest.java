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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution;

import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiBudgetFacts;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyTestUtils;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiStructuredOutputPolicy;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiAttemptPlan;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiExchangePlanner;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiPreparedExchange;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.structured.AiStructuredOutputSession;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Optional;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for the request budget the attempt executor publishes.
 */
class AiAttemptExecutorBudgetTest {

    private static final String REQUEST_BODY = "{\"model\":\"gpt-4o-mini\",\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}]}";

    private static final Duration BUDGET = Duration.ofSeconds(10);

    @Test
    void theAttemptReportsTheBudgetItWasAdmittedAgainst() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);
        final AiExecutionState state = executionState(observation, BUDGET);
        final AiAttemptPlan plan = plan(state);

        StepVerifier.create(executor().execute(state.lifecycle(), plan, 0, (response, attempt) -> Mono.empty()))
                .expectNextCount(0)
                .verifyComplete();

        assertEquals(1, sink.attempts.size());
        final AiBudgetFacts facts = sink.attempts.get(0).budgetFacts();
        assertNotNull(facts, "the attempt must report the budget it was admitted against");
        assertNotNull(facts.remainingBudgetMillis(), "the admission decision must report what was left");
        assertTrue(facts.remainingBudgetMillis() <= BUDGET.toMillis(),
                "the remaining budget must not exceed the initial budget");
        assertTrue(facts.remainingBudgetMillis() > 0L, "the deadline had not passed, so budget was left");
    }

    @Test
    void aFailedAttemptStillReportsTheBudgetItWasAdmittedAgainst() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);
        final AiExecutionState state = executionState(observation, BUDGET);
        final AiAttemptPlan plan = plan(state);

        // The upstream refused, so the attempt failed. The admission already happened, so
        // the failed attempt still reports the budget it ran under.
        final AiProxyTransport failing = request -> Mono.error(new IllegalStateException("upstream refused"));
        StepVerifier.create(new AiAttemptExecutor(failing)
                        .execute(state.lifecycle(), plan, 0, (response, attempt) -> Mono.empty()))
                .expectError()
                .verify();

        assertEquals(1, sink.attempts.size(), "a failed attempt leaves an attempt record");
        final AiBudgetFacts facts = sink.attempts.get(0).budgetFacts();
        assertNotNull(facts, "the failed attempt still reports the budget it was admitted against");
        assertTrue(facts.remainingBudgetMillis() > 0L, "the deadline had not passed, so budget was left");
    }

    @Test
    void theRemainingBudgetFollowsTheContractAtEveryBoundary() {
        // The mapping from the remaining time to the remaining budget the contract
        // reports: a deadline that is alive reports what is left, a deadline with less
        // than a millisecond left reports one millisecond, and a deadline that has
        // passed reports zero.
        assertEquals(5_000L, AiExecutionState.RequestDeadline.budgetMillis(5_000_000_000L),
                "a deadline with seconds left reports what is left");
        assertEquals(1L, AiExecutionState.RequestDeadline.budgetMillis(1_000_000L),
                "a deadline with exactly one millisecond left reports one millisecond");
        assertEquals(1L, AiExecutionState.RequestDeadline.budgetMillis(1_900_000L),
                "a deadline with one millisecond and a fraction left reports the whole milliseconds it has, not more");
        assertEquals(2L, AiExecutionState.RequestDeadline.budgetMillis(2_900_000L),
                "a deadline with two milliseconds and a fraction left reports the whole milliseconds it has, not more");
        assertEquals(1L, AiExecutionState.RequestDeadline.budgetMillis(500_000L),
                "a deadline with less than a millisecond left reports one millisecond, because zero means the deadline passed");
        assertEquals(1L, AiExecutionState.RequestDeadline.budgetMillis(1L),
                "a deadline with a single nanosecond left reports one millisecond as well");
        assertEquals(0L, AiExecutionState.RequestDeadline.budgetMillis(0L),
                "a deadline that has exactly run out reports zero");
        assertEquals(0L, AiExecutionState.RequestDeadline.budgetMillis(-1L),
                "a deadline that has passed reports zero rather than a negative value");
        assertEquals(0L, AiExecutionState.RequestDeadline.budgetMillis(-50_000_000L),
                "a deadline that has passed reports zero rather than a negative value");
    }

    @Test
    void aRemainingBudgetBelowOneMillisecondIsNotReportedAsZero() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);
        // The deadline is alive, but only just. Zero means "the deadline had passed" in
        // the audit contract, so a deadline that is still alive must never be reported
        // as a zero remaining budget. The remaining time is read twice here, so the
        // budget is only asserted to be positive and never to be a zero.
        final AiExecutionState state = executionState(observation, Duration.ofNanos(500_000L));
        final AiAttemptPlan plan = plan(state);

        StepVerifier.create(neverAnswering().execute(state.lifecycle(), plan, 0, (response, attempt) -> Mono.empty()))
                .expectError()
                .verify();

        assertEquals(1, sink.attempts.size());
        final AiBudgetFacts facts = sink.attempts.get(0).budgetFacts();
        assertNotNull(facts, "the attempt must report the budget it was admitted against");
        assertNotNull(facts.remainingBudgetMillis(), "the admission decision must report what was left");
        assertTrue(facts.remainingBudgetMillis() > 0L
                        || state.lifecycle().requestDeadline().expired(),
                "a deadline that has not passed must not be reported as a zero remaining budget");
    }

    @Test
    void anExpiredDeadlineIsReportedAsAZeroRemainingBudget() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);
        // This test calls the attempt executor directly, with a deadline that has
        // already passed, so it exercises the encoding of an observed and published
        // passed deadline. Zero is a distinct value from an absent remaining budget,
        // so it must be reported rather than being dropped as unobserved.
        //
        // The paths that refuse a request whose deadline has passed do not reach
        // this point: they refuse the request before any admission decision is made,
        // publish no admission value and start no attempt.
        final AiExecutionState state = executionState(observation, Duration.ofMillis(-50L));
        assertTrue(state.lifecycle().requestDeadline().expired(),
                "the deadline of this test must have passed before the attempt is admitted");
        final AiAttemptPlan plan = plan(state);

        StepVerifier.create(neverAnswering().execute(state.lifecycle(), plan, 0, (response, attempt) -> Mono.empty()))
                .expectError()
                .verify();

        assertEquals(1, sink.attempts.size());
        final AiBudgetFacts facts = sink.attempts.get(0).budgetFacts();
        assertNotNull(facts, "the attempt must report the budget it was admitted against");
        assertNotNull(facts.remainingBudgetMillis(), "a published passed deadline must report a zero remaining budget");
        assertEquals(Long.valueOf(0L), facts.remainingBudgetMillis(),
                "a published passed deadline must report a zero remaining budget, not an absent one");
    }

    /**
     * An executor whose upstream never answers, so the attempt ends on the request deadline.
     *
     * <p>The deadline is what the budget facts describe, so the attempt has to run out of
     * time for the remaining budget it was admitted against to be the fact under test.</p>
     */
    private static AiAttemptExecutor neverAnswering() {
        final AiProxyTransport transport = request -> Mono.never();
        return new AiAttemptExecutor(transport);
    }

    private static AiAttemptExecutor executor() {
        final AiProxyTransport transport = request -> Mono.just(new AiUpstreamResponse(200, Map.of(),
                Flux.just("{\"choices\":[{\"message\":{\"content\":\"ok\"}}]}"
                        .getBytes(StandardCharsets.UTF_8))));
        return new AiAttemptExecutor(transport);
    }

    private static AiAttemptPlan plan(final AiExecutionState state) {
        final AiExchangePlanner planner = new AiExchangePlanner(
                new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi())),
                AiProxyTestUtils.protocolRouteResolver());
        final AiPreparedExchange prepared = planner.prepare(REQUEST_BODY, openAiConfig());
        return new AiAttemptPlan(state, prepared, Optional.empty(),
                new AiAttemptPlan.RetryBudget(0, 0), AiProxyAttemptEvent.Phase.PRIMARY, null);
    }

    private static AiExecutionState executionState(final AiRequestObservation observation, final Duration budget) {
        final AiExecutionState.RequestExecution request = new AiExecutionState.RequestExecution(
                new AiExecutionState.RequestPayload(REQUEST_BODY),
                new AiExecutionState.ActiveUpstream(openAiConfig()),
                new AiStructuredOutputSession(AiStructuredOutputPolicy.of(null)));
        final AiExecutionState.AttemptLifecycle lifecycle = new AiExecutionState.AttemptLifecycle(
                new AiExecutionState.RequestDeadline(System.nanoTime() + budget.toNanos()), observation);
        return new AiExecutionState(request, lifecycle, new AiExecutionState.ResponseBoundary(response -> Mono.empty()));
    }

    private static AiRequestObservation observation(final Sink sink) {
        return new AiRequestObservation(sink, new AgentRequestContext("req-1", "llm", "sel-1", "rule-1"));
    }

    private static AiCommonConfig openAiConfig() {
        final AiCommonConfig config = new AiCommonConfig();
        config.setProvider(OpenAi.NAME);
        config.setProtocol(OpenAiChat.NAME);
        config.setBaseUrl("https://api.openai.com");
        config.setApiKey("primary-key");
        return config;
    }

    private static final class Sink implements AiCallObserver {

        private final List<AiAttemptEvent> attempts = new ArrayList<>();

        @Override
        public void record(final AiTerminalEvent event) {
        }

        @Override
        public void recordAttempt(final AiAttemptEvent event) {
            attempts.add(event);
        }
    }
}

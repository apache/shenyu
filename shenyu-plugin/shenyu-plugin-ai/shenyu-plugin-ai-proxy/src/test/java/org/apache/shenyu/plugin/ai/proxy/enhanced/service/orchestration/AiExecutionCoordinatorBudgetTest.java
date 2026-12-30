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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration;

import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiBudgetFacts;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyTestUtils;
import org.apache.shenyu.plugin.ai.proxy.enhanced.admission.AiConcurrencyAdmission;
import org.apache.shenyu.plugin.ai.proxy.enhanced.admission.AiConcurrencyAdmissionProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyEngine;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyRetryProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution.AiAttemptExecutor;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution.AiExecutionState;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.failure.AiStatusFailureClassifier;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiExchangePlanner;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiPreparedExchange;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * Test cases for the request budget the execution coordinator publishes.
 */
class AiExecutionCoordinatorBudgetTest {

    private static final String REQUEST_BODY = "{\"model\":\"gpt-4o-mini\",\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}]}";

    private static final Duration BUDGET = Duration.ofSeconds(30);

    @Test
    void theAttemptReportsTheInitialBudgetItRanUnder() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);

        StepVerifier.create(coordinator().execute(request(), response -> Mono.empty())
                        .contextWrite(context -> context.put(AiRequestObservation.REACTOR_KEY, observation)))
                .verifyComplete();

        assertEquals(1, sink.attempts.size());
        final AiBudgetFacts facts = sink.attempts.get(0).budgetFacts();
        assertNotNull(facts, "the attempt must report the budget it ran under");
        assertEquals(Long.valueOf(BUDGET.toMillis()), facts.timeoutBudgetMillis(),
                "the attempt must report the initial budget of the logical request");
    }

    @Test
    void theAttemptReportsTheBudgetItWasAdmittedAgainst() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);

        StepVerifier.create(coordinator().execute(request(), response -> Mono.empty())
                        .contextWrite(context -> context.put(AiRequestObservation.REACTOR_KEY, observation)))
                .verifyComplete();

        assertEquals(1, sink.attempts.size());
        final AiBudgetFacts facts = sink.attempts.get(0).budgetFacts();
        assertNotNull(facts, "the attempt must report the budget it was admitted against");
        assertEquals(Long.valueOf(BUDGET.toMillis()), facts.timeoutBudgetMillis());
        assertNotNull(facts.remainingBudgetMillis());
    }

    @Test
    void theInitialBudgetIsPublishedOnlyOnce() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);

        StepVerifier.create(coordinator().execute(request(), response -> Mono.empty())
                        .contextWrite(context -> context.put(AiRequestObservation.REACTOR_KEY, observation)))
                .verifyComplete();

        // A later publication cannot narrow a budget an already running attempt was
        // admitted against, so the first publication wins.
        observation.requestBudget(1_000L);

        // The logical request reports the budget it ran under once the request is
        // finished, which is where the gateway observes it.
        observation.finish(SignalType.ON_COMPLETE, 200);

        assertEquals(1, sink.terminals.size());
        final AiBudgetFacts facts = sink.terminals.get(0).budgetFacts();
        assertNotNull(facts, "the logical request must report the budget it ran under");
        assertEquals(Long.valueOf(BUDGET.toMillis()), facts.timeoutBudgetMillis(),
                "a later publication must not narrow the budget of the logical request");
    }

    @Test
    void aLaterAttemptPreventedByTheDeadlineKeepsTheEarlierDecisionsRemainingBudget() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);

        // The first attempt is admitted and reports a remaining budget, but the
        // upstream never answers, so the attempt runs into the request deadline. The
        // transition that would follow the failed attempt is prevented by that same
        // deadline, so it starts no attempt and publishes no admission decision.
        StepVerifier.create(coordinator(Duration.ofMillis(200), request -> Mono.never())
                        .execute(request(), response -> Mono.empty())
                        .contextWrite(context -> context.put(AiRequestObservation.REACTOR_KEY, observation)))
                .expectError()
                .verify();

        assertEquals(1, sink.attempts.size(),
                "the prevented transition starts no attempt, so only the first attempt is recorded");
        final AiBudgetFacts attemptFacts = sink.attempts.get(0).budgetFacts();
        assertNotNull(attemptFacts, "the admitted attempt reports the budget it was admitted against");
        assertNotNull(attemptFacts.remainingBudgetMillis(),
                "the admitted attempt reports what was left when it was admitted");

        // The logical record is produced where the gateway observes the request settled.
        observation.finish(SignalType.ON_ERROR, null);

        assertEquals(1, sink.terminals.size());
        final AiBudgetFacts logicalFacts = sink.terminals.get(0).budgetFacts();
        assertNotNull(logicalFacts, "the logical request reports the budget it ran under");
        assertNotNull(logicalFacts.remainingBudgetMillis(),
                "the prevented transition published no decision, so the logical record keeps the earlier decision's value");
        assertEquals(attemptFacts.remainingBudgetMillis(), logicalFacts.remainingBudgetMillis(),
                "the logical record keeps the remaining budget of the most recent decision that was made");
    }

    @Test
    void aRequestPreventedBeforeItsFirstAttemptReportsNoRemainingBudget() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = observation(sink);

        // The deadline is already gone when the first attempt would be admitted, so
        // no attempt is admitted and no decision is made at all.
        StepVerifier.create(coordinator(Duration.ofNanos(1L), request -> Mono.never())
                        .execute(request(), response -> Mono.empty())
                        .contextWrite(context -> context.put(AiRequestObservation.REACTOR_KEY, observation)))
                .expectError()
                .verify();

        assertEquals(0, sink.attempts.size(), "no attempt was admitted, so no attempt is recorded");
        observation.finish(SignalType.ON_ERROR, null);
        assertEquals(1, sink.terminals.size());
        final AiBudgetFacts logicalFacts = sink.terminals.get(0).budgetFacts();
        assertNotNull(logicalFacts, "the logical request still reports the effective budget it ran under");
        assertNull(logicalFacts.remainingBudgetMillis(),
                "no admission decision was made, so no remaining budget was observed");
    }

    @Test
    void modelRejectionStartsNoAttemptAndCancellationFreesBothPermits() {
        final AiConcurrencyAdmissionProperties bounds = new AiConcurrencyAdmissionProperties();
        bounds.setModelMaxInflight(1);
        bounds.setModelMaxWaiting(0);
        final AiConcurrencyAdmission admission = new AiConcurrencyAdmission(bounds);
        final AtomicInteger calls = new AtomicInteger();
        final AtomicInteger spans = new AtomicInteger();
        final AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi())), AiProxyTestUtils.protocolRouteResolver(), request -> {
                    calls.incrementAndGet();
                    return Mono.never();
                }).admission(admission).tracer((identity, context) -> {
                    spans.incrementAndGet();
                    return (outcome, status) -> {
                    };
                }).build();
        final AiCommonConfig config = openAiConfig();
        config.setModel("configured");
        final AgentRequestContext tenant = new AgentRequestContext("req", "llm", "sel", "rule").withIdentity("orders", "user");
        final Mono<Void> call = engine.execute(REQUEST_BODY, config, Optional.empty(), response -> Mono.empty())
                .contextWrite(context -> context.put(AgentRequestContext.REACTOR_KEY, tenant));
        StepVerifier.create(call).then(() -> {
            assertEquals(1, admission.inflightOf("model:configured"));
            StepVerifier.create(call).expectErrorMatches(error -> error instanceof AiProxyException proxy
                    && proxy.getKind() == AiProxyException.Kind.ADMISSION).verify(BUDGET);
            assertEquals(1, admission.inflightOf("tenant:orders"));
            assertEquals(1, calls.get());
            assertEquals(1, spans.get());
        }).thenCancel().verify(BUDGET);
        assertEquals(0, admission.inflightOf("model:configured"));
        assertEquals(0, admission.inflightOf("tenant:orders"));
    }

    private AiExecutionCoordinator coordinator() {
        return coordinator(BUDGET, request -> Mono.just(new AiUpstreamResponse(200, Map.of(),
                Flux.just("{\"choices\":[{\"message\":{\"content\":\"ok\"}}]}"
                        .getBytes(StandardCharsets.UTF_8)))));
    }

    private AiExecutionCoordinator coordinator(final Duration budget, final AiProxyTransport transport) {
        final AiExchangePlanner planner = new AiExchangePlanner(
                new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi())),
                AiProxyTestUtils.protocolRouteResolver());
        final AiProxyRetryProperties retryProperties = new AiProxyRetryProperties(
                0, 0, Duration.ZERO, Duration.ofMillis(5), 0d, Duration.ofSeconds(5), budget);
        final AiRetrySettings retrySettings = new AiRetrySettings(retryProperties);
        final AiAttemptEventEmitter emitter = new AiAttemptEventEmitter(event -> {
        });
        final AiStatusFailureClassifier classifier = new AiStatusFailureClassifier(
                retryProperties.getCredentialFailureFallback(), new AiProxyProtocolFactory(List.of(new OpenAiChat())));
        final AiStatusOutcomeResolver statusResolver = new AiStatusOutcomeResolver(retrySettings, classifier, emitter);
        final AiAttemptOrchestrator orchestrator = new AiAttemptOrchestrator(
                planner, new AiAttemptExecutor(transport), retrySettings, emitter, statusResolver);
        return new AiExecutionCoordinator(orchestrator, retryProperties, null);
    }

    private static AiExecutionRequest request() {
        final AiExchangePlanner planner = new AiExchangePlanner(
                new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi())),
                AiProxyTestUtils.protocolRouteResolver());
        final AiCommonConfig config = openAiConfig();
        final AiPreparedExchange prepared = planner.prepare(REQUEST_BODY, config);
        return new AiExecutionRequest(new AiExecutionState.RequestPayload(REQUEST_BODY),
                config, prepared, Optional.empty());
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

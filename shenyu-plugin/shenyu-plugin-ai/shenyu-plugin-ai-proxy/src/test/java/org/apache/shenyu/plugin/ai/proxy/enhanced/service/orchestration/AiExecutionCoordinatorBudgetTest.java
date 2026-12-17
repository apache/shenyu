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
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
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

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;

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

    private AiExecutionCoordinator coordinator() {
        final AiExchangePlanner planner = new AiExchangePlanner(
                new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi())),
                AiProxyTestUtils.protocolRouteResolver());
        final AiProxyTransport transport = request -> Mono.just(new AiUpstreamResponse(200, Map.of(),
                Flux.just("{\"choices\":[{\"message\":{\"content\":\"ok\"}}]}"
                        .getBytes(StandardCharsets.UTF_8))));
        final AiProxyRetryProperties retryProperties = new AiProxyRetryProperties(
                0, 0, Duration.ZERO, Duration.ofMillis(5), 0d, Duration.ofSeconds(5), BUDGET);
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

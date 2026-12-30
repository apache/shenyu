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
import org.apache.shenyu.common.dto.convert.rule.AiStructuredOutputConfig;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyTestUtils;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyRetryProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiStructuredOutputPolicy;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution.AiAttemptExecutor;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution.AiExecutionState;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.failure.AiStatusFailureClassifier;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiExchangePlanner;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiPreparedExchange;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.structured.AiStructuredOutputSession;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiTransportException;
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
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiAttemptOrchestrator}.
 */
class AiAttemptOrchestratorTest {

    private static final String REQUEST_BODY = "{\"model\":\"gpt-4o-mini\",\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}]}";

    @Test
    void testExpiredDeadlineBeforeFirstAttemptDoesNotAllocateAnAttempt() {
        List<AiProxyAttemptEvent> events = new ArrayList<>();
        AiExchangePlanner planner = planner();
        AiCommonConfig primaryConfig = openAiConfig("primary-key");
        final AiPreparedExchange primary = planner.prepare(REQUEST_BODY, primaryConfig);
        AiAttemptOrchestrator orchestrator = orchestrator(planner,
                request -> Mono.error(new AssertionError("must not call transport")), events, 1);

        AiExecutionState state = executionState(primaryConfig, AiStructuredOutputPolicy.of(null),
                System.nanoTime() - 1_000_000L, new ArrayList<>());

        StepVerifier.create(orchestrator.execute(state, primary, Optional.empty()))
                .expectErrorSatisfies(error -> {
                    assertTrue(error instanceof AiProxyException);
                    assertEquals(AiProxyException.Kind.TRANSPORT, ((AiProxyException) error).getKind());
                    assertEquals("AI proxy request deadline exceeded before attempt", error.getMessage());
                })
                .verify();

        assertTrue(events.isEmpty(), "there is no upstream attempt to attribute the deadline to");
        assertEquals(0, state.lifecycle().nextAttemptIndex(), "expiry must not consume an attempt index");
    }

    @Test
    void testRetriesTransientTransportThenSwitchesToFallbackAndCompletes() {
        List<AiProxyAttemptEvent> events = new ArrayList<>();
        List<String> consumed = new ArrayList<>();
        AtomicInteger calls = new AtomicInteger();
        AiExchangePlanner planner = planner();
        AiCommonConfig primaryConfig = openAiConfig("primary-key");
        AiCommonConfig fallbackConfig = openAiConfig("fallback-key");
        final AiPreparedExchange primary = planner.prepare(REQUEST_BODY, primaryConfig);

        AiAttemptOrchestrator orchestrator = orchestrator(planner, request -> {
            int n = calls.incrementAndGet();
            if (n <= 2) {
                return Mono.error(new AiTransportException(AiTransportException.Kind.CONNECT_TIMEOUT, "timeout", null));
            }
            return Mono.just(jsonResponse("{\"choices\":[{\"message\":{\"content\":\"ok\"}}]}"));
        }, events, 1);

        AiExecutionState state = executionState(primaryConfig, AiStructuredOutputPolicy.of(null),
                System.nanoTime() + TimeUnit.SECONDS.toNanos(10), consumed);

        StepVerifier.create(orchestrator.execute(state, primary, Optional.of(fallbackConfig))).verifyComplete();

        assertEquals(3, calls.get());
        assertSame(fallbackConfig, state.request().activeUpstream().current());
        assertEquals(1, consumed.size());
        assertEquals(List.of(
                AiProxyAttemptEvent.Reason.RETRY_TRANSPORT,
                AiProxyAttemptEvent.Reason.FALLBACK_TRANSPORT,
                AiProxyAttemptEvent.Reason.COMPLETED),
                events.stream().map(AiProxyAttemptEvent::reason).toList());
    }

    @Test
    void testCommittedOutputBlocksTransportRecovery() {
        List<AiProxyAttemptEvent> events = new ArrayList<>();
        AiExchangePlanner planner = planner();
        AiCommonConfig primaryConfig = openAiConfig("primary-key");
        final AiPreparedExchange primary = planner.prepare(REQUEST_BODY, primaryConfig);
        AiTransportException reset = new AiTransportException(AiTransportException.Kind.CONNECTION_RESET, "reset", null);
        AiAttemptOrchestrator orchestrator = orchestrator(planner, request -> Mono.error(reset), events, 2);

        AiExecutionState state = executionState(primaryConfig, AiStructuredOutputPolicy.of(null),
                System.nanoTime() + TimeUnit.SECONDS.toNanos(10), new ArrayList<>());
        state.response().emitted().set(true);

        StepVerifier.create(orchestrator.execute(state, primary, Optional.empty()))
                .expectErrorSatisfies(error -> assertSame(reset, error))
                .verify();

        assertEquals(List.of(AiProxyAttemptEvent.Reason.OUTPUT_COMMITTED),
                events.stream().map(AiProxyAttemptEvent::reason).toList());
    }

    @Test
    void testStructuredOutputRepairsInvalidJsonAndWrapsRepairStatusFailure() {
        List<AiProxyAttemptEvent> events = new ArrayList<>();
        List<String> consumed = new ArrayList<>();
        AtomicInteger calls = new AtomicInteger();
        AiExchangePlanner planner = planner();
        AiCommonConfig primaryConfig = openAiConfig("primary-key");
        final AiPreparedExchange primary = planner.prepare(REQUEST_BODY, primaryConfig);

        AiStructuredOutputConfig structuredConfig = new AiStructuredOutputConfig();
        structuredConfig.setSchema("{\"type\":\"object\",\"properties\":{\"ok\":{\"type\":\"boolean\"}},\"required\":[\"ok\"]}");
        structuredConfig.setRepairEnabled(true);
        structuredConfig.setRepairPrompt("Return valid JSON matching schema");
        structuredConfig.setRepairMaxAttempts(1);
        AiStructuredOutputPolicy policy = AiStructuredOutputPolicy.of(structuredConfig);

        AiAttemptOrchestrator orchestrator = orchestrator(planner, request -> {
            if (calls.incrementAndGet() == 1) {
                return Mono.just(jsonResponse("{\"choices\":[{\"message\":{\"content\":\"not-json\"}}]}"));
            }
            return Mono.just(jsonResponse("{\"choices\":[{\"message\":{\"content\":\"{\\\"ok\\\":true}\"}}]}"));
        }, events, 0);

        AiExecutionState state = executionState(primaryConfig, policy,
                System.nanoTime() + TimeUnit.SECONDS.toNanos(10), consumed);

        StepVerifier.create(orchestrator.execute(state, primary, Optional.empty())).verifyComplete();

        assertEquals(2, calls.get());
        assertEquals(1, consumed.size());
        assertEquals(List.of(
                AiProxyAttemptEvent.Reason.CONTENT_REPAIR,
                AiProxyAttemptEvent.Reason.COMPLETED,
                AiProxyAttemptEvent.Reason.COMPLETED),
                events.stream().map(AiProxyAttemptEvent::reason).toList());
        assertEquals(List.of(
                AiProxyAttemptEvent.Phase.PRIMARY,
                AiProxyAttemptEvent.Phase.REPAIR,
                AiProxyAttemptEvent.Phase.PRIMARY),
                events.stream().map(AiProxyAttemptEvent::phase).toList());
    }

    private static AiExchangePlanner planner() {
        return new AiExchangePlanner(
                new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi())),
                AiProxyTestUtils.protocolRouteResolver());
    }

    private static AiAttemptOrchestrator orchestrator(final AiExchangePlanner planner,
                                                      final AiProxyTransport transport,
                                                      final List<AiProxyAttemptEvent> events,
                                                      final int maxRetries) {
        AiProxyRetryProperties retryProps = new AiProxyRetryProperties(
                maxRetries, 0, Duration.ZERO, Duration.ofMillis(5), 0d, Duration.ofSeconds(5), Duration.ofSeconds(10));
        AiRetrySettings retrySettings = new AiRetrySettings(retryProps);
        AiAttemptEventEmitter emitter = new AiAttemptEventEmitter(events::add);
        AiStatusFailureClassifier classifier = new AiStatusFailureClassifier(
                retryProps.getCredentialFailureFallback(), new AiProxyProtocolFactory(List.of(new OpenAiChat())));
        AiStatusOutcomeResolver statusResolver = new AiStatusOutcomeResolver(retrySettings, classifier, emitter);
        return new AiAttemptOrchestrator(planner, new AiAttemptExecutor(transport), retrySettings, emitter, statusResolver);
    }

    private static AiCommonConfig openAiConfig(final String apiKey) {
        AiCommonConfig config = new AiCommonConfig();
        config.setProvider(OpenAi.NAME);
        config.setProtocol(OpenAiChat.NAME);
        config.setBaseUrl("https://api.openai.com");
        config.setApiKey(apiKey);
        return config;
    }

    private static AiExecutionState executionState(final AiCommonConfig config,
                                                   final AiStructuredOutputPolicy policy,
                                                   final long deadlineNanos,
                                                   final List<String> consumedBodies) {
        AiRequestObservation observation = new AiRequestObservation(null,
                new AgentRequestContext("req-1", "llm", "sel-1", "rule-1"));
        AiExecutionState.RequestExecution req = new AiExecutionState.RequestExecution(
                new AiExecutionState.RequestPayload(REQUEST_BODY),
                new AiExecutionState.ActiveUpstream(config),
                new AiStructuredOutputSession(policy));
        AiExecutionState.AttemptLifecycle lifecycle = new AiExecutionState.AttemptLifecycle(
                new AiExecutionState.RequestDeadline(deadlineNanos), observation);
        AiExecutionState.ResponseBoundary boundary = new AiExecutionState.ResponseBoundary(
                response -> response.getBody()
                        .map(bytes -> new String(bytes, StandardCharsets.UTF_8))
                        .doOnNext(consumedBodies::add)
                        .then());
        return new AiExecutionState(req, lifecycle, boundary);
    }

    private static AiUpstreamResponse jsonResponse(final String body) {
        return new AiUpstreamResponse(200, Map.of("Content-Type", List.of("application/json")),
                Flux.just(body.getBytes(StandardCharsets.UTF_8)));
    }
}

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
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiCallOutcome;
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
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyRetryProperties;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiStructuredOutputPolicy;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution.AiAttemptExecutor;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution.AiExecutionState;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.failure.AiStatusFailureClassifier;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptTracer;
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

import static org.awaitility.Awaitility.await;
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
                AiProxyAttemptEvent.Reason.COMPLETED),
                events.stream().map(AiProxyAttemptEvent::reason).toList());
        assertEquals(List.of(
                AiProxyAttemptEvent.Phase.PRIMARY,
                AiProxyAttemptEvent.Phase.REPAIR),
                events.stream().map(AiProxyAttemptEvent::phase).toList());
    }

    @Test
    void testExpiredDeadlineBeforeRepairPreservesParentObservationAndReleasesPermit() {
        final List<AiProxyAttemptEvent> events = new ArrayList<>();
        final List<AiAttemptEvent> observedAttempts = new ArrayList<>();
        final List<String> spanLog = new ArrayList<>();
        final AtomicInteger calls = new AtomicInteger();
        AiExchangePlanner planner = planner();
        AiCommonConfig primaryConfig = openAiConfig("primary-key");
        primaryConfig.setModel("gpt-4o-mini");
        final AiPreparedExchange primary = planner.prepare(REQUEST_BODY, primaryConfig);

        AiConcurrencyAdmission admission = singleInflightAdmission();
        final long deadlineNanos = System.nanoTime() + TimeUnit.MILLISECONDS.toNanos(250);
        AiAttemptTracer tracer = deadlineExpiringTracer(spanLog, deadlineNanos);
        AiAttemptOrchestrator orchestrator = orchestrator(planner, request -> {
            calls.incrementAndGet();
            return Mono.just(jsonResponse("{\"choices\":[{\"message\":{\"content\":\"not-json\"}}]}"));
        }, events, 0, tracer, admission);

        AiCallObserver observer = new AiCallObserver() {
            @Override
            public void record(final AiTerminalEvent event) {
            }

            @Override
            public void recordAttempt(final AiAttemptEvent event) {
                observedAttempts.add(event);
            }
        };
        AiExecutionState state = executionState(primaryConfig, repairPolicy(), deadlineNanos, new ArrayList<>(), observer);

        StepVerifier.create(orchestrator.execute(state, primary, Optional.empty()))
                .expectErrorSatisfies(error -> {
                    assertTrue(error instanceof AiProxyException);
                    assertEquals(AiProxyException.Kind.TRANSPORT, ((AiProxyException) error).getKind());
                    assertEquals("AI proxy request deadline exceeded before repair", error.getMessage());
                })
                .verify();

        assertEquals(1, calls.get(), "expired deadline must abort before launching the repair attempt");
        assertEquals(0, admission.inflightOf("model:gpt-4o-mini"));
        assertEquals(0, admission.waitingOf("model:gpt-4o-mini"));
        assertEquals(List.of("start:1:PRIMARY", "finish:1:PRIMARY:SUCCESS:200"), spanLog);
        assertEquals(1, observedAttempts.size());
        assertEquals(AiAttemptEvent.Kind.PRIMARY, observedAttempts.get(0).kind());
        assertEquals(AiCallOutcome.SUCCESS, observedAttempts.get(0).outcome());
        assertEquals(200, observedAttempts.get(0).httpStatus());
        assertEquals(List.of(AiProxyAttemptEvent.Reason.REQUEST_DEADLINE_EXCEEDED),
                events.stream().map(AiProxyAttemptEvent::reason).toList());
        assertEquals(List.of(AiProxyAttemptEvent.Phase.PRIMARY),
                events.stream().map(AiProxyAttemptEvent::phase).toList());
    }

    private static AiStructuredOutputPolicy repairPolicy() {
        AiStructuredOutputConfig structuredConfig = new AiStructuredOutputConfig();
        structuredConfig.setSchema("{\"type\":\"object\",\"properties\":{\"ok\":{\"type\":\"boolean\"}},\"required\":[\"ok\"]}");
        structuredConfig.setRepairEnabled(true);
        structuredConfig.setRepairPrompt("Return valid JSON matching schema");
        structuredConfig.setRepairMaxAttempts(1);
        return AiStructuredOutputPolicy.of(structuredConfig);
    }

    private static AiConcurrencyAdmission singleInflightAdmission() {
        AiConcurrencyAdmissionProperties admissionProps = new AiConcurrencyAdmissionProperties();
        admissionProps.setEnabled(true);
        admissionProps.setModelMaxInflight(1);
        admissionProps.setModelMaxWaiting(0);
        admissionProps.setMaxWaitMillis(100L);
        return new AiConcurrencyAdmission(admissionProps);
    }

    private static AiAttemptTracer deadlineExpiringTracer(final List<String> spanLog, final long deadlineNanos) {
        return (identity, view) -> {
            String tag = identity.attemptNumber() + ":" + identity.kind();
            spanLog.add("start:" + tag);
            return (outcome, httpStatus) -> {
                spanLog.add("finish:" + tag + ":" + outcome + ":" + httpStatus);
                // After the parent attempt's timeout operator has already completed, wait past the
                // shared deadline before startRepair runs so the pre-repair deadline check fires deterministically.
                await().pollInterval(Duration.ofMillis(10)).atMost(Duration.ofSeconds(2))
                        .until(() -> System.nanoTime() > deadlineNanos);
            };
        };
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
        return orchestrator(planner, transport, events, maxRetries, AiAttemptTracer.noop(), null);
    }

    private static AiAttemptOrchestrator orchestrator(final AiExchangePlanner planner,
                                                      final AiProxyTransport transport,
                                                      final List<AiProxyAttemptEvent> events,
                                                      final int maxRetries,
                                                      final AiAttemptTracer tracer,
                                                      final AiConcurrencyAdmission admission) {
        AiProxyRetryProperties retryProps = new AiProxyRetryProperties(
                maxRetries, 0, Duration.ZERO, Duration.ofMillis(5), 0d, Duration.ofSeconds(5), Duration.ofSeconds(10));
        AiRetrySettings retrySettings = new AiRetrySettings(retryProps);
        AiAttemptEventEmitter emitter = new AiAttemptEventEmitter(events::add);
        AiStatusFailureClassifier classifier = new AiStatusFailureClassifier(
                retryProps.getCredentialFailureFallback(), new AiProxyProtocolFactory(List.of(new OpenAiChat())));
        AiStatusOutcomeResolver statusResolver = new AiStatusOutcomeResolver(retrySettings, classifier, emitter);
        return new AiAttemptOrchestrator(
                planner, new AiAttemptExecutor(transport, tracer, admission), retrySettings, emitter, statusResolver);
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
        return executionState(config, policy, deadlineNanos, consumedBodies, null);
    }

    private static AiExecutionState executionState(final AiCommonConfig config,
                                                   final AiStructuredOutputPolicy policy,
                                                   final long deadlineNanos,
                                                   final List<String> consumedBodies,
                                                   final AiCallObserver observer) {
        AiRequestObservation observation = new AiRequestObservation(observer,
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

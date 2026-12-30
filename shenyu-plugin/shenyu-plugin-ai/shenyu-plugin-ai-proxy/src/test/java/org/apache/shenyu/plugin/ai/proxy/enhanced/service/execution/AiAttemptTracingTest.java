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
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiCallOutcome;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.conversion.AiResponseAdapter;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.ShenyuAiRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProtocolResponseInspector;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiAttemptOutcome;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptIdentity;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptTracer;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiPreparedExchange;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.MonoSink;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * The attempt trace of the AI Proxy follows the attempt: it starts with the upstream call and
 * ends when the upstream body was consumed.
 */
class AiAttemptTracingTest {

    @Test
    void theTraceStartsWithTheUpstreamCallAndEndsAfterTheBodyWasConsumed() {
        RecordingTracer tracer = new RecordingTracer();
        AtomicBoolean bodyConsumed = new AtomicBoolean();
        AtomicReference<MonoSink<AiAttemptOutcome>> completion = new AtomicReference<>();

        StepVerifier.create(executor(tracer).execute(lifecycle(), prepared(), 0, AiProxyAttemptEvent.Phase.PRIMARY,
                        (response, observation) -> Mono.create(completion::set)))
                .then(() -> {
                    // The upstream response arrived, but the body is still being consumed.
                    assertEquals(1, tracer.started.size());
                    assertTrue(tracer.finished.isEmpty());
                    assertNotNull(completion.get());
                    completion.get().success(new AiAttemptOutcome.Completed());
                    bodyConsumed.set(true);
                })
                .expectNext(new AiAttemptOutcome.Completed())
                .verifyComplete();

        assertTrue(bodyConsumed.get());
        assertEquals(1, tracer.finished.size());
        assertEquals(AiCallOutcome.SUCCESS, tracer.finished.get(0).outcome);
        assertEquals(200, tracer.finished.get(0).httpStatus);
    }

    @Test
    void aFailedAttemptEndsTheTraceWithTheErrorOutcome() {
        RecordingTracer tracer = new RecordingTracer();
        RuntimeException failure = new RuntimeException("fixture");

        StepVerifier.create(executor(tracer).execute(lifecycle(), prepared(), 0,
                        AiProxyAttemptEvent.Phase.PRIMARY, (response, observation) -> Mono.error(failure)))
                .expectErrorMatches(error -> error == failure)
                .verify();

        assertEquals(1, tracer.finished.size());
        assertEquals(AiCallOutcome.ERROR, tracer.finished.get(0).outcome);
    }

    @Test
    void aCancelledAttemptEndsTheTraceWithTheCancelledOutcome() {
        RecordingTracer tracer = new RecordingTracer();

        StepVerifier.create(executor(tracer).execute(lifecycle(), prepared(), 0,
                        AiProxyAttemptEvent.Phase.PRIMARY,
                        (response, observation) -> Mono.<AiAttemptOutcome>never()))
                .thenCancel()
                .verify();

        assertEquals(1, tracer.finished.size());
        assertEquals(AiCallOutcome.CANCELLED, tracer.finished.get(0).outcome);
    }

    @Test
    void theTraceCarriesTheAttemptNumberAndTheStreamingFlag() {
        RecordingTracer tracer = new RecordingTracer();

        StepVerifier.create(executor(tracer).execute(lifecycle(), prepared(), 0, AiProxyAttemptEvent.Phase.PRIMARY,
                        (response, observation) -> Mono.just(new AiAttemptOutcome.Completed())))
                .expectNext(new AiAttemptOutcome.Completed())
                .verifyComplete();

        assertEquals(1, tracer.started.size());
        assertEquals(1, tracer.started.get(0).attemptNumber);
        assertEquals(AiAttemptEvent.Kind.PRIMARY, tracer.started.get(0).kind);
        assertFalse(tracer.started.get(0).streaming);
    }

    @Test
    void withoutATracerTheAttemptStillBehavesTheSame() {
        AtomicReference<MonoSink<AiAttemptOutcome>> completion = new AtomicReference<>();
        List<AiAttemptEvent> attempts = new ArrayList<>();

        StepVerifier.create(executor(null).execute(lifecycle(attempts), prepared(), 0, AiProxyAttemptEvent.Phase.PRIMARY,
                        (response, observation) -> Mono.create(completion::set)))
                .then(() -> completion.get().success(new AiAttemptOutcome.Completed()))
                .expectNext(new AiAttemptOutcome.Completed())
                .verifyComplete();

        assertEquals(1, attempts.size());
        assertEquals(AiCallOutcome.SUCCESS, attempts.get(0).outcome());
    }

    @Test
    void theTraceReportsTheOutcomeOfTheAttemptAndNotASuccess() {
        RecordingTracer tracer = new RecordingTracer();

        StepVerifier.create(executor(tracer, 429).execute(lifecycle(), prepared(), 0, AiProxyAttemptEvent.Phase.PRIMARY,
                        (response, observation) -> Mono.empty()))
                .verifyComplete();

        assertEquals(1, tracer.finished.size());
        assertEquals(AiCallOutcome.RATE_LIMITED, tracer.finished.get(0).outcome,
                "a rate limited attempt must not be reported as a successful span");
        assertEquals(429, tracer.finished.get(0).httpStatus);
    }

    @Test
    void aServerErrorAttemptIsNotReportedAsASuccessfulSpan() {
        RecordingTracer tracer = new RecordingTracer();

        StepVerifier.create(executor(tracer, 500).execute(lifecycle(), prepared(), 0, AiProxyAttemptEvent.Phase.PRIMARY,
                        (response, observation) -> Mono.empty()))
                .verifyComplete();

        assertEquals(1, tracer.finished.size());
        assertEquals(AiCallOutcome.ERROR, tracer.finished.get(0).outcome,
                "a server error attempt must not be reported as a successful span");
        assertEquals(500, tracer.finished.get(0).httpStatus);
    }

    @Test
    void aTracerThatThrowsWhileStartingDoesNotFailTheAttempt() {
        List<AiAttemptEvent> attempts = new ArrayList<>();
        AiAttemptTracer broken = (identity, parentContext) -> {
            throw new IllegalStateException("tracer is broken");
        };

        StepVerifier.create(executor(broken).execute(lifecycle(attempts), prepared(), 0, AiProxyAttemptEvent.Phase.PRIMARY,
                        (response, observation) -> Mono.just(new AiAttemptOutcome.Completed())))
                .expectNext(new AiAttemptOutcome.Completed())
                .verifyComplete();

        assertEquals(1, attempts.size());
        assertEquals(AiCallOutcome.SUCCESS, attempts.get(0).outcome(),
                "a broken tracer must not replace the outcome of the attempt");
    }

    @Test
    void aTracerThatThrowsWhileFinishingDoesNotFailTheAttempt() {
        List<AiAttemptEvent> attempts = new ArrayList<>();
        AiAttemptTracer broken = (identity, parentContext) -> (outcome, httpStatus) -> {
            throw new IllegalStateException("tracer is broken");
        };

        StepVerifier.create(executor(broken).execute(lifecycle(attempts), prepared(), 0, AiProxyAttemptEvent.Phase.PRIMARY,
                        (response, observation) -> Mono.just(new AiAttemptOutcome.Completed())))
                .expectNext(new AiAttemptOutcome.Completed())
                .verifyComplete();

        assertEquals(1, attempts.size());
        assertEquals(AiCallOutcome.SUCCESS, attempts.get(0).outcome(),
                "a broken tracer must not replace the outcome of the attempt");
    }

    @Test
    void aTransportThatThrowsSynchronouslyStillEndsTheTrace() {
        RecordingTracer tracer = new RecordingTracer();
        IllegalStateException failure = new IllegalStateException("transport refused");
        AiProxyTransport transport = request -> {
            throw failure;
        };

        StepVerifier.create(new AiAttemptExecutor(transport, tracer).execute(lifecycle(), prepared(), 0,
                        AiProxyAttemptEvent.Phase.PRIMARY, (response, observation) -> Mono.empty()))
                .expectErrorMatches(error -> error == failure)
                .verify();

        assertEquals(1, tracer.started.size());
        assertEquals(1, tracer.finished.size(),
                "a trace that was started must always be ended");
        assertEquals(AiCallOutcome.ERROR, tracer.finished.get(0).outcome);
    }

    private static AiAttemptExecutor executor(final AiAttemptTracer tracer) {
        return executor(tracer, 200);
    }

    private static AiAttemptExecutor executor(final AiAttemptTracer tracer, final int status) {
        AiProxyTransport transport = request -> Mono.just(new AiUpstreamResponse(status, Map.of(), Flux.empty()));
        return Objects.isNull(tracer) ? new AiAttemptExecutor(transport) : new AiAttemptExecutor(transport, tracer);
    }

    private static AiExecutionState.AttemptLifecycle lifecycle() {
        return lifecycle(new ArrayList<>());
    }

    private static AiExecutionState.AttemptLifecycle lifecycle(final List<AiAttemptEvent> attempts) {
        AgentRequestContext context = new AgentRequestContext("request", "llm", "selector", "rule");
        AiCallObserver observer = new AiCallObserver() {
            @Override
            public void record(final AiTerminalEvent event) {
            }

            @Override
            public void recordAttempt(final AiAttemptEvent event) {
                attempts.add(event);
            }
        };
        return new AiExecutionState.AttemptLifecycle(
                new AiExecutionState.RequestDeadline(System.nanoTime() + Duration.ofSeconds(5).toNanos()),
                new AiRequestObservation(observer, context));
    }

    private static AiPreparedExchange prepared() {
        AiUpstreamRequest request = new AiUpstreamRequest();
        request.setBody("{\"model\":\"test-model\"}".getBytes(StandardCharsets.UTF_8));
        return new AiPreparedExchange(request, AiResponseAdapter.identity(), AiProtocolResponseInspector.identity(),
                "openai-chat", "openai-chat", false, true, ShenyuAiRequest.Operation.CHAT_COMPLETION,
                true, "openai", "test-model", "test-model", false, "test-model");
    }

    private static final class RecordingTracer implements AiAttemptTracer {

        private final List<Started> started = new ArrayList<>();

        private final List<Finished> finished = new ArrayList<>();

        @Override
        public Trace start(final AiAttemptIdentity identity, final reactor.util.context.ContextView parentContext) {
            started.add(new Started(identity.attemptNumber(), identity.kind(), identity.streaming()));
            return (outcome, httpStatus) -> finished.add(new Finished(outcome, httpStatus));
        }
    }

    private static final class Started {

        private final int attemptNumber;

        private final AiAttemptEvent.Kind kind;

        private final boolean streaming;

        private Started(final int attemptNumber, final AiAttemptEvent.Kind kind, final boolean streaming) {
            this.attemptNumber = attemptNumber;
            this.kind = kind;
            this.streaming = streaming;
        }
    }

    private static final class Finished {

        private final AiCallOutcome outcome;

        private final Integer httpStatus;

        private Finished(final AiCallOutcome outcome, final Integer httpStatus) {
            this.outcome = outcome;
            this.httpStatus = httpStatus;
        }
    }
}

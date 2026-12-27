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
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptIdentity;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptTracer;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiRetrySettings;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.junit.jupiter.api.Test;
import org.springframework.core.io.buffer.DataBuffer;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.test.StepVerifier;
import reactor.util.context.ContextView;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * The native passthrough path reports its attempt to the tracer as well.
 */
class AiPassthroughTracingTest {

    @Test
    void aNativeAttemptGetsItsOwnSpanAndReportsItsOutcome() {
        final RecordingTracer tracer = new RecordingTracer();
        final AiPassthroughExecutor executor = new AiPassthroughExecutor(transport(429), retryProperties(),
                new AiRetrySettings(retryProperties()), tracer);

        StepVerifier.create(executor.forwardNative(request(), Flux.empty(), "openai-chat", observation(),
                        response -> Mono.empty()))
                .verifyComplete();

        assertEquals(1, tracer.started.size(), "the native attempt must get its own span");
        assertEquals(1, tracer.started.get(0).attemptNumber());
        assertEquals(1, tracer.finished.size(), "the span must end exactly once");
        assertEquals(AiCallOutcome.RATE_LIMITED, tracer.finished.get(0).outcome,
                "a rate limited native attempt must not be reported as a successful span");
        assertEquals(429, tracer.finished.get(0).httpStatus);
    }

    @Test
    void aNativeSpanStaysOpenUntilTheResponseWriterCompletes() {
        final RecordingTracer tracer = new RecordingTracer();
        final AiPassthroughExecutor executor = new AiPassthroughExecutor(transport(200), retryProperties(),
                new AiRetrySettings(retryProperties()), tracer);
        final Sinks.Empty<Void> bodyConsumed = Sinks.empty();
        final Sinks.Empty<Void> writerDone = Sinks.empty();
        final Mono<Void> exchange = executor.forwardNative(request(), Flux.empty(), "openai-chat", observation(),
                response -> response.getBody().then(Mono.fromRunnable(bodyConsumed::tryEmitEmpty)).then(writerDone.asMono()));

        StepVerifier.create(exchange.and(bodyConsumed.asMono()))
                .then(() -> {
                    assertEquals(Sinks.EmitResult.FAIL_TERMINATED, bodyConsumed.tryEmitEmpty());
                    assertEquals(1, tracer.started.size());
                    assertEquals(0, tracer.finished.size());
                    assertEquals(Sinks.EmitResult.OK, writerDone.tryEmitEmpty());
                })
                .verifyComplete();
        assertEquals(1, tracer.finished.size());
        assertEquals(AiCallOutcome.SUCCESS, tracer.finished.get(0).outcome);
    }

    @Test
    void aNativeAttemptWithoutATracerBehavesTheSame() {
        final AiPassthroughExecutor executor = new AiPassthroughExecutor(transport(200), retryProperties(),
                new AiRetrySettings(retryProperties()));

        StepVerifier.create(executor.forwardNative(request(), Flux.empty(), "openai-chat", observation(),
                        response -> Mono.empty()))
                .verifyComplete();
    }

    @Test
    void aNativeAttemptIsNotReportedAsSuccessfulWhenTheUpstreamFails() {
        final RecordingTracer tracer = new RecordingTracer();
        final AiProxyTransport failing = new AiProxyTransport() {
            @Override
            public Mono<AiUpstreamResponse> execute(final AiUpstreamRequest request) {
                return Mono.empty();
            }

            @Override
            public Mono<AiUpstreamResponse> prepareStreaming(final AiUpstreamRequest request, final Flux<DataBuffer> body) {
                return Mono.error(new IllegalStateException("upstream refused"));
            }
        };
        final AiPassthroughExecutor executor = new AiPassthroughExecutor(failing, retryProperties(),
                new AiRetrySettings(retryProperties()), tracer);

        StepVerifier.create(executor.forwardNative(request(), Flux.empty(), "openai-chat", observation(),
                        response -> Mono.empty()))
                .expectError(IllegalStateException.class)
                .verify();

        assertEquals(1, tracer.finished.size(), "the span must end exactly once");
        assertEquals(AiCallOutcome.ERROR, tracer.finished.get(0).outcome,
                "a failed native attempt must not be reported as a successful span");
        assertNull(tracer.finished.get(0).httpStatus, "a failed attempt carries no upstream status");
    }

    private static AiProxyTransport transport(final int status) {
        return new AiProxyTransport() {
            @Override
            public Mono<AiUpstreamResponse> execute(final AiUpstreamRequest request) {
                return Mono.just(new AiUpstreamResponse(status, Map.of(), Flux.just("{}".getBytes(StandardCharsets.UTF_8))));
            }

            @Override
            public Mono<AiUpstreamResponse> prepareStreaming(final AiUpstreamRequest request, final Flux<DataBuffer> body) {
                return Mono.just(new AiUpstreamResponse(status, Map.of(), Flux.just("{}".getBytes(StandardCharsets.UTF_8))));
            }
        };
    }

    private static AiProxyRetryProperties retryProperties() {
        return new AiProxyRetryProperties(1, 0, Duration.ZERO);
    }

    private static AiUpstreamRequest request() {
        final AiUpstreamRequest request = new AiUpstreamRequest();
        request.setUri(URI.create("https://fixture.invalid/v1/chat/completions"));
        request.setMethod("POST");
        request.setHeaders(Map.of());
        request.setBody("{}".getBytes(StandardCharsets.UTF_8));
        return request;
    }

    private static AiRequestObservation observation() {
        final AiCallObserver observer = new AiCallObserver() {
            @Override
            public void record(final AiTerminalEvent event) {
            }

            @Override
            public void recordAttempt(final AiAttemptEvent event) {
            }
        };
        return new AiRequestObservation(observer, new AgentRequestContext("request", "llm", "selector", "rule"));
    }

    private static final class RecordingTracer implements AiAttemptTracer {

        private final List<AiAttemptIdentity> started = new ArrayList<>();

        private final List<Finished> finished = new ArrayList<>();

        @Override
        public Trace start(final AiAttemptIdentity identity, final ContextView parentContext) {
            started.add(identity);
            return (outcome, httpStatus) -> finished.add(new Finished(outcome, httpStatus));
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

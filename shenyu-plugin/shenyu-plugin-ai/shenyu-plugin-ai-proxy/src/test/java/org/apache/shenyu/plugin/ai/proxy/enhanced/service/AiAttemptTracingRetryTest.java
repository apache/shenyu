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

import org.apache.shenyu.common.audit.AgentInvocationAuditBridge;
import org.apache.shenyu.common.audit.AgentInvocationAuditEvent;
import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiCallOutcome;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptIdentity;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptTracer;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import static org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyTestUtils.protocolRouteResolver;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Each attempt of one request gets its own span, and the span carries the attempt number of
 * that attempt.
 */
class AiAttemptTracingRetryTest {

    private static final String BODY = "{\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}";

    @Test
    void eachAttemptOfARetryingRequestGetsItsOwnSpan() {
        final RecordingTracer tracer = new RecordingTracer();
        final AtomicInteger calls = new AtomicInteger();
        final AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi())),
                protocolRouteResolver(),
                request -> Mono.just(new AiUpstreamResponse(calls.incrementAndGet() <= 2 ? 503 : 200, Map.of(),
                        Flux.just("{}".getBytes(StandardCharsets.UTF_8)))))
                .retryProperties(new AiProxyRetryProperties(1, 0, Duration.ZERO))
                .tracer(tracer)
                .build();

        engine.execute(BODY, config(false, "primary"), Optional.of(config(false, "fallback")),
                result -> result.getBody().then()).block();

        assertEquals(3, tracer.started.size(), "each attempt must get its own span");
        assertEquals(List.of(AiAttemptEvent.Kind.PRIMARY, AiAttemptEvent.Kind.RETRY, AiAttemptEvent.Kind.FALLBACK),
                tracer.started.stream().map(AiAttemptIdentity::kind).toList());
        assertEquals(List.of(1, 2, 3), tracer.started.stream().map(AiAttemptIdentity::attemptNumber).toList());
        assertEquals(3, tracer.finished.size(), "each span must end exactly once");
    }

    @Test
    void aRetriedAttemptReportsItsOwnOutcomeRatherThanTheSuccessOfTheRequest() {
        final RecordingTracer tracer = new RecordingTracer();
        final AtomicInteger calls = new AtomicInteger();
        final AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi())),
                protocolRouteResolver(),
                request -> Mono.just(new AiUpstreamResponse(calls.incrementAndGet() <= 2 ? 503 : 200, Map.of(),
                        Flux.just("{}".getBytes(StandardCharsets.UTF_8)))))
                .retryProperties(new AiProxyRetryProperties(1, 0, Duration.ZERO))
                .tracer(tracer)
                .build();

        engine.execute(BODY, config(false, "primary"), Optional.of(config(false, "fallback")),
                result -> result.getBody().then()).block();

        // the first two attempts saw a 503, so they are not successful spans
        assertEquals(AiCallOutcome.ERROR, tracer.finished.get(0).outcome);
        assertEquals(AiCallOutcome.ERROR, tracer.finished.get(1).outcome);
        assertEquals(503, tracer.finished.get(0).httpStatus);
        assertEquals(AiCallOutcome.SUCCESS, tracer.finished.get(2).outcome);
        assertEquals(200, tracer.finished.get(2).httpStatus);
    }

    /**
     * The tracer and the audit stream of one request describe the same attempts.
     *
     * <p>The span identity and the audit attempt record are produced by different components, so
     * nothing forces them to agree. This test pins the correlation that a consumer relies on:
     * every attempt of the request carries the same request id in both streams, the attempt
     * numbers line up one to one, the model each attempt actually resolved is the same in both
     * streams, and the logical record exists exactly once.</p>
     */
    @Test
    void theTracerAndTheAuditOfOneRequestDescribeTheSameAttempts() throws InterruptedException {
        final RecordingTracer tracer = new RecordingTracer();
        final AtomicInteger calls = new AtomicInteger();
        final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        final CountDownLatch logicalAudited = new CountDownLatch(1);
        final AgentRequestContext trusted = new AgentRequestContext("gateway-request-id", "llm", "selector", "rule");
        final AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi())),
                protocolRouteResolver(),
                request -> Mono.just(new AiUpstreamResponse(calls.incrementAndGet() <= 2 ? 503 : 200, Map.of(),
                        Flux.just("{}".getBytes(StandardCharsets.UTF_8)))))
                .retryProperties(new AiProxyRetryProperties(1, 0, Duration.ZERO))
                .tracer(tracer)
                .observer(AgentInvocationAuditBridge.ai(null, event -> {
                    audits.add(event);
                    if (AgentInvocationAuditEvent.RecordType.LOGICAL == event.getRecordType()) {
                        logicalAudited.countDown();
                    }
                }))
                .build();

        engine.execute(BODY, config(false, "primary"), Optional.of(config(false, "fallback")),
                        result -> result.getBody().then())
                .contextWrite(context -> context.put(AgentRequestContext.REACTOR_KEY, trusted))
                .block(Duration.ofSeconds(5));

        assertTrue(logicalAudited.await(5L, TimeUnit.SECONDS), "the logical audit record must be emitted");
        assertEquals(List.of(1, 2, 3), tracer.started.stream().map(AiAttemptIdentity::attemptNumber).toList(),
                "the primary, retry, and fallback spans must have distinct consecutive attempt numbers");
        // The primary and the retry both use the primary model, and only the fallback switches.
        assertEquals(List.of("primary", "primary", "fallback"),
                tracer.started.stream().map(identity -> identity.route().resolvedModel()).toList());

        final List<AgentInvocationAuditEvent> attempts = audits.stream()
                .filter(event -> AgentInvocationAuditEvent.RecordType.ATTEMPT == event.getRecordType())
                .toList();
        assertEquals(3, attempts.size(), "every attempt must produce an audit record");
        for (final AiAttemptIdentity identity : tracer.started) {
            final AgentInvocationAuditEvent attempt = attempts.stream()
                    .filter(event -> event.getAttempt().orElseThrow() == identity.attemptNumber())
                    .findFirst()
                    .orElseThrow(() -> new AssertionError("no audit record for attempt " + identity.attemptNumber()));
            assertEquals(trusted.getRequestId(), identity.request().getRequestId(),
                    "the span must carry the request id of the request it belongs to");
            assertEquals(identity.request().getRequestId(), attempt.getRequestId(),
                    "the audit record of an attempt must carry the same request id as its span");
            assertEquals(identity.route().resolvedModel(), attempt.getResolvedModel().orElseThrow(),
                    "the audit record of an attempt must carry the model the attempt actually resolved");
        }
        final List<AgentInvocationAuditEvent> logical = audits.stream()
                .filter(event -> AgentInvocationAuditEvent.RecordType.LOGICAL == event.getRecordType())
                .toList();
        assertEquals(1, logical.size(), "a request must produce exactly one logical audit record");
        assertEquals(trusted.getRequestId(), logical.get(0).getRequestId(),
                "the logical audit record must carry the request id of the request it belongs to");
    }

    private static AiCommonConfig config(final boolean streaming, final String model) {
        final AiCommonConfig config = new AiCommonConfig();
        config.setProvider("OpenAI");
        config.setBaseUrl("https://fixture.invalid");
        config.setApiKey("fixture-key");
        config.setModel(model);
        config.setStream(streaming);
        return config;
    }

    private static final class RecordingTracer implements AiAttemptTracer {

        private final List<AiAttemptIdentity> started = new ArrayList<>();

        private final List<Finished> finished = new ArrayList<>();

        @Override
        public Trace start(final AiAttemptIdentity identity, final reactor.util.context.ContextView parentContext) {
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

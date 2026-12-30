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

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ObjectNode;
import org.apache.shenyu.common.audit.AgentInvocationAuditBridge;
import org.apache.shenyu.common.audit.AgentInvocationAuditEvent;
import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.metrics.AiBudgetFacts;
import org.apache.shenyu.common.metrics.AiFallbackFacts;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.PreparedAiRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.ShenyuAiRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProtocolRequestOverrides;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocol;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiResponses;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProvider;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProviderCapabilities;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAiCompatible;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptListener;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiProxyTransport;
import org.apache.shenyu.plugin.ai.proxy.enhanced.transport.AiTransportException;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyTestUtils.protocolRouteResolver;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Retry, fallback, response adaptation and cancellation across the engine boundary.
 */
class AiProxyEngineOrchestrationTest {

    private static final String BODY = "{\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}],\"unknown\":42}";

    @Test
    void convertsResponsesAfterRetryAndFallbackWithoutSharingStreamState() throws Exception {
        List<AiUpstreamRequest> requests = new ArrayList<>();
        AiCommonConfig fallback = config(false, "fallback");
        fallback.setProvider("DeepSeek");
        fallback.setMaxTokens(23);
        AiProxyEngine engine = engine(request -> {
            requests.add(request);
            return Mono.just(requests.size() <= 2 ? response(503, Flux.just(bytes("busy"))) : response(200,
                    Flux.just(bytes("data: {\"model\":\"fallback\",\"choices\":[{\"index\":0,\"delta\":{\"content\":\"ok\"},\"finish_reason\":\"stop\"}]}\n\n"))));
        });
        AiCommonConfig primary = config(false, "main");
        primary.setProtocol(OpenAiResponses.NAME);
        List<String> received = new ArrayList<>();
        String requestBody = "{\"input\":\"hi\",\"stream\":true,\"fallbackConfig\":{\"target\":\"backup\"}}";
        JsonNode payload = new ObjectMapper().readTree(requestBody);
        StepVerifier.create(engine.execute(requestBody, payload, primary, Optional.of(fallback),
                response -> consume(response, received))).verifyComplete();
        assertEquals(3, requests.size());
        assertEquals("backup", payload.at("/fallbackConfig/target").asText());
        assertArrayEquals(requests.get(0).getBody(), requests.get(1).getBody());
        String body = new String(requests.get(2).getBody(), StandardCharsets.UTF_8);
        assertFalse(body.contains("fallbackConfig"));
        assertTrue(body.contains("\"model\":\"fallback\""));
        assertTrue(body.contains("\"max_tokens\":23"));
        assertFalse(body.contains("max_completion_tokens"));
        assertEquals(1, received.stream().filter(event -> event.startsWith("event: response.created\n")).count());
        assertEquals(1, received.stream().filter(event -> event.startsWith("event: response.completed\n")).count());
    }

    @Test
    void fallbackUsesTheParsedPayloadSnapshotFromSubscription() throws Exception {
        final ObjectMapper mapper = new ObjectMapper();
        JsonNode payload = mapper.readTree(BODY);
        List<AiUpstreamRequest> requests = new ArrayList<>();
        AiProxyEngine engine = engine(request -> {
            requests.add(request);
            if (requests.size() == 1) {
                ((ObjectNode) payload.at("/messages/0")).put("content", "changed");
                return Mono.just(response(503, Flux.just(bytes("busy"))));
            }
            return Mono.just(response(200, Flux.just(bytes("ok"))));
        }, new AiProxyRetryProperties(0, 0, Duration.ZERO));

        StepVerifier.create(engine.execute(BODY, payload, config(false, "main"), Optional.of(config(false, "fallback")),
                response -> response.getBody().then())).verifyComplete();

        assertEquals(2, requests.size());
        JsonNode primary = mapper.readTree(requests.get(0).getBody());
        JsonNode fallback = mapper.readTree(requests.get(1).getBody());
        assertEquals("main", primary.get("model").asText());
        assertEquals("fallback", fallback.get("model").asText());
        assertEquals("hi", primary.at("/messages/0/content").asText());
        assertEquals(primary.get("messages"), fallback.get("messages"));
        assertEquals("changed", payload.at("/messages/0/content").asText());
    }

    @Test
    void doesNotRetryResponsesAfterAConvertedEvent() {
        AtomicInteger calls = new AtomicInteger();
        List<String> received = new ArrayList<>();
        AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            return Mono.just(response(200, Flux.just(bytes("data: {\"choices\":[{\"index\":0,\"delta\":{\"content\":\"first\"}}]}\n\n"))
                    .concatWith(Flux.error(networkFailure()))));
        });
        AiCommonConfig primary = config(true, "main");
        primary.setProvider("DeepSeek");
        primary.setProtocol(OpenAiResponses.NAME);
        StepVerifier.create(engine.execute("{\"input\":\"hi\",\"stream\":true}", primary, Optional.of(config(true, "fallback")),
                response -> consume(response, received))).expectError(AiProxyException.class).verify();
        assertEquals(1, calls.get());
        assertTrue(received.stream().anyMatch(event -> event.startsWith("event: response.created\n")));
        assertTrue(received.stream().noneMatch(event -> event.startsWith("event: response.completed\n")));
    }

    @Test
    void normalRequestsRetryThreeTimesAndPreserveTheFinalErrorBody() {
        AtomicInteger calls = new AtomicInteger();
        List<String> received = new ArrayList<>();
        AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            return Mono.just(response(503, Flux.just(bytes("upstream unavailable"))));
        });
        StepVerifier.create(engine.execute(BODY, config(false, "main"), Optional.empty(), response -> {
            assertEquals(503, response.getStatusCode());
            assertEquals(List.of("kept"), response.getHeaders().get("X-Upstream"));
            return consume(response, received);
        })).verifyComplete();
        assertEquals(4, calls.get());
        assertEquals(List.of("upstream unavailable"), received);
    }

    @Test
    void configuredRetryCountsControlPrimaryAttempts() {
        AtomicInteger nonStreamingCalls = new AtomicInteger();
        AiProxyEngine nonStreamingEngine = engine(request -> {
            nonStreamingCalls.incrementAndGet();
            return Mono.just(response(503, Flux.just(bytes("unavailable"))));
        }, new AiProxyRetryProperties(2, 0, Duration.ZERO));

        StepVerifier.create(nonStreamingEngine.execute(BODY, config(false, "main"), Optional.empty(),
                response -> response.getBody().then())).verifyComplete();
        assertEquals(3, nonStreamingCalls.get());

        AtomicInteger streamingCalls = new AtomicInteger();
        AiProxyEngine streamingEngine = engine(request -> {
            streamingCalls.incrementAndGet();
            return Mono.error(networkFailure());
        }, new AiProxyRetryProperties(2, 0, Duration.ZERO));

        StepVerifier.create(streamingEngine.execute(BODY, config(true, "main"), Optional.empty(),
                response -> response.getBody().then())).expectError(AiTransportException.class).verify();
        assertEquals(1, streamingCalls.get());
    }

    @Test
    void nonStreamingRetriesUseExponentialBackoff() {
        AtomicInteger calls = new AtomicInteger();
        AiProxyEngine engine = engine(request -> {
            int attempt = calls.incrementAndGet();
            return Mono.just(attempt < 4
                    ? response(503, Flux.just(bytes("unavailable")))
                    : response(200, Flux.just(bytes("ok"))));
        }, noJitterRetryProperties());

        StepVerifier.withVirtualTime(() -> engine.execute(BODY, config(false, "main"), Optional.empty(),
                        response -> response.getBody().then()))
                .expectSubscription()
                .then(() -> assertEquals(1, calls.get()))
                .thenAwait(Duration.ofMillis(999))
                .then(() -> assertEquals(1, calls.get()))
                .thenAwait(Duration.ofMillis(1))
                .then(() -> assertEquals(2, calls.get()))
                .thenAwait(Duration.ofSeconds(2))
                .then(() -> assertEquals(3, calls.get()))
                .thenAwait(Duration.ofSeconds(4))
                .then(() -> assertEquals(4, calls.get()))
                .verifyComplete();
    }

    @Test
    void nonStreamingRetryAfterOverridesBackoffWithinTheSharedDeadline() {
        AtomicInteger calls = new AtomicInteger();
        AiProxyEngine engine = engine(request -> {
            int attempt = calls.incrementAndGet();
            return Mono.just(attempt == 1
                    ? response(429, Map.of("Retry-After", List.of("2")), Flux.just(bytes("busy")))
                    : response(200, Flux.just(bytes("ok"))));
        }, retryProperties(Duration.ofMillis(10), Duration.ofMinutes(1)));

        StepVerifier.withVirtualTime(() -> engine.execute(BODY, config(false, "main"), Optional.empty(),
                        response -> response.getBody().then()))
                .expectSubscription()
                .then(() -> assertEquals(1, calls.get()))
                .thenAwait(Duration.ofMillis(9))
                .then(() -> assertEquals(1, calls.get()))
                .thenAwait(Duration.ofMillis(1).plus(Duration.ofSeconds(2)))
                .then(() -> assertEquals(2, calls.get()))
                .verifyComplete();
    }

    @Test
    void sharedDeadlineStopsRetriesAndFallback() {
        AtomicInteger calls = new AtomicInteger();
        List<AiProxyAttemptEvent> events = new ArrayList<>();
        AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            return Mono.just(response(503, Flux.just(bytes("busy"))));
        }, retryProperties(Duration.ofMillis(100), Duration.ofMillis(50)), events::add);

        StepVerifier.create(engine.execute(BODY, config(false, "main"),
                        Optional.of(config(false, "fallback")), response -> response.getBody().then()))
                .expectErrorSatisfies(error -> assertEquals("AI proxy request deadline exceeded before retry",
                        assertInstanceOf(AiProxyException.class, error).getMessage()))
                .verify(Duration.ofSeconds(3));
        assertEquals(1, calls.get());
        assertEquals(List.of(new AiProxyAttemptEvent(events.get(0).invocationId(), 0,
                AiProxyAttemptEvent.Phase.PRIMARY,
                AiProxyAttemptEvent.Reason.REQUEST_DEADLINE_EXCEEDED, null)), events);
    }

    @Test
    void fallbackUsesOnlyTheRemainingRequestBudgetAndAuditsBothAttempts() {
        // The shared budget is the engine-local deadline: it starts when the engine starts
        // timing the request, not at the admission layer of #7931. The transport is simulated
        // and the audit is collected in memory, so this proves the budget arithmetic and the
        // cancellation of the started fallback, not a real upstream cancellation, a persisted
        // audit record or a billing settlement.
        final Duration sharedBudget = Duration.ofMillis(5000);
        // The primary consumes most of the shared budget and then fails, which leaves the
        // fallback a remainder of the shared budget instead of a budget of its own.
        final Duration primaryWork = Duration.ofMillis(3000);
        // The response comes after the remaining budget but before a fresh full budget
        // would expire, so resetting the attempt timeout would let this request succeed.
        final Duration fallbackResponseDelay = Duration.ofMillis(3500);
        final AtomicInteger calls = new AtomicInteger();
        final AtomicBoolean fallbackCancelled = new AtomicBoolean();
        final List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        final AgentRequestContext requestContext = new AgentRequestContext("shared-budget", "llm", "selector", "rule");
        final AiProxyRetryProperties settings = new AiProxyRetryProperties(0, 0, Duration.ZERO);
        settings.setRequestDeadline(sharedBudget);
        final AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi())), protocolRouteResolver(), request -> {
                    if (calls.incrementAndGet() == 1) {
                        return Mono.delay(primaryWork).thenReturn(response(503, Flux.just(bytes("busy"))));
                    }
                    return Mono.delay(fallbackResponseDelay)
                            .thenReturn(response(200, Flux.just(bytes("too late"))))
                            .doOnCancel(() -> fallbackCancelled.set(true));
                })
                .retryProperties(settings)
                .observer(AgentInvocationAuditBridge.ai(null, audits::add))
                .build();

        // Virtual time would advance the delays but not the deadline's monotonic clock.
        // The two-second admission margin leaves room for real scheduler delays.
        StepVerifier.create(engine.execute(BODY, config(false, "main"), Optional.of(config(false, "fallback")),
                        result -> result.getBody().then())
                        .contextWrite(context -> context.put(AgentRequestContext.REACTOR_KEY, requestContext)))
                .expectErrorSatisfies(error -> assertEquals("AI proxy request deadline exceeded", error.getMessage()))
                .verify(Duration.ofSeconds(15));

        assertEquals(2, calls.get(), "only primary and fallback should start");
        assertTrue(fallbackCancelled.get(), "the shared deadline must cancel the active fallback");
        await().atMost(Duration.ofSeconds(10)).until(() -> audits.stream()
                .anyMatch(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.LOGICAL));
        assertEquals(3, audits.size(), "two actual attempts and one logical terminal");
        assertTrue(audits.stream().allMatch(event -> requestContext.getRequestId().equals(event.getRequestId())));
        final AgentInvocationAuditEvent primary = audits.stream()
                .filter(event -> event.getAttempt().equals(Optional.of(1))).findFirst().orElseThrow();
        assertEquals(Optional.of(503), primary.getHttpStatus());
        assertTrue(primary.getFallbackFacts().isEmpty());
        final AgentInvocationAuditEvent fallback = audits.stream()
                .filter(event -> event.getAttempt().equals(Optional.of(2))).findFirst().orElseThrow();
        final AiBudgetFacts budget = fallback.getBudgetFacts().orElseThrow();
        assertEquals(sharedBudget.toMillis(), budget.timeoutBudgetMillis());
        // The fallback is admitted against what the shared budget left, never against a fresh
        // budget of its own. The primary delays at least its own duration, so the remainder
        // can never exceed the part of the shared budget the primary did not use, and a slower
        // scheduler only shrinks it further.
        assertTrue(budget.remainingBudgetMillis() > 0L,
                "the fallback was admitted against a live deadline, so budget was left");
        assertTrue(budget.remainingBudgetMillis() <= sharedBudget.minus(primaryWork).toMillis(),
                "the fallback must report the remainder of the shared budget, not a fresh one");
        assertEquals("TIMEOUT", fallback.getOutcome());
        final AiFallbackFacts transition = fallback.getFallbackFacts().orElseThrow();
        assertEquals("main", transition.fromModel());
        assertEquals("fallback", transition.toModel());
        assertEquals(AiFallbackFacts.Reason.UPSTREAM_STATUS, transition.reason());
        final AgentInvocationAuditEvent logical = audits.stream()
                .filter(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.LOGICAL).findFirst().orElseThrow();
        assertEquals(Optional.of(0), logical.getRetryCount());
        assertEquals("TIMEOUT", logical.getOutcome());
        assertEquals(budget, logical.getBudgetFacts().orElseThrow());
    }

    @Test
    void retryDelayedPastTheSharedDeadlineDoesNotStartUpstream() {
        AtomicInteger calls = new AtomicInteger();
        List<AiProxyAttemptEvent> events = new ArrayList<>();
        Duration backoff = Duration.ofMillis(25);
        Duration requestDeadline = Duration.ofMillis(500);
        AiProxyEngine engine = engine(request -> calls.incrementAndGet() == 1
                        ? Mono.just(response(503, Flux.just(bytes("busy"))))
                        : Mono.just(response(200, Flux.just(bytes("ok")))),
                retryProperties(backoff, requestDeadline), events::add);

        StepVerifier.withVirtualTime(() -> engine.execute(BODY, config(false, "main"), Optional.empty(),
                        response -> response.getBody().then()))
                .expectSubscription()
                .then(() -> {
                    assertEquals(AiProxyAttemptEvent.Reason.RETRY_STATUS, events.get(0).reason());
                    // Hold the virtual backoff timer while the engine's monotonic deadline elapses.
                    long queuedAt = System.nanoTime();
                    await().pollInterval(Duration.ofMillis(25)).atMost(requestDeadline.plusSeconds(1))
                            .until(() -> System.nanoTime() - queuedAt >= requestDeadline.toNanos());
                })
                .thenAwait(backoff)
                .expectErrorSatisfies(error -> assertEquals("AI proxy request deadline exceeded before attempt",
                        assertInstanceOf(AiProxyException.class, error).getMessage()))
                .verify(Duration.ofSeconds(8));
        assertEquals(1, calls.get());
        String invocationId = events.get(0).invocationId();
        assertEquals(List.of(
                new AiProxyAttemptEvent(invocationId, 0, AiProxyAttemptEvent.Phase.PRIMARY, AiProxyAttemptEvent.Reason.RETRY_STATUS, null),
                new AiProxyAttemptEvent(invocationId, 0, AiProxyAttemptEvent.Phase.PRIMARY, AiProxyAttemptEvent.Reason.REQUEST_DEADLINE_EXCEEDED, null)), events);
    }

    @Test
    void excessiveRetryAfterDoesNotRetryEarlierThanTheUpstreamHint() {
        AtomicInteger calls = new AtomicInteger();
        AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            return Mono.just(response(429, Map.of("Retry-After", List.of("999")), Flux.just(bytes("busy"))));
        }, retryProperties(Duration.ZERO, Duration.ofMinutes(1)));

        StepVerifier.create(engine.execute(BODY, config(false, "main"), Optional.empty(),
                        response -> response.getBody().then()))
                .expectErrorSatisfies(error -> assertEquals("AI upstream returned HTTP 429",
                        assertInstanceOf(RuntimeException.class, error).getMessage()))
                .verify(Duration.ofSeconds(3));
        assertEquals(1, calls.get());
    }

    @Test
    void ambiguousTransportFailuresDoNotReplayToolBearingRequests() {
        AtomicInteger calls = new AtomicInteger();
        AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            return Mono.error(transportFailure(AiTransportException.Kind.RESPONSE_HEADER_TIMEOUT));
        }, retryProperties(Duration.ZERO, Duration.ofMinutes(1)));

        StepVerifier.create(engine.execute("{\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}],\"tools\":[{\"type\":\"function\"}]}",
                        config(true, "main"), Optional.of(config(true, "fallback")), response -> response.getBody().then()))
                .expectErrorSatisfies(error -> assertEquals(AiTransportException.Kind.RESPONSE_HEADER_TIMEOUT,
                        assertInstanceOf(AiTransportException.class, error).getKind()))
                .verify();
        assertEquals(1, calls.get());
    }

    @Test
    void cancellationDuringRetryDelayDoesNotStartTheNextAttempt() {
        AtomicInteger calls = new AtomicInteger();
        AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            return Mono.just(response(503, Flux.just(bytes("busy"))));
        }, retryProperties(Duration.ofSeconds(1), Duration.ofMinutes(1)));

        StepVerifier.create(engine.execute(BODY, config(false, "main"), Optional.empty(),
                        response -> response.getBody().then()))
                .expectSubscription()
                .thenAwait(Duration.ofMillis(20))
                .thenCancel()
                .verify(Duration.ofSeconds(2));
        assertEquals(1, calls.get());
    }

    @Test
    void attemptListenerReceivesBoundedIdentityAndReasons() {
        AtomicInteger calls = new AtomicInteger();
        List<AiProxyAttemptEvent> events = new ArrayList<>();
        AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"))),
                protocolRouteResolver(), request -> {
                    int attempt = calls.incrementAndGet();
                    return attempt == 1
                            ? Mono.just(response(429, Map.of("Retry-After", List.of("1")), Flux.just(bytes("busy"))))
                            : Mono.just(response(200, Flux.just(bytes("ok"))));
                })
                .retryProperties(retryProperties(Duration.ZERO, Duration.ofMinutes(1)))
                .attemptListener(events::add)
                .build();

        StepVerifier.create(engine.execute(BODY, config(false, "main"), Optional.empty(),
                response -> response.getBody().then())).verifyComplete();
        String invocationId = events.get(0).invocationId();
        assertEquals(List.of(
                new AiProxyAttemptEvent(invocationId, 0, AiProxyAttemptEvent.Phase.PRIMARY,
                        AiProxyAttemptEvent.Reason.RETRY_STATUS, Duration.ofSeconds(1)),
                new AiProxyAttemptEvent(invocationId, 1, AiProxyAttemptEvent.Phase.PRIMARY,
                        AiProxyAttemptEvent.Reason.COMPLETED, null)), events);
    }

    @Test
    void attemptEventsReuseTheInstalledLogicalRequestId() {
        List<AiProxyAttemptEvent> events = new ArrayList<>();
        AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                        new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"))),
                        protocolRouteResolver(), request -> Mono.just(response(200, Flux.just(bytes("ok")))))
                .retryProperties(retryProperties(Duration.ZERO, Duration.ofMinutes(1)))
                .attemptListener(events::add)
                .build();
        AgentRequestContext context = new AgentRequestContext("gateway-request-id", "llm", "selector", "rule");

        StepVerifier.create(engine.execute(BODY, config(false, "main"), Optional.empty(),
                                response -> response.getBody().then())
                        .contextWrite(view -> view.put(AgentRequestContext.REACTOR_KEY, context)))
                .verifyComplete();

        assertFalse(events.isEmpty());
        assertTrue(events.stream().allMatch(event -> "gateway-request-id".equals(event.invocationId())));
    }

    @Test
    void installedRequestIdSurvivesRetryAndFallbackWithDistinctAttemptIndexes() {
        List<AiProxyAttemptEvent> events = new ArrayList<>();
        AiProxyRetryProperties properties = retryProperties(Duration.ZERO, Duration.ofMinutes(1));
        properties.setMaxRetries(1);
        AtomicInteger primaryCalls = new AtomicInteger();
        AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                        new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"))),
                        protocolRouteResolver(), request -> {
                            String body = new String(request.getBody(), StandardCharsets.UTF_8);
                            if (body.contains("\"model\":\"fallback\"")) {
                                return Mono.just(response(200, Flux.just(bytes("ok"))));
                            }
                            primaryCalls.incrementAndGet();
                            return Mono.just(response(429, Flux.just(bytes("busy"))));
                        })
                .retryProperties(properties)
                .attemptListener(events::add)
                .build();
        AgentRequestContext context = new AgentRequestContext("gateway-request-id", "llm", "selector", "rule");

        StepVerifier.create(engine.execute(BODY, config(false, "main"), Optional.of(config(false, "fallback")),
                                response -> response.getBody().then())
                        .contextWrite(view -> view.put(AgentRequestContext.REACTOR_KEY, context)))
                .verifyComplete();

        assertEquals(2, primaryCalls.get());
        assertEquals(List.of(
                new AiProxyAttemptEvent("gateway-request-id", 0, AiProxyAttemptEvent.Phase.PRIMARY,
                        AiProxyAttemptEvent.Reason.RETRY_STATUS, null),
                new AiProxyAttemptEvent("gateway-request-id", 1, AiProxyAttemptEvent.Phase.PRIMARY,
                        AiProxyAttemptEvent.Reason.FALLBACK_STATUS, null),
                new AiProxyAttemptEvent("gateway-request-id", 2, AiProxyAttemptEvent.Phase.FALLBACK,
                        AiProxyAttemptEvent.Reason.COMPLETED, null)), events);
    }

    @Test
    void fallbackAttemptsKeepThePrimaryAttemptIndexSequence() {
        List<AiProxyAttemptEvent> events = new ArrayList<>();
        AiProxyRetryProperties properties = retryProperties(Duration.ZERO, Duration.ofMinutes(1));
        properties.setMaxRetries(0);
        AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"))),
                protocolRouteResolver(), request -> {
                    String body = new String(request.getBody(), StandardCharsets.UTF_8);
                    return body.contains("\"model\":\"fallback\"")
                            ? Mono.just(response(200, Flux.just(bytes("fallback response"))))
                            : Mono.just(response(429, Flux.just(bytes("busy"))));
                })
                .retryProperties(properties)
                .attemptListener(events::add)
                .build();

        StepVerifier.create(engine.execute(BODY, config(false, "main"),
                        Optional.of(config(false, "fallback")), response -> response.getBody().then()))
                .verifyComplete();
        String invocationId = events.get(0).invocationId();
        assertEquals(List.of(
                new AiProxyAttemptEvent(invocationId, 0, AiProxyAttemptEvent.Phase.PRIMARY,
                        AiProxyAttemptEvent.Reason.FALLBACK_STATUS, null),
                new AiProxyAttemptEvent(invocationId, 1, AiProxyAttemptEvent.Phase.FALLBACK,
                        AiProxyAttemptEvent.Reason.COMPLETED, null)), events);
    }

    @Test
    void providerDeclaredFallbackReplaySafetyComesFromTheFallbackProvider() {
        AtomicInteger calls = new AtomicInteger();
        AtomicBoolean fallbackDeclaredSafe = new AtomicBoolean();
        AiProxyProvider fallbackProvider = new AiProxyProvider() {
            @Override
            public String name() {
                return "unsafe-fallback";
            }

            @Override
            public PreparedAiRequest prepareRequest(final ShenyuAiRequest request, final AiCommonConfig config) {
                return PreparedAiRequest.identity(new AiUpstreamRequest());
            }

            @Override
            public AiProviderCapabilities capabilities() {
                AiProviderCapabilities chat = AiProviderCapabilities.chat();
                return fallbackDeclaredSafe.get()
                        ? AiProviderCapabilities.chat()
                        : new AiProviderCapabilities(chat.protocolBindings(), chat.operations(), chat.features());
            }
        };
        AiCommonConfig fallbackConfig = config(false, "fallback");
        fallbackConfig.setProvider("unsafe-fallback");
        AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi(), fallbackProvider)),
                protocolRouteResolver(), request -> {
                    calls.incrementAndGet();
                    return Mono.just(response(429, Flux.just(bytes("busy"))));
                })
                .retryProperties(retryProperties(Duration.ZERO, Duration.ofMinutes(1)))
                .build();

        AiProxyRetryProperties properties = retryProperties(Duration.ZERO, Duration.ofMinutes(1));
        properties.getReplay().setResponseStatus(AiProxyRetryProperties.ReplayMode.PROVIDER_DECLARED);
        final AiProxyEngine providerDeclaredEngine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi(), fallbackProvider)),
                protocolRouteResolver(), request -> {
                    calls.incrementAndGet();
                    return Mono.just(response(429, Flux.just(bytes("busy"))));
                })
                .retryProperties(properties)
                .build();

        StepVerifier.create(engine.execute(BODY, config(false, "main"), Optional.of(fallbackConfig),
                        response -> response.getBody().then()))
                .verifyComplete();
        assertEquals(5, calls.get());

        fallbackDeclaredSafe.set(true);
        StepVerifier.create(providerDeclaredEngine.execute(BODY, config(false, "main"), Optional.of(fallbackConfig),
                        response -> response.getBody().then()))
                .verifyComplete();
        assertEquals(10, calls.get());
    }

    @Test
    void streamingRetriesOnceAndRebuildsFallbackUsingItsProviderConfiguration() {
        List<AiUpstreamRequest> requests = new ArrayList<>();
        AiCommonConfig fallback = config(false, "fallback");
        fallback.setProvider("DeepSeek");
        fallback.setBaseUrl("https://fallback.example/v1");
        fallback.setApiKey("fallback-key");
        fallback.setTemperature(0.7);
        fallback.setMaxTokens(23);
        List<String> received = new ArrayList<>();
        AiProxyEngine engine = engine(request -> {
            requests.add(request);
            return Mono.just(requests.size() <= 2 ? response(429, Flux.just(bytes("busy")))
                    : response(200, Flux.just(bytes("data: {\"vendor\":true}\n\n"))));
        });
        StepVerifier.create(engine.execute(BODY, config(true, "main"), Optional.of(fallback), response -> consume(response, received))).verifyComplete();
        assertEquals(3, requests.size());
        AiUpstreamRequest retried = requests.get(2);
        assertEquals("https://fallback.example/v1/chat/completions", retried.getUri().toString());
        assertEquals(List.of("Bearer fallback-key"), retried.getHeaders().get("Authorization"));
        String json = new String(retried.getBody(), StandardCharsets.UTF_8);
        assertTrue(json.contains("fallback"));
        assertTrue(json.contains("\"temperature\":0.7"));
        assertTrue(json.contains("\"max_tokens\":23"));
        assertTrue(json.contains("\"unknown\":42"));
        assertTrue(json.contains("\"stream\":true"));
        assertEquals(List.of("data: {\"vendor\":true}\n\n", "data: [DONE]\n\n"), received);
    }

    @ParameterizedTest
    @ValueSource(ints = {400, 401, 403, 404, 408, 422})
    void clientErrorsAreForwardedWithoutRetryOrFallback(final int status) {
        AtomicInteger calls = new AtomicInteger();
        List<String> received = new ArrayList<>();
        AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            return Mono.just(response(status, Flux.just(bytes("client error"))));
        });

        StepVerifier.create(engine.execute(BODY, config(false, "main"), Optional.of(config(false, "fallback")), response -> {
            assertEquals(status, response.getStatusCode());
            assertEquals(List.of("kept"), response.getHeaders().get("X-Upstream"));
            return consume(response, received);
        })).verifyComplete();

        assertEquals(1, calls.get());
        assertEquals(List.of("client error"), received);
    }

    @ParameterizedTest
    @ValueSource(ints = {429, 500, 502, 503, 504, 599})
    void retryableStatusesRetryBeforeUsingFallback(final int status) {
        AtomicInteger primaryCalls = new AtomicInteger();
        AtomicInteger fallbackCalls = new AtomicInteger();
        List<String> received = new ArrayList<>();
        AiProxyEngine engine = engine(request -> {
            String requestBody = new String(request.getBody(), StandardCharsets.UTF_8);
            if (requestBody.contains("\"model\":\"fallback\"")) {
                fallbackCalls.incrementAndGet();
                return Mono.just(response(200, Flux.just(bytes("fallback response"))));
            }
            primaryCalls.incrementAndGet();
            return Mono.just(response(status, Flux.just(bytes("retryable error"))));
        });

        StepVerifier.create(engine.execute(BODY, config(false, "main"), Optional.of(config(false, "fallback")),
                response -> consume(response, received))).verifyComplete();

        assertEquals(4, primaryCalls.get());
        assertEquals(1, fallbackCalls.get());
        assertEquals(List.of("fallback response"), received);
    }

    @Test
    void retriesTransportFailuresBeforeAnyOutput() {
        AtomicInteger calls = new AtomicInteger();
        List<String> received = new ArrayList<>();
        AiProxyEngine engine = engine(request -> Mono.just(response(200,
                calls.incrementAndGet() == 1 ? Flux.error(networkFailure()) : Flux.just(bytes("data: {\"ok\":true}\n\n")))));
        StepVerifier.create(engine.execute(BODY, config(true, "main"), Optional.empty(), response -> consume(response, received))).verifyComplete();
        assertEquals(2, calls.get());
        assertEquals(List.of("data: {\"ok\":true}\n\n", "data: [DONE]\n\n"), received);
    }

    @ParameterizedTest
    @CsvSource({
        "CONNECT_TIMEOUT, 2",
        "RESPONSE_HEADER_TIMEOUT, 2",
        "STREAM_IDLE_TIMEOUT, 2",
        "STREAM_DURATION_TIMEOUT, 1",
        "RESPONSE_TOO_LARGE, 1",
        "DNS_FAILURE, 1",
        "TLS_FAILURE, 1",
        "CONNECTION_RESET, 2",
        "IO_FAILURE, 2",
        "UNKNOWN, 1"
    })
    void transportFailuresFollowTheRetryWhitelist(final AiTransportException.Kind kind, final int expectedCalls) {
        AtomicInteger calls = new AtomicInteger();
        AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            return Mono.error(transportFailure(kind));
        });

        StepVerifier.create(engine.execute(BODY, config(true, "main"), Optional.empty(), response -> response.getBody().then()))
                .expectErrorSatisfies(error -> assertEquals(kind,
                        assertInstanceOf(AiTransportException.class, error).getKind()))
                .verify();

        assertEquals(expectedCalls, calls.get());
    }

    @ParameterizedTest
    @CsvSource({
        "CONNECT_TIMEOUT, 2, true",
        "RESPONSE_HEADER_TIMEOUT, 2, true",
        "STREAM_IDLE_TIMEOUT, 2, false",
        "STREAM_DURATION_TIMEOUT, 1, false",
        "RESPONSE_TOO_LARGE, 1, true",
        "DNS_FAILURE, 1, false",
        "TLS_FAILURE, 1, false",
        "CONNECTION_RESET, 2, true",
        "IO_FAILURE, 2, true",
        "UNKNOWN, 1, false"
    })
    void transportFailuresFollowTheFallbackWhitelist(final AiTransportException.Kind kind,
                                                      final int expectedPrimaryCalls,
                                                      final boolean fallbackExpected) {
        AtomicInteger primaryCalls = new AtomicInteger();
        AtomicInteger fallbackCalls = new AtomicInteger();
        AiProxyEngine engine = engine(request -> {
            String requestBody = new String(request.getBody(), StandardCharsets.UTF_8);
            if (requestBody.contains("\"model\":\"fallback\"")) {
                fallbackCalls.incrementAndGet();
                return Mono.just(response(200, Flux.just(bytes("fallback response"))));
            }
            primaryCalls.incrementAndGet();
            return Mono.error(transportFailure(kind));
        });

        Mono<Void> execution = engine.execute(BODY, config(true, "main"), Optional.of(config(true, "fallback")),
                response -> response.getBody().then());
        if (fallbackExpected) {
            StepVerifier.create(execution).verifyComplete();
        } else {
            StepVerifier.create(execution)
                    .expectErrorSatisfies(error -> assertEquals(kind,
                            assertInstanceOf(AiTransportException.class, error).getKind()))
                    .verify();
        }

        assertEquals(expectedPrimaryCalls, primaryCalls.get());
        assertEquals(fallbackExpected ? 1 : 0, fallbackCalls.get());
    }

    @Test
    void responseTooLargeDoesNotRetryTheSameProvider() {
        AtomicInteger calls = new AtomicInteger();
        AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            return Mono.error(responseTooLargeFailure());
        });

        StepVerifier.create(engine.execute(BODY, config(false, "main"), Optional.empty(), response -> response.getBody().then()))
                .expectErrorSatisfies(error -> assertEquals(AiTransportException.Kind.RESPONSE_TOO_LARGE,
                        assertInstanceOf(AiTransportException.class, error).getKind()))
                .verify();
        assertEquals(1, calls.get());
    }

    @Test
    void responseTooLargeCanUseConfiguredFallback() {
        AtomicInteger calls = new AtomicInteger();
        AtomicBoolean fallbackUsed = new AtomicBoolean();
        AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            String requestBody = new String(request.getBody(), StandardCharsets.UTF_8);
            if (!requestBody.contains("\"model\":\"fallback\"")) {
                return Mono.error(responseTooLargeFailure());
            }
            fallbackUsed.set(true);
            return Mono.just(response(200, Flux.just(bytes("fallback response"))));
        });

        StepVerifier.create(engine.execute(BODY, config(false, "main"), Optional.of(config(false, "fallback")),
                response -> response.getBody().then())).verifyComplete();
        assertEquals(2, calls.get());
        assertTrue(fallbackUsed.get());
    }

    @Test
    void responseTooLargeHonorsNeverReplayPolicyForToolBearingRequests() {
        AtomicInteger calls = new AtomicInteger();
        AiProxyRetryProperties properties = noJitterRetryProperties();
        properties.getReplay().setAmbiguousTransport(AiProxyRetryProperties.ReplayMode.NEVER);
        properties.getReplay().setDefiniteTransport(AiProxyRetryProperties.ReplayMode.NEVER);
        AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            return Mono.error(responseTooLargeFailure());
        }, properties);
        String toolBody = "{\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}],"
                + "\"tools\":[{\"type\":\"function\",\"function\":{\"name\":\"lookup\"}}],"
                + "\"tool_choice\":\"auto\"}";

        StepVerifier.create(engine.execute(toolBody, config(false, "main"), Optional.of(config(false, "fallback")),
                response -> response.getBody().then()))
                .expectErrorSatisfies(error -> assertEquals(AiTransportException.Kind.RESPONSE_TOO_LARGE,
                        assertInstanceOf(AiTransportException.class, error).getKind()))
                .verify();
        assertEquals(1, calls.get());
    }

    @Test
    void streamIdleTimeoutHonorsConservativePolicyForToolBearingRequests() {
        AtomicInteger calls = new AtomicInteger();
        AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            return Mono.error(transportFailure(AiTransportException.Kind.STREAM_IDLE_TIMEOUT));
        }, noJitterRetryProperties());
        String toolBody = "{\"stream\":true,\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}],"
                + "\"tools\":[{\"type\":\"function\",\"function\":{\"name\":\"lookup\"}}],"
                + "\"tool_choice\":\"auto\"}";

        StepVerifier.create(engine.execute(toolBody, config(true, "main"), Optional.empty(),
                response -> response.getBody().then()))
                .expectErrorSatisfies(error -> assertEquals(AiTransportException.Kind.STREAM_IDLE_TIMEOUT,
                        assertInstanceOf(AiTransportException.class, error).getKind()))
                .verify();
        assertEquals(1, calls.get());
    }

    @Test
    void neverRetriesOrFallsBackAfterBodyEmission() {
        AtomicInteger calls = new AtomicInteger();
        List<String> received = new ArrayList<>();
        List<AiProxyAttemptEvent> events = new ArrayList<>();
        AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"))),
                protocolRouteResolver(), request -> {
                    calls.incrementAndGet();
                    return Mono.just(response(200,
                            Flux.just(bytes("data: {\"first\":true}\n\n")).concatWith(Flux.error(networkFailure()))));
                })
                .retryProperties(retryProperties(Duration.ZERO, Duration.ofMinutes(1)))
                .attemptListener(events::add)
                .build();
        StepVerifier.create(engine.execute(BODY, config(true, "main"), Optional.of(config(true, "fallback")), response -> consume(response, received)))
                .expectError(AiTransportException.class).verify();
        assertEquals(1, calls.get());
        assertEquals(List.of("data: {\"first\":true}\n\n"), received);
        assertEquals(List.of(new AiProxyAttemptEvent(events.get(0).invocationId(), 0,
                AiProxyAttemptEvent.Phase.PRIMARY, AiProxyAttemptEvent.Reason.OUTPUT_COMMITTED, null)), events);
    }

    @Test
    void fallbackFailureDoesNotRestartThePrimary() {
        AtomicInteger calls = new AtomicInteger();
        AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            return Mono.error(networkFailure());
        });
        StepVerifier.create(engine.execute(BODY, config(true, "main"), Optional.of(config(true, "fallback")), response -> response.getBody().then()))
                .expectError(AiTransportException.class).verify();
        assertEquals(3, calls.get());
    }

    @Test
    void cancellationBeforeAndAfterTheFirstEventReachesTheActiveTransport() {
        for (boolean firstEvent : List.of(false, true)) {
            AtomicBoolean cancelled = new AtomicBoolean();
            Flux<byte[]> upstream = (firstEvent ? Flux.just(bytes("data: {\"ok\":true}\n\n")).concatWith(Flux.never()) : Flux.<byte[]>never())
                    .doOnCancel(() -> cancelled.set(true));
            AiProxyEngine engine = engine(request -> Mono.just(response(200, upstream)));
            StepVerifier.create(engine.execute(BODY, config(true, "main"), Optional.empty(), response -> response.getBody().then()))
                    .thenAwait(Duration.ofMillis(20)).thenCancel().verify(Duration.ofSeconds(3));
            assertTrue(cancelled.get());
        }
    }

    @Test
    void validationFailuresDoNotExecuteOrFallBack() {
        AtomicInteger calls = new AtomicInteger();
        AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            return Mono.error(networkFailure());
        });
        StepVerifier.create(engine.execute("invalid", config(true, "main"), Optional.of(config(true, "fallback")), response -> response.getBody().then()))
                .expectErrorMatches(error -> error instanceof AiProxyException request
                        && request.getKind() == AiProxyException.Kind.REQUEST).verify();
        assertEquals(0, calls.get());
    }

    @Test
    void unresolvedProtocolFailsBeforeUpstream() {
        AtomicInteger calls = new AtomicInteger();
        AiProxyEngine engine = engine(request -> {
            calls.incrementAndGet();
            return Mono.just(response(200, Flux.just(bytes("ok"))));
        });
        AiCommonConfig config = config(false, "main");
        config.setProtocol("");
        StepVerifier.create(engine.execute(BODY, config, Optional.empty(), response -> response.getBody().then()))
                .expectErrorMatches(error -> error instanceof AiProxyException exception
                        && exception.getKind() == AiProxyException.Kind.REQUEST)
                .verify();
        assertEquals(0, calls.get());
    }

    @Test
    void providerResponseAdapterAndProtocolConvertTheResponseInOrder() {
        List<String> conversions = new ArrayList<>();
        AtomicBoolean supported = new AtomicBoolean(true);
        AiProxyProvider provider = new AiProxyProvider() {
            @Override
            public String name() {
                return "custom";
            }

            @Override
            public AiProviderCapabilities capabilities() {
                return AiProviderCapabilities.chat();
            }

            @Override
            public boolean supports(final String protocol) {
                return supported.get();
            }

            @Override
            public PreparedAiRequest prepareRequest(final ShenyuAiRequest request, final AiCommonConfig config) {
                return new PreparedAiRequest(new AiUpstreamRequest(), response -> {
                    conversions.add("provider");
                    return response;
                });
            }
        };
        OpenAiChat delegate = new OpenAiChat();
        AiProxyProtocol protocol = new AiProxyProtocol() {
            @Override
            public String name() {
                return delegate.name();
            }

            @Override
            public boolean matches(final JsonNode payload) {
                return delegate.matches(payload);
            }

            @Override
            public ShenyuAiRequest decodeRequest(final String rawBody, final ObjectNode payload) {
                return delegate.decodeRequest(rawBody, payload);
            }

            @Override
            public AiUpstreamResponse encodeResponse(final AiUpstreamResponse response, final boolean stream) {
                conversions.add("protocol");
                return response;
            }
        };
        AiCommonConfig config = config(false, "model");
        config.setProvider("custom");
        AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(protocol)),
                        new AiProxyProviderFactory(List.of(provider)), protocolRouteResolver(),
                        request -> Mono.just(response(200, Flux.just(bytes("ok")))))
                .retryProperties(new AiProxyRetryProperties(3, 1, Duration.ZERO))
                .build();
        StepVerifier.create(engine.execute(BODY, config, Optional.empty(), response -> response.getBody().then())).verifyComplete();
        assertEquals(List.of("provider", "protocol"), conversions);
        supported.set(false);
        conversions.clear();
        StepVerifier.create(engine.execute(BODY, config, Optional.empty(), response -> response.getBody().then())).expectError(ShenyuException.class).verify();
        assertTrue(conversions.isEmpty());
    }

    @Test
    void preparesTheConvertedTargetProtocolBeforeTheProvider() throws Exception {
        AtomicInteger clientPrepared = new AtomicInteger();
        AtomicInteger prepared = new AtomicInteger();
        OpenAiResponses responses = new OpenAiResponses();
        AiProxyProtocol clientProtocol = new AiProxyProtocol() {
            @Override
            public String name() {
                return responses.name();
            }

            @Override
            public boolean matches(final JsonNode payload) {
                return responses.matches(payload);
            }

            @Override
            public ShenyuAiRequest decodeRequest(final String rawBody, final ObjectNode payload) {
                return responses.decodeRequest(rawBody, payload);
            }

            @Override
            public ObjectNode prepareOutgoingRequest(final ObjectNode payload, final AiProtocolRequestOverrides overrides) {
                clientPrepared.incrementAndGet();
                return payload;
            }
        };
        OpenAiChat chat = new OpenAiChat();
        AiProxyProtocol targetProtocol = new AiProxyProtocol() {
            @Override
            public String name() {
                return chat.name();
            }

            @Override
            public boolean matches(final JsonNode payload) {
                return chat.matches(payload);
            }

            @Override
            public ShenyuAiRequest decodeRequest(final String rawBody, final ObjectNode payload) {
                return chat.decodeRequest(rawBody, payload);
            }

            @Override
            public ObjectNode prepareOutgoingRequest(final ObjectNode payload, final AiProtocolRequestOverrides overrides) {
                prepared.incrementAndGet();
                payload.put("target_prepared", true);
                return payload;
            }
        };
        AiProxyProvider provider = rawBodyProvider();
        AiProxyEngine engine = AiProxyEngine.builder(
                new AiProxyProtocolFactory(List.of(clientProtocol, targetProtocol)),
                new AiProxyProviderFactory(List.of(provider)), protocolRouteResolver(), request -> Mono.empty())
                .build();
        AiCommonConfig config = config(false, "model");
        config.setProvider("custom");
        config.setProtocol(OpenAiResponses.NAME);

        AiUpstreamRequest upstream = engine.buildRequest("{\"input\":\"hi\"}", config);

        assertEquals(0, clientPrepared.get());
        assertEquals(1, prepared.get());
        assertTrue(new ObjectMapper().readTree(upstream.getBody()).path("target_prepared").asBoolean());
    }

    @Test
    void cancellationDuringFallbackReachesOnlyTheActiveBody() {
        AtomicInteger calls = new AtomicInteger();
        AtomicBoolean cancelled = new AtomicBoolean();
        AtomicBoolean bodySubscribed = new AtomicBoolean();
        AiProxyEngine engine = engine(request -> {
            if (calls.incrementAndGet() <= 2) {
                return Mono.error(networkFailure());
            }
            return Mono.just(response(200, Flux.just(bytes("data: {\"fallback\":true}\n\n"))
                    .concatWith(Flux.never()).doOnSubscribe(subscription -> bodySubscribed.set(true))
                    .doOnCancel(() -> cancelled.set(true))));
        });
        StepVerifier.create(engine.execute(BODY, config(true, "main"), Optional.of(config(true, "fallback")), response -> response.getBody().then()))
                .then(() -> await().atMost(Duration.ofSeconds(5)).untilTrue(bodySubscribed))
                .thenCancel().verify(Duration.ofSeconds(10));
        assertEquals(3, calls.get());
        await().atMost(Duration.ofSeconds(5)).untilTrue(cancelled);
    }

    @Test
    void sharedAuditCountsTheRetriesThatActuallyStarted() {
        List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        AtomicInteger primaryCalls = new AtomicInteger();
        AtomicInteger fallbackCalls = new AtomicInteger();
        AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"))),
                protocolRouteResolver(), request -> {
                    String requestBody = new String(request.getBody(), StandardCharsets.UTF_8);
                    if (requestBody.contains("\"model\":\"fallback\"")) {
                        fallbackCalls.incrementAndGet();
                        return Mono.just(response(200, Flux.just(bytes("fallback response"))));
                    }
                    primaryCalls.incrementAndGet();
                    return Mono.just(response(503, Flux.just(bytes("busy"))));
                })
                .retryProperties(retryProperties(Duration.ZERO, Duration.ofMinutes(1)))
                .observer(AgentInvocationAuditBridge.ai(null, audits::add))
                .build();

        StepVerifier.create(engine.execute(BODY, config(false, "main"), Optional.of(config(false, "fallback")),
                response -> response.getBody().then())).verifyComplete();

        assertEquals(4, primaryCalls.get());
        assertEquals(1, fallbackCalls.get());
        // The logical audit record is delivered after the call settles, so wait for it.
        await().atMost(Duration.ofSeconds(5)).until(() -> audits.stream()
                .anyMatch(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.LOGICAL));
        AgentInvocationAuditEvent logical = audits.stream()
                .filter(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.LOGICAL)
                .findFirst().orElseThrow();
        // The primary, three retries and the fallback ran: three of them are retries.
        assertEquals(Optional.of(3), logical.getRetryCount());
    }

    @Test
    void sharedAuditCountsNoRetryWhenTheBackoffIsCancelledBeforeItStarts() {
        List<AgentInvocationAuditEvent> audits = new CopyOnWriteArrayList<>();
        List<AiProxyAttemptEvent> decisions = new CopyOnWriteArrayList<>();
        AtomicInteger calls = new AtomicInteger();
        AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"))),
                protocolRouteResolver(), request -> {
                    calls.incrementAndGet();
                    return Mono.just(response(503, Flux.just(bytes("busy"))));
                })
                .retryProperties(retryProperties(Duration.ofSeconds(1), Duration.ofMinutes(1)))
                .observer(AgentInvocationAuditBridge.ai(null, audits::add))
                .attemptListener(decisions::add)
                .build();

        // Virtual time does not advance through the one second backoff, so the retry
        // cannot start before cancellation.
        StepVerifier.withVirtualTime(() -> engine.execute(BODY, config(false, "main"), Optional.empty(),
                        response -> response.getBody().then()))
                .expectSubscription()
                .then(() -> {
                    // Wait for the retry decision before cancelling.
                    await().atMost(Duration.ofSeconds(5)).until(() -> decisions.stream()
                            .anyMatch(event -> event.reason() == AiProxyAttemptEvent.Reason.RETRY_STATUS));
                })
                .thenCancel()
                .verify(Duration.ofSeconds(10));

        await().atMost(Duration.ofSeconds(5)).until(() -> audits.stream()
                .anyMatch(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.LOGICAL));
        assertEquals(1, calls.get());
        AgentInvocationAuditEvent logical = audits.stream()
                .filter(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.LOGICAL)
                .findFirst().orElseThrow();
        assertEquals(Optional.of(0), logical.getRetryCount());
    }

    private AiProxyEngine engine(final AiProxyTransport transport) {
        return AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat(), new OpenAiResponses())),
                        new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"))),
                        protocolRouteResolver(), transport)
                .retryProperties(new AiProxyRetryProperties(3, 1, Duration.ZERO))
                .build();
    }

    private AiProxyEngine engine(final AiProxyTransport transport, final AiProxyRetryProperties retryProperties) {
        return engine(transport, retryProperties, event -> {
        });
    }

    private AiProxyEngine engine(final AiProxyTransport transport, final AiProxyRetryProperties retryProperties,
                                 final AiProxyAttemptListener listener) {
        return AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat())),
                        new AiProxyProviderFactory(List.of(new OpenAi(), new OpenAiCompatible("DeepSeek"))),
                        protocolRouteResolver(), transport)
                .retryProperties(retryProperties)
                .attemptListener(listener)
                .build();
    }

    private AiProxyProvider rawBodyProvider() {
        return new AiProxyProvider() {
            @Override
            public String name() {
                return "custom";
            }

            @Override
            public AiProviderCapabilities capabilities() {
                return AiProviderCapabilities.chat();
            }

            @Override
            public PreparedAiRequest prepareRequest(final ShenyuAiRequest request, final AiCommonConfig config) {
                AiUpstreamRequest upstream = new AiUpstreamRequest();
                upstream.setBody(request.getRawBody().getBytes(StandardCharsets.UTF_8));
                return PreparedAiRequest.identity(upstream);
            }
        };
    }

    private AiProxyRetryProperties retryProperties(final Duration initialBackoff, final Duration requestDeadline) {
        AiProxyRetryProperties properties = new AiProxyRetryProperties(3, 1, initialBackoff);
        properties.setMaxBackoff(initialBackoff);
        properties.setJitterFraction(0d);
        properties.setRequestDeadline(requestDeadline);
        return properties;
    }

    private AiProxyRetryProperties noJitterRetryProperties() {
        AiProxyRetryProperties properties = new AiProxyRetryProperties(3, 1, Duration.ofSeconds(1));
        properties.setJitterFraction(0d);
        return properties;
    }

    private AiCommonConfig config(final boolean stream, final String model) {
        AiCommonConfig config = new AiCommonConfig();
        config.setProvider("OpenAI");
        config.setBaseUrl("https://main.example");
        config.setApiKey("main-key");
        config.setModel(model);
        config.setStream(stream);
        return config;
    }

    private AiUpstreamResponse response(final int status, final Flux<byte[]> body) {
        return new AiUpstreamResponse(status, Map.of("X-Upstream", List.of("kept")), body);
    }

    private AiUpstreamResponse response(final int status, final Map<String, List<String>> headers,
                                        final Flux<byte[]> body) {
        return new AiUpstreamResponse(status, headers, body);
    }

    private Mono<Void> consume(final AiUpstreamResponse response, final List<String> received) {
        return response.getBody().doOnNext(bytes -> received.add(new String(bytes, StandardCharsets.UTF_8))).then();
    }

    private byte[] bytes(final String value) {
        return value.getBytes(StandardCharsets.UTF_8);
    }

    private AiTransportException networkFailure() {
        return transportFailure(AiTransportException.Kind.IO_FAILURE);
    }

    private AiTransportException responseTooLargeFailure() {
        return transportFailure(AiTransportException.Kind.RESPONSE_TOO_LARGE);
    }

    private AiTransportException transportFailure(final AiTransportException.Kind kind) {
        return new AiTransportException(kind, "test transport failure: " + kind, null);
    }
}

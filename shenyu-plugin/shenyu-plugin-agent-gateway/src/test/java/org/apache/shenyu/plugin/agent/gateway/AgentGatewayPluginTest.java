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

package org.apache.shenyu.plugin.agent.gateway;

import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.common.metrics.AiCallOutcome;
import org.apache.shenyu.common.metrics.AiUsage;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.agent.gateway.handler.AgentGatewayPluginDataHandler;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpDispatcher;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpExecutionContext;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpHttpHandler;
import org.apache.shenyu.plugin.agent.gateway.security.AgentMcpIdentity;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolProvider;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolRegistry;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.context.ApplicationContext;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.core.scheduler.Scheduler;
import reactor.core.scheduler.Schedulers;
import reactor.test.StepVerifier;

import java.time.Duration;
import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.concurrent.ConcurrentLinkedQueue;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyLong;

class AgentGatewayPluginTest {

    private final AgentGatewayPlugin plugin = new AgentGatewayPlugin();

    @Test
    void llmLimiterRejectionKeepsTrustedIdentityAndHasNoFabricatedUsage() {
        ConcurrentLinkedQueue<AiTerminalEvent> events = new ConcurrentLinkedQueue<>();
        AgentGatewayPlugin configured = new AgentGatewayPlugin(new AgentMcpHttpHandler(
                new AgentMcpDispatcher(new AgentToolRegistry(List.of()), "server", "1"), ignored -> Mono.empty()),
                ignored -> Mono.just(new AgentMcpIdentity("tenant", "subject", Set.of(), Set.of())), events::add);
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/llm")
                .header("X-Tenant-Id", "forged").header("X-Subject", "forged").body("private"));
        StepVerifier.create(configured.doExecute(exchange, next -> Mono.deferContextual(context -> {
            AgentRequestContext snapshot = context.get(AgentRequestContext.REACTOR_KEY);
            assertEquals("tenant", snapshot.getTenant());
            assertEquals("subject", snapshot.getSubject());
            assertEquals(context.<AgentTrafficContext>get(AgentGatewayConstants.REACTOR_CONTEXT_KEY).getRequestId(), snapshot.getRequestId());
            next.getResponse().setStatusCode(HttpStatus.TOO_MANY_REQUESTS);
            return next.getResponse().setComplete();
        }), selector(), rule("rule-1"))).verifyComplete();
        assertEquals(1, events.size());
        AiTerminalEvent event = events.element();
        assertEquals(AiCallOutcome.RATE_LIMITED, event.outcome());
        assertEquals(0, event.attemptCount());
        assertEquals(AiUsage.UNKNOWN, event.usage());
        assertEquals("tenant", event.context().getTenant());
        assertTrue(Objects.isNull(event.context().getSessionId()));
    }

    @Test
    void explicitLlmIdentityRequirementRejectsWithoutReadingBody() {
        ConcurrentLinkedQueue<AiTerminalEvent> events = new ConcurrentLinkedQueue<>();
        AgentGatewayPlugin configured = new AgentGatewayPlugin(new AgentMcpHttpHandler(
                new AgentMcpDispatcher(new AgentToolRegistry(List.of()), "server", "1"), ignored -> Mono.empty()), ignored -> Mono.empty(), events::add);
        AtomicBoolean consumed = new AtomicBoolean();
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/llm").body(reactor.core.publisher.Flux.defer(() -> {
            consumed.set(true);
            return reactor.core.publisher.Flux.empty();
        })));
        StepVerifier.create(configured.doExecute(exchange, ignored -> Mono.error(new AssertionError("Unauthenticated request reached downstream")),
                selector(), rule("rule-1"))).verifyComplete();
        assertEquals(HttpStatus.UNAUTHORIZED, exchange.getResponse().getStatusCode());
        assertEquals(1, events.size());
        assertEquals(AiCallOutcome.REJECTED, events.element().outcome());
        assertEquals(AiUsage.UNKNOWN, events.element().usage());
        assertTrue(!consumed.get());
    }

    @Test
    void llmContextIsIsolatedAcrossConcurrentSubscriptionsAndCancellation() {
        ConcurrentLinkedQueue<AiTerminalEvent> events = new ConcurrentLinkedQueue<>();
        AgentGatewayPlugin configured = new AgentGatewayPlugin(new AgentMcpHttpHandler(
                new AgentMcpDispatcher(new AgentToolRegistry(List.of()), "server", "1"), ignored -> Mono.empty()),
                exchange -> exchange.getPrincipal().map(principal -> new AgentMcpIdentity(principal.getName(), "subject", Set.of(), Set.of())), events::add);
        reactor.core.publisher.Flux<Void> executions = reactor.core.publisher.Flux.range(0, 32).flatMap(index -> {
            ServerWebExchange exchange = newExchange().mutate().principal(Mono.just(() -> "tenant-" + index)).build();
            return configured.doExecute(exchange, ignored -> Mono.delay(Duration.ofMillis(1)).then(Mono.deferContextual(context -> {
                assertEquals("tenant-" + index, context.<AgentRequestContext>get(AgentRequestContext.REACTOR_KEY).getTenant());
                return Mono.empty();
            })), selector(), rule("rule-1"));
        }, 16);
        StepVerifier.create(executions).verifyComplete();
        org.awaitility.Awaitility.await().untilAsserted(() -> assertEquals(32, events.size()));
        assertEquals(32, events.stream().map(event -> event.context().getRequestId()).distinct().count());
        assertEquals(32, events.stream().map(event -> event.context().getTenant()).distinct().count());
        ServerWebExchange cancelled = newExchange().mutate().principal(Mono.just(() -> "cancelled")).build();
        StepVerifier.create(configured.doExecute(cancelled, ignored -> Mono.never(), selector(), rule("rule-1"))).thenCancel().verify();
        assertEquals(1, events.stream().filter(event -> event.outcome() == AiCallOutcome.CANCELLED).count());
        assertTrue(Objects.isNull(cancelled.getAttribute(AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE)));
    }

    @BeforeEach
    void initResult() {
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        when(applicationContext.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);
    }

    @AfterEach
    void clearCache() {
        AgentGatewayPluginDataHandler.CACHED_HANDLE.get().getAllCache().clear();
    }

    @Test
    void shouldExposePluginIdentity() {
        assertEquals(PluginEnum.AGENT_GATEWAY.getName(), plugin.named());
        assertEquals(PluginEnum.AGENT_GATEWAY.getCode(), plugin.getOrder());
    }

    @Test
    void shouldPropagateRequestContextThroughReactorContext() {
        ServerWebExchange exchange = newExchange();
        AtomicReference<AgentTrafficContext> reactorContext = new AtomicReference<>();
        AtomicReference<AgentTrafficContext> exchangeContext = new AtomicReference<>();
        AtomicReference<AgentRequestContext> requestContext = new AtomicReference<>();
        ShenyuPluginChain chain = next -> Mono.deferContextual(context -> {
            reactorContext.set(context.get(AgentGatewayConstants.REACTOR_CONTEXT_KEY));
            exchangeContext.set(next.getAttribute(AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE));
            requestContext.set(next.getAttribute(AgentRequestContext.EXCHANGE_ATTRIBUTE));
            return Mono.empty();
        });

        StepVerifier.create(plugin.doExecute(exchange, chain, selector(), rule("rule-1")))
                .verifyComplete();

        assertNotNull(exchangeContext.get());
        assertEquals(exchangeContext.get(), reactorContext.get());
        assertEquals("LLM", exchangeContext.get().getTrafficType());
        assertEquals("selector-1", exchangeContext.get().getSelectorId());
        assertEquals("rule-1", exchangeContext.get().getRuleId());
        assertNotNull(requestContext.get());
        assertEquals(exchangeContext.get().getRequestId(), requestContext.get().getRequestId());
        assertEquals("LLM", requestContext.get().getTrafficType());
        assertTrue(Objects.isNull(exchange.getAttribute(AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE)));
        assertTrue(Objects.isNull(exchange.getAttribute(AgentRequestContext.EXCHANGE_ATTRIBUTE)));
    }

    @Test
    void shouldReuseAiRequestIdForLlmTraffic() {
        ServerWebExchange exchange = newExchange();
        AgentRequestContext canonical = new AgentRequestContext("ai-request-id", "llm", "ai-selector", "ai-rule");
        exchange.getAttributes().put(AgentRequestContext.EXCHANGE_ATTRIBUTE, canonical);
        AtomicReference<String> observed = new AtomicReference<>();
        AtomicReference<AgentRequestContext> installed = new AtomicReference<>();
        ShenyuPluginChain chain = next -> Mono.deferContextual(context -> {
            observed.set(context.<AgentRequestContext>get(AgentRequestContext.REACTOR_KEY).getRequestId());
            installed.set(next.getAttribute(AgentRequestContext.EXCHANGE_ATTRIBUTE));
            return Mono.empty();
        });

        StepVerifier.create(plugin.doExecute(exchange, chain, selector(), rule("{\"trafficType\":\"LLM\"}")))
                .verifyComplete();

        assertEquals("ai-request-id", observed.get());
        assertNotNull(installed.get());
        assertEquals("ai-request-id", installed.get().getRequestId());
        assertEquals("selector-1", installed.get().getSelectorId());
        assertEquals("rule-1", installed.get().getRuleId());
        assertEquals(canonical, exchange.getAttribute(AgentRequestContext.EXCHANGE_ATTRIBUTE));
    }

    @Test
    void shouldReuseAiRequestIdFromReactorContextForLlmTraffic() {
        ServerWebExchange exchange = newExchange();
        AtomicReference<String> observed = new AtomicReference<>();
        ShenyuPluginChain chain = next -> Mono.deferContextual(context -> {
            observed.set(context.<AgentRequestContext>get(AgentRequestContext.REACTOR_KEY).getRequestId());
            return Mono.empty();
        });

        StepVerifier.create(plugin.doExecute(exchange, chain, selector(), rule("{\"trafficType\":\"LLM\"}"))
                        .contextWrite(context -> context.put(AgentRequestContext.REACTOR_KEY,
                                new AgentRequestContext("reactor-request-id", "llm", "s", "r"))))
                .verifyComplete();

        assertEquals("reactor-request-id", observed.get());
    }

    @Test
    void shouldReplaceOverlongAiRequestIdForLlmTraffic() {
        ServerWebExchange exchange = newExchange();
        String overlong = "a".repeat(129);
        exchange.getAttributes().put(AgentRequestContext.EXCHANGE_ATTRIBUTE,
                new AgentRequestContext(overlong, "llm", "ai-selector", "ai-rule"));
        AtomicReference<String> observed = new AtomicReference<>();
        ShenyuPluginChain chain = next -> Mono.deferContextual(context -> {
            observed.set(context.<AgentRequestContext>get(AgentRequestContext.REACTOR_KEY).getRequestId());
            return Mono.empty();
        });

        StepVerifier.create(plugin.doExecute(exchange, chain, selector(), rule("{\"trafficType\":\"LLM\"}")))
                .verifyComplete();

        assertNotEquals(overlong, observed.get());
        assertTrue(AgentRequestContext.isReusableRequestId(observed.get()));
    }

    @Test
    void shouldReplaceUnsafeAiRequestIdForLlmTraffic() {
        ServerWebExchange exchange = newExchange();
        String unsafe = "bad id";
        AgentRequestContext rejected = new AgentRequestContext(unsafe, "llm", "ai-selector", "ai-rule");
        exchange.getAttributes().put(AgentRequestContext.EXCHANGE_ATTRIBUTE, rejected);
        AtomicReference<String> observed = new AtomicReference<>();
        AtomicReference<AgentRequestContext> installed = new AtomicReference<>();
        ShenyuPluginChain chain = next -> Mono.deferContextual(context -> {
            observed.set(context.<AgentRequestContext>get(AgentRequestContext.REACTOR_KEY).getRequestId());
            installed.set(next.getAttribute(AgentRequestContext.EXCHANGE_ATTRIBUTE));
            return Mono.empty();
        });

        StepVerifier.create(plugin.doExecute(exchange, chain, selector(), rule("{\"trafficType\":\"LLM\"}")))
                .verifyComplete();

        assertNotEquals(unsafe, observed.get());
        assertTrue(AgentRequestContext.isReusableRequestId(observed.get()));
        assertNotNull(installed.get());
        // The access log sees the replacement, not the rejected value.
        assertEquals(observed.get(), installed.get().getRequestId());
        // Ownership is restored after the gateway finishes; the rejected value is not leaked.
        assertEquals(rejected, exchange.getAttribute(AgentRequestContext.EXCHANGE_ATTRIBUTE));
    }

    @Test
    void shouldReturnLegacyHeaderWithReusedAiRequestId() {
        ServerWebExchange exchange = newExchange();
        exchange.getAttributes().put(AgentRequestContext.EXCHANGE_ATTRIBUTE,
                new AgentRequestContext("ai-request-id", "llm", "ai-selector", "ai-rule"));

        StepVerifier.create(plugin.doExecute(exchange, next -> exchange.getResponse().setComplete(), selector(),
                        rule("{\"trafficType\":\"LLM\",\"responseRequestId\":true}")))
                .verifyComplete();

        assertEquals("ai-request-id", exchange.getResponse().getHeaders()
                .getFirst(AgentGatewayConstants.REQUEST_ID_HEADER));
    }

    @Test
    void shouldKeepFreshRequestIdForMcpTraffic() {
        AgentMcpHttpHandler handler = mock(AgentMcpHttpHandler.class);
        AtomicReference<AgentRequestContext> installed = new AtomicReference<>();
        when(handler.handle(any(), any(), any(), anyLong(), any())).thenAnswer(invocation -> {
            final ServerWebExchange handledExchange = invocation.getArgument(0);
            installed.set(handledExchange.getAttribute(AgentRequestContext.EXCHANGE_ATTRIBUTE));
            return Mono.empty();
        });
        AgentGatewayPlugin mcpPlugin = new AgentGatewayPlugin(handler);
        ServerWebExchange exchange = newExchange();
        AgentRequestContext canonical = new AgentRequestContext("ai-request-id", "llm", "ai-selector", "ai-rule");
        exchange.getAttributes().put(AgentRequestContext.EXCHANGE_ATTRIBUTE, canonical);

        StepVerifier.create(mcpPlugin.doExecute(exchange, ignored -> Mono.empty(), selector(),
                        rule("{\"trafficType\":\"mcp\",\"mcp\":{\"allowedTools\":[\"read\"]}}")))
                .verifyComplete();

        ArgumentCaptor<AgentTrafficContext> captor = ArgumentCaptor.forClass(AgentTrafficContext.class);
        verify(handler).handle(any(), any(), captor.capture(), anyLong(), any());
        assertNotEquals("ai-request-id", captor.getValue().getRequestId());
        assertTrue(Objects.nonNull(captor.getValue().getRequestId()));
        assertNotNull(installed.get());
        assertEquals(captor.getValue().getRequestId(), installed.get().getRequestId());
        assertEquals(canonical, exchange.getAttribute(AgentRequestContext.EXCHANGE_ATTRIBUTE));
    }

    @Test
    void shouldPreserveExistingContextAcrossAsyncBoundary() {
        ServerWebExchange exchange = newExchange();
        AtomicReference<String> existingValue = new AtomicReference<>();
        AtomicReference<AgentTrafficContext> contextValue = new AtomicReference<>();
        Scheduler scheduler = Schedulers.newSingle("agent-gateway-context-test");
        ShenyuPluginChain chain = next -> Mono.delay(Duration.ofMillis(10), scheduler)
                .then(Mono.deferContextual(context -> {
                    existingValue.set(context.get("existing-key"));
                    contextValue.set(context.get(AgentGatewayConstants.REACTOR_CONTEXT_KEY));
                    return Mono.empty();
                }));

        try {
            StepVerifier.create(plugin.doExecute(exchange, chain, selector(), rule("rule-1"))
                            .contextWrite(context -> context.put("existing-key", "existing-value")))
                    .verifyComplete();
        } finally {
            scheduler.dispose();
        }

        assertEquals("existing-value", existingValue.get());
        assertNotNull(contextValue.get());
        assertTrue(Objects.isNull(exchange.getAttribute(AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE)));
    }

    @Test
    void shouldGenerateIndependentContextForConcurrentRequests() {
        Set<String> requestIds = new HashSet<>();
        for (int i = 0; i < 12; i++) {
            ServerWebExchange exchange = newExchange();
            AtomicReference<String> requestId = new AtomicReference<>();
            ShenyuPluginChain chain = next -> {
                captureRequestId(next, requestId);
                return Mono.empty();
            };
            StepVerifier.create(plugin.doExecute(exchange, chain, selector(), rule("rule-" + i)))
                    .verifyComplete();
            assertNotNull(requestId.get());
            assertTrue(requestIds.add(requestId.get()));
        }
        assertEquals(12, requestIds.size());
    }

    @Test
    void shouldNotTrustClientRequestId() {
        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/agent")
                .header(AgentGatewayConstants.REQUEST_ID_HEADER, "client-request-id")
                .build());

        AtomicReference<String> requestId = new AtomicReference<>();
        ShenyuPluginChain chain = next -> {
            captureRequestId(next, requestId);
            return Mono.empty();
        };
        StepVerifier.create(plugin.doExecute(exchange, chain, selector(), rule("rule-1")))
                .verifyComplete();

        assertNotNull(requestId.get());
        assertNotEquals("client-request-id", requestId.get());
    }

    @Test
    void shouldAddResponseRequestIdOnlyWhenConfigured() {
        ServerWebExchange exchange = newExchange();
        AtomicReference<String> requestId = new AtomicReference<>();
        ShenyuPluginChain chain = next -> {
            captureRequestId(next, requestId);
            return exchange.getResponse().setComplete();
        };
        StepVerifier.create(plugin.doExecute(exchange, chain, selector(),
                        rule("{\"trafficType\":\"LLM\",\"responseRequestId\":true}")))
                .verifyComplete();

        assertEquals(requestId.get(), exchange.getResponse().getHeaders()
                .getFirst(AgentGatewayConstants.REQUEST_ID_HEADER));
    }

    @Test
    void shouldNotAddResponseRequestIdWhenDisabled() {
        ServerWebExchange exchange = newExchange();
        ShenyuPluginChain chain = next -> exchange.getResponse().setComplete();

        StepVerifier.create(plugin.doExecute(exchange, chain, selector(), rule("rule-1")))
                .verifyComplete();

        assertTrue(Objects.isNull(exchange.getResponse().getHeaders().getFirst(AgentGatewayConstants.REQUEST_ID_HEADER)));
    }

    @Test
    void shouldUseCurrentRuleWhenCachedSnapshotIsStale() {
        ServerWebExchange exchange = newExchange();
        RuleData oldRule = RuleData.builder().id("rule-1").selectorId("selector-1")
                .handle("{\"trafficType\":\"LLM\"}").build();
        AgentGatewayPluginDataHandler.CACHED_HANDLE.get().cachedHandle("selector-1_rule-1",
                new org.apache.shenyu.plugin.agent.gateway.handle.AgentGatewayRuleHandleParser().parse(
                        oldRule.getHandle()));
        RuleData currentRule = RuleData.builder().id("rule-1").selectorId("selector-1")
                .handle("{\"trafficType\":\"LLM\",\"responseRequestId\":true}").build();

        ShenyuPluginChain chain = next -> exchange.getResponse().setComplete();
        StepVerifier.create(plugin.doExecute(exchange, chain, selector(), currentRule))
                .verifyComplete();

        assertNotNull(exchange.getResponse().getHeaders().getFirst(AgentGatewayConstants.REQUEST_ID_HEADER));
    }

    @Test
    void staleOrRemovedDelegationPolicyCannotBePublishedByAnAdmittedRequest() {
        var delegatedRule = rule("""
                {"trafficType":"mcp","mcp":{"allowedTools":["read"],"httpTools":{"read":{"description":"read",
                 "identityDelegation":{"credentialRef":"key","credentialVersion":"v1","scopes":["read"],"audience":"orders"},
                 "inputSchema":{"type":"object","properties":{}},"requestConfig":{"requestTemplate":{"method":"GET","url":"/orders"},"argsPosition":{}}}}}}
                """);
        var handler = new AgentGatewayPluginDataHandler();
        var cache = AgentGatewayPluginDataHandler.CACHED_HANDLE.get();
        ShenyuPluginChain chain = next -> next.getResponse().setComplete();
        handler.handlerRule(delegatedRule);
        var published = cache.obtainHandle("selector-1_rule-1");
        StepVerifier.create(plugin.doExecute(newExchange(), chain, selector(), rule("rule-1"))).verifyComplete();
        assertEquals(published, cache.obtainHandle("selector-1_rule-1"));
        handler.removeRule(delegatedRule);
        StepVerifier.create(plugin.doExecute(newExchange(), chain, selector(), delegatedRule)).verifyComplete();
        assertTrue(Objects.isNull(cache.obtainHandle("selector-1_rule-1")));
    }

    @Test
    void shouldRejectInvalidHandleBeforeCallingDownstream() {
        ServerWebExchange exchange = newExchange();
        java.util.List<org.apache.shenyu.common.audit.AgentInvocationAuditEvent> audits = new java.util.concurrent.CopyOnWriteArrayList<>();
        exchange.getAttributes().put(org.apache.shenyu.common.audit.AgentInvocationAuditObserver.EXCHANGE_ATTRIBUTE,
                (org.apache.shenyu.common.audit.AgentInvocationAuditObserver) audits::add);
        AtomicReference<Integer> calls = new AtomicReference<>(0);
        RuleData invalidRule = RuleData.builder()
                .id("rule-1")
                .selectorId("selector-1")
                .handle("{\"trafficType\":\"MCP\"}")
                .build();

        StepVerifier.create(plugin.doExecute(exchange, next -> {
            calls.set(calls.get() + 1);
            return Mono.empty();
        }, selector(), invalidRule)).verifyComplete();

        assertEquals(0, calls.get());
        assertEquals(1, audits.size());
        assertEquals("INVALID_CONFIGURATION", audits.get(0).getReason());
        assertTrue(audits.get(0).getSubject().isEmpty());
        assertEquals(HttpStatus.INTERNAL_SERVER_ERROR, exchange.getResponse().getStatusCode());
        assertNotNull(AgentGatewayPluginDataHandler.CACHED_HANDLE.get().obtainHandle("selector-1_rule-1"));
        assertTrue(!AgentGatewayPluginDataHandler.CACHED_HANDLE.get()
                .obtainHandle("selector-1_rule-1").isValid());
    }

    @Test
    void shouldReuseIngressRequestIdInInvalidConfigAudit() {
        ServerWebExchange exchange = newExchange();
        exchange.getAttributes().put(AgentRequestContext.EXCHANGE_ATTRIBUTE,
                new AgentRequestContext("ingress-request-id", "llm", "s", "r"));
        java.util.List<org.apache.shenyu.common.audit.AgentInvocationAuditEvent> audits = new java.util.concurrent.CopyOnWriteArrayList<>();
        exchange.getAttributes().put(org.apache.shenyu.common.audit.AgentInvocationAuditObserver.EXCHANGE_ATTRIBUTE,
                (org.apache.shenyu.common.audit.AgentInvocationAuditObserver) audits::add);
        RuleData invalidRule = RuleData.builder()
                .id("rule-1")
                .selectorId("selector-1")
                .handle("{\"trafficType\":\"MCP\"}")
                .build();

        StepVerifier.create(plugin.doExecute(exchange, next -> Mono.empty(), selector(), invalidRule))
                .verifyComplete();

        assertEquals(1, audits.size());
        assertEquals("ingress-request-id", audits.get(0).getRequestId());
        assertEquals("INVALID_CONFIGURATION", audits.get(0).getReason());
        assertEquals(HttpStatus.INTERNAL_SERVER_ERROR, exchange.getResponse().getStatusCode());
    }

    @Test
    void shouldIgnoreUnknownRuleHandleFieldOnRequestPath() {
        ServerWebExchange exchange = newExchange();
        AtomicBoolean called = new AtomicBoolean();

        StepVerifier.create(plugin.doExecute(exchange, next -> {
            called.set(true);
            return Mono.empty();
        }, selector(), rule("{\"trafficType\":\"LLM\",\"futureOption\":true}")))
                .verifyComplete();

        assertTrue(called.get());
    }

    @Test
    void shouldCreateFreshContextForEachSubscription() {
        ServerWebExchange exchange = newExchange();
        AtomicReference<Integer> calls = new AtomicReference<>(0);
        Set<String> requestIds = new HashSet<>();
        Mono<Void> execution = plugin.doExecute(exchange, next -> {
            calls.set(calls.get() + 1);
            requestIds.add(next.<AgentTrafficContext>getAttribute(
                    AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE).getRequestId());
            return Mono.empty();
        }, selector(), rule("rule-1"));

        StepVerifier.create(execution).verifyComplete();
        StepVerifier.create(execution).verifyComplete();

        assertEquals(2, calls.get());
        assertEquals(2, requestIds.size());
        assertTrue(Objects.isNull(exchange.getAttribute(AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE)));
        assertTrue(Objects.isNull(exchange.getAttribute(AgentRequestContext.EXCHANGE_ATTRIBUTE)));
    }

    @Test
    void shouldPropagateCancellationAndCleanOnlyCurrentExchange() {
        ServerWebExchange exchange = newExchange();
        AtomicBoolean cancelled = new AtomicBoolean();
        ShenyuPluginChain chain = next -> Mono.<Void>never().doOnCancel(() -> cancelled.set(true));

        StepVerifier.create(plugin.doExecute(exchange, chain, selector(), rule("rule-1")))
                .thenCancel()
                .verify();

        assertTrue(cancelled.get());
        assertTrue(Objects.isNull(exchange.getAttribute(AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE)));
        assertTrue(Objects.isNull(exchange.getAttribute(AgentRequestContext.EXCHANGE_ATTRIBUTE)));
    }

    @Test
    void shouldPassThroughContinuedFalseSelector() {
        ServerWebExchange exchange = newExchange();
        SelectorData selector = SelectorData.builder().id("selector-1").continued(false).build();
        AtomicBoolean called = new AtomicBoolean();

        StepVerifier.create(plugin.doExecute(exchange, next -> {
            called.set(true);
            assertTrue(Objects.isNull(next.getAttribute(AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE)));
            return Mono.empty();
        }, selector, rule("rule-1")))
                .verifyComplete();

        assertTrue(called.get());
        assertTrue(Objects.isNull(exchange.getResponse().getStatusCode()));
    }

    @Test
    void shouldCleanContextWhenChainThrowsSynchronously() {
        ServerWebExchange exchange = newExchange();
        StepVerifier.create(plugin.doExecute(exchange, next -> {
            throw new IllegalStateException("chain failed before returning a publisher");
        }, selector(), rule("rule-1"))).expectError(IllegalStateException.class).verify();
        assertTrue(Objects.isNull(exchange.getAttribute(AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE)));
        assertTrue(Objects.isNull(exchange.getAttribute(AgentRequestContext.EXCHANGE_ATTRIBUTE)));
    }

    @Test
    void shouldDenyDefaultMcpAndNotContinueToBusinessChain() {
        MockServerWebExchange exchange = mcpExchange();
        StepVerifier.create(plugin.doExecute(exchange, next -> Mono.error(new AssertionError("MCP must terminate here")), selector(),
                rule("{\"trafficType\":\"mcp\",\"mcp\":{}}"))).verifyComplete();
        assertEquals(HttpStatus.UNAUTHORIZED, exchange.getResponse().getStatusCode());
        assertTrue(Objects.isNull(exchange.getAttribute(AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE)));
    }

    @Test
    void shouldSelectConfigurationAtSubscriptionNotAssembly() {
        MockServerWebExchange exchange = mcpExchange();
        RuleData data = rule("rule-1");
        Mono<Void> execution = plugin.doExecute(exchange, next -> Mono.error(new AssertionError("Stale LLM configuration")), selector(), data);
        data.setHandle("{\"trafficType\":\"mcp\",\"mcp\":{}}");
        StepVerifier.create(execution).verifyComplete();
        assertEquals(HttpStatus.UNAUTHORIZED, exchange.getResponse().getStatusCode());
    }

    @Test
    void shouldKeepInflightPermissionSnapshotWhileNewRequestsSeeRevocation() {
        AtomicReference<AgentMcpExecutionContext> captured = new AtomicReference<>();
        reactor.core.publisher.Sinks.One<JsonObject> result = reactor.core.publisher.Sinks.one();
        AgentToolProvider tool = mock(AgentToolProvider.class);
        when(tool.getName()).thenReturn("read");
        when(tool.getDescription()).thenReturn("Read one resource");
        when(tool.getInputSchema()).thenReturn(JsonParser.parseString("{\"type\":\"object\"}").getAsJsonObject());
        when(tool.getRequiredClientCapabilities()).thenReturn(new JsonObject());
        when(tool.invoke(any())).thenReturn(Mono.deferContextual(context -> {
            captured.set(context.get(AgentMcpExecutionContext.class));
            assertEquals(context.<AgentTrafficContext>get(AgentGatewayConstants.REACTOR_CONTEXT_KEY).getRequestId(), captured.get().getRequestId());
            return result.asMono();
        }));
        AgentGatewayPlugin configured = new AgentGatewayPlugin(new AgentMcpHttpHandler(
                new AgentMcpDispatcher(new AgentToolRegistry(List.of(tool)), "server", "1"),
                next -> Mono.just(new AgentMcpIdentity("trusted", Set.of("read")))));
        RuleData data = rule("{\"trafficType\":\"mcp\",\"responseRequestId\":true,\"mcp\":{\"allowedTools\":[\"read\"]}}");
        MockServerWebExchange first = mcpExchange();
        MockServerWebExchange second = mcpExchange();
        StepVerifier.create(configured.doExecute(first, next -> Mono.error(new AssertionError("Unexpected chain")), selector(), data))
                .then(() -> {
                    assertEquals(Set.of("read"), captured.get().getAllowedTools());
                    data.setHandle("{\"trafficType\":\"mcp\",\"mcp\":{}}");
                    new AgentGatewayPluginDataHandler().handlerRule(data);
                    StepVerifier.create(configured.doExecute(second, next -> Mono.error(new AssertionError("Unexpected chain")), selector(), data)).verifyComplete();
                    assertEquals(HttpStatus.FORBIDDEN, second.getResponse().getStatusCode());
                    assertEquals(reactor.core.publisher.Sinks.EmitResult.OK, result.tryEmitValue(new JsonObject()));
                }).verifyComplete();
        assertEquals(HttpStatus.OK, first.getResponse().getStatusCode());
        assertEquals(captured.get().getRequestId(), first.getResponse().getHeaders().getFirst(AgentGatewayConstants.REQUEST_ID_HEADER));
        assertTrue(Objects.isNull(first.getAttribute(AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE)));
        assertTrue(Objects.isNull(second.getAttribute(AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE)));
    }

    private MockServerWebExchange mcpExchange() {
        return MockServerWebExchange.from(MockServerHttpRequest.post("/agent/mcp")
                .header("Content-Type", "application/json").header("Accept", "application/json, text/event-stream")
                .header("MCP-Protocol-Version", "2026-07-28").header("Mcp-Method", "tools/call").header("Mcp-Name", "read")
                .body("{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\"params\":{\"name\":\"read\",\"_meta\":{"
                        + "\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\",\"io.modelcontextprotocol/clientCapabilities\":{}}}}"));
    }

    private ServerWebExchange newExchange() {
        return MockServerWebExchange.from(MockServerHttpRequest.get("/agent").build());
    }

    private void captureRequestId(final ServerWebExchange exchange, final AtomicReference<String> requestId) {
        requestId.set(exchange.<AgentTrafficContext>getAttribute(
                AgentGatewayConstants.REQUEST_CONTEXT_ATTRIBUTE).getRequestId());
    }

    private SelectorData selector() {
        return SelectorData.builder().id("selector-1").continued(true).build();
    }

    private RuleData rule(final String ruleHandleOrId) {
        final boolean isHandle = ruleHandleOrId.startsWith("{");
        return RuleData.builder()
                .id(isHandle ? "rule-1" : ruleHandleOrId)
                .selectorId("selector-1")
                .handle(isHandle ? ruleHandleOrId : "{\"trafficType\":\"LLM\"}")
                .build();
    }
}

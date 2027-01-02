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

package org.apache.shenyu.plugin.mcp.server.handler;

import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.plugin.mcp.server.manager.ShenyuMcpServerManager.RetiredMcpServer;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.test.StepVerifier;

import java.time.Duration;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Unit tests for {@link McpSessionRetirement}.
 */
class McpSessionRetirementTest {

    private static final String NAMESPACE_A = "ns-a";

    private static final String NAMESPACE_B = "ns-b";

    @Test
    void rejectsInvalidConfiguration() {
        assertThrows(NullPointerException.class, () -> new McpSessionRetirement(null, 1));
        assertThrows(IllegalArgumentException.class, () -> new McpSessionRetirement(Duration.ofMillis(-1), 1));
        assertThrows(IllegalArgumentException.class, () -> new McpSessionRetirement(Duration.ZERO, 0));
        assertThrows(IllegalArgumentException.class, () -> new McpSessionRetirement(Duration.ZERO, -5));
        assertThrows(IllegalArgumentException.class, () -> new McpSessionRetirement(Duration.ofSeconds(Long.MAX_VALUE), 1));
    }

    @Test
    void capacityBoundRejectsExcessRequestsAndReleasesSlots() {
        SelectorData selector = selector(NAMESPACE_A, "sel-1", true, "{\"messageEndpoint\":\"/message\"}");
        RuleData rule = rule(NAMESPACE_A, "sel-1", "rule-1", "toolA", true, "{\"name\":\"toolA\"}");
        Sinks.Empty<Void> finish = Sinks.empty();
        AtomicInteger calls = new AtomicInteger();

        try (McpSessionRetirement retirement = new McpSessionRetirement(Duration.ofMinutes(1), 1)) {
            MockServerWebExchange first = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp/sse"));
            MockServerWebExchange overflow = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp/sse"));

            StepVerifier.create(retirement.track(first, selector, rule, () -> {
                calls.incrementAndGet();
                return finish.asMono();
            })).then(() -> {
                assertEquals(1, retirement.size());
                StepVerifier.create(retirement.track(overflow, selector, rule, () -> {
                    calls.incrementAndGet();
                    return Mono.empty();
                })).verifyComplete();
                assertEquals(HttpStatus.SERVICE_UNAVAILABLE, overflow.getResponse().getStatusCode());
                assertEquals(1, calls.get());
                finish.tryEmitEmpty();
            }).verifyComplete();

            assertEquals(0, retirement.size());

            MockServerWebExchange failing = MockServerWebExchange.from(MockServerHttpRequest.post("/mcp/streamablehttp"));
            StepVerifier.create(retirement.track(failing, selector, rule, () -> Mono.error(new IllegalStateException("boom"))))
                    .expectError(IllegalStateException.class)
                    .verify(Duration.ofSeconds(2));
            assertEquals(0, retirement.size());
        }
    }

    @Test
    void identicalReplaysDoNotStartGrace() {
        SelectorData selector = selector(NAMESPACE_A, "sel-1", true, "{\"a\":1,\"messageEndpoint\":\"/message\"}");
        RuleData rule = rule(NAMESPACE_A, "sel-1", "rule-1", "toolA", true, "{\"name\":\"toolA\",\"description\":\"desc\"}");
        Sinks.Empty<Void> finish = Sinks.empty();

        try (McpSessionRetirement retirement = new McpSessionRetirement(Duration.ofMinutes(1), 2)) {
            retirement.pluginUpdated(PluginData.builder().namespaceId(NAMESPACE_A).enabled(true)
                    .config("{\"k1\":\"v1\",\"k2\":\"v2\"}").build());
            retirement.ruleUpdated(rule);

            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp/sse"));
            StepVerifier.create(retirement.track(exchange, selector, rule, finish::asMono))
                    .then(() -> {
                        retirement.pluginUpdated(PluginData.builder().namespaceId(NAMESPACE_A).enabled(true)
                                .config("{\"k2\":\"v2\",\"k1\":\"v1\"}").build());
                        retirement.selectorUpdated(selector(NAMESPACE_A, "sel-1", true, "{\"messageEndpoint\":\"/message\",\"a\":1}"));
                        retirement.ruleUpdated(rule(NAMESPACE_A, "sel-1", "rule-1", "toolA", true, "{\"description\":\"desc\",\"name\":\"toolA\"}"));
                        assertEquals(0, retirement.snapshot().retiring());
                        assertEquals(0, retirement.snapshot().remainingMillis());
                        finish.tryEmitEmpty();
                    })
                    .verifyComplete();
            assertEquals(0, retirement.size());
        }
    }

    @Test
    void namespaceIsolationPreventsCrossNamespaceRetirement() {
        SelectorData selectorA = selector(NAMESPACE_A, "sel-1", true, "{\"messageEndpoint\":\"/message\"}");
        RuleData ruleA = rule(NAMESPACE_A, "sel-1", "rule-1", "toolA", true, "{\"name\":\"toolA\"}");
        Sinks.Empty<Void> finish = Sinks.empty();

        try (McpSessionRetirement retirement = new McpSessionRetirement(Duration.ZERO, 2)) {
            retirement.ruleUpdated(ruleA);
            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp/sse"));
            StepVerifier.create(retirement.track(exchange, selectorA, ruleA, finish::asMono))
                    .then(() -> {
                        retirement.pluginUpdated(PluginData.builder().namespaceId(NAMESPACE_B).enabled(true)
                                .config("{\"changed\":true}").build());
                        retirement.pluginWithdrawn(NAMESPACE_B);
                        retirement.selectorRemoved(selector(NAMESPACE_B, "sel-1", true, "{}"));
                        retirement.ruleRemoved(rule(NAMESPACE_B, "sel-1", "rule-1", "toolA", true, "{}"));
                        assertEquals(1, retirement.size());
                        assertEquals(0, retirement.snapshot().retiring());
                        finish.tryEmitEmpty();
                    })
                    .verifyComplete();
            assertEquals(0, retirement.size());
        }
    }

    @Test
    void repeatedReloadsKeepSingleMonotonicGraceAndExpireTo503WhenUncommitted() {
        SelectorData selector = selector(NAMESPACE_A, "sel-1", true, "{\"messageEndpoint\":\"/message\"}");
        RuleData rule = rule(NAMESPACE_A, "sel-1", "rule-1", "toolA", true, "{\"name\":\"toolA\",\"v\":1}");

        try (McpSessionRetirement retirement = new McpSessionRetirement(Duration.ofMillis(350), 2)) {
            retirement.ruleUpdated(rule);
            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/mcp/streamablehttp"));
            StepVerifier.create(retirement.track(exchange, selector, rule, Mono::never))
                    .then(() -> {
                        retirement.ruleUpdated(rule(NAMESPACE_A, "sel-1", "rule-1", "toolA", true, "{\"name\":\"toolA\",\"v\":2}"));
                        assertEquals(1, retirement.snapshot().retiring());
                        assertTrue(retirement.snapshot().remainingMillis() > 0);
                    })
                    .thenAwait(Duration.ofMillis(120))
                    .then(() -> {
                        final long remainingBefore = retirement.snapshot().remainingMillis();
                        retirement.ruleUpdated(rule(NAMESPACE_A, "sel-1", "rule-1", "toolA", true, "{\"name\":\"toolA\",\"v\":3}"));
                        retirement.selectorUpdated(selector(NAMESPACE_A, "sel-1", true, "{\"messageEndpoint\":\"/rpc\"}"));
                        assertEquals(1, retirement.snapshot().retiring());
                        assertTrue(retirement.snapshot().remainingMillis() <= remainingBefore);
                    })
                    .verifyComplete();
            assertEquals(HttpStatus.SERVICE_UNAVAILABLE, exchange.getResponse().getStatusCode());
            assertEquals(0, retirement.size());
            assertEquals(0, retirement.snapshot().retiring());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {
        "plugin-disable",
        "plugin-withdraw",
        "selector-disable",
        "selector-remove",
        "rule-disable",
        "rule-remove"
    })
    void explicitWithdrawalImmediatelyInterruptsSessionInGrace(final String action) {
        SelectorData selector = selector(NAMESPACE_A, "sel-1", true, "{\"messageEndpoint\":\"/message\"}");
        RuleData rule = rule(NAMESPACE_A, "sel-1", "rule-1", "toolA", true, "{\"name\":\"toolA\",\"v\":1}");

        try (McpSessionRetirement retirement = new McpSessionRetirement(Duration.ofMinutes(5), 1)) {
            retirement.ruleUpdated(rule);
            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/mcp/streamablehttp"));
            StepVerifier.create(retirement.track(exchange, selector, rule, Mono::never))
                    .then(() -> {
                        retirement.ruleUpdated(rule(NAMESPACE_A, "sel-1", "rule-1", "toolA", true, "{\"name\":\"toolA\",\"v\":2}"));
                        assertEquals(1, retirement.snapshot().retiring());
                        triggerWithdrawal(retirement, action, selector, rule);
                    })
                    .verifyComplete();
            assertEquals(HttpStatus.SERVICE_UNAVAILABLE, exchange.getResponse().getStatusCode());
            assertEquals(0, retirement.size());
            assertEquals(0, retirement.snapshot().retiring());
        }
    }

    @Test
    void duplicateDisabledRuleReplayDoesNotAffectSessionsAdmittedAfterRemoval() {
        SelectorData selector = selector(NAMESPACE_A, "sel-1", true, "{\"messageEndpoint\":\"/message\"}");
        RuleData ruleA = rule(NAMESPACE_A, "sel-1", "rule-a", "toolA", true, "{\"name\":\"toolA\"}");
        RuleData ruleB = rule(NAMESPACE_A, "sel-1", "rule-b", "toolB", true, "{\"name\":\"toolB\"}");
        Sinks.Empty<Void> finish = Sinks.empty();

        try (McpSessionRetirement retirement = new McpSessionRetirement(Duration.ZERO, 2)) {
            retirement.ruleUpdated(ruleA);
            retirement.ruleUpdated(ruleB);
            retirement.ruleRemoved(ruleB);

            MockServerWebExchange afterRemoval = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp/sse"));
            StepVerifier.create(retirement.track(afterRemoval, selector, ruleA, finish::asMono))
                    .then(() -> {
                        retirement.ruleUpdated(rule(NAMESPACE_A, "sel-1", "rule-b", "toolB", false, "{\"name\":\"toolB\"}"));
                        assertEquals(1, retirement.size());
                        assertEquals(0, retirement.snapshot().retiring());
                        finish.tryEmitEmpty();
                    })
                    .verifyComplete();
            assertEquals(0, retirement.size());
        }
    }

    @Test
    void detachedServerDrainsWithinGraceAndForceClosesOnExpiryOrWithdrawal() {
        Sinks.Empty<Void> firstDrain = Sinks.empty();
        AtomicInteger firstForceClosed = new AtomicInteger();
        RetiredMcpServer first = server(firstDrain.asMono(), firstForceClosed);

        AtomicInteger secondForceClosed = new AtomicInteger();
        RetiredMcpServer second = server(Mono.never(), secondForceClosed);

        AtomicInteger thirdForceClosed = new AtomicInteger();
        RetiredMcpServer third = server(Mono.never(), thirdForceClosed);

        try (McpSessionRetirement retirement = new McpSessionRetirement(Duration.ofMillis(250), 4)) {
            retirement.retireServer(NAMESPACE_A, "sel-1", first, false);
            assertEquals(1, retirement.retiringServerCount());
            assertEquals(1, retirement.snapshot().retiring());
            firstDrain.tryEmitEmpty();
            assertEquals(0, retirement.retiringServerCount());
            assertEquals(0, firstForceClosed.get());

            retirement.retireServer(NAMESPACE_A, "sel-2", second, false);
            assertEquals(1, retirement.retiringServerCount());
            await().atMost(Duration.ofSeconds(3)).until(() -> secondForceClosed.get() == 1);
            assertEquals(0, retirement.retiringServerCount());

            retirement.retireServer(NAMESPACE_A, "sel-3", third, false);
            assertEquals(1, retirement.retiringServerCount());
            retirement.selectorRemoved(selector(NAMESPACE_A, "sel-3", true, "{}"));
            assertEquals(1, thirdForceClosed.get());
            assertEquals(0, retirement.retiringServerCount());
        }
    }

    @Test
    void zeroGraceAndCloseForceCloseImmediately() {
        AtomicInteger zeroForceClosed = new AtomicInteger();
        try (McpSessionRetirement zeroGrace = new McpSessionRetirement(Duration.ZERO, 2)) {
            zeroGrace.retireServer(NAMESPACE_A, "sel-1", server(Mono.never(), zeroForceClosed), false);
            assertEquals(1, zeroForceClosed.get());
            assertEquals(0, zeroGrace.retiringServerCount());
        }

        AtomicInteger closeForceClosed = new AtomicInteger();
        McpSessionRetirement closing = new McpSessionRetirement(Duration.ofMinutes(5), 2);
        closing.retireServer(NAMESPACE_A, "sel-1", server(Mono.never(), closeForceClosed), false);
        assertEquals(1, closing.retiringServerCount());
        closing.close();
        assertEquals(1, closeForceClosed.get());
        assertEquals(0, closing.retiringServerCount());
    }

    private static RetiredMcpServer server(final Mono<Void> graceful, final AtomicInteger forceClosed) {
        return new RetiredMcpServer() {
            @Override
            public Mono<Void> closeGracefully() {
                return graceful;
            }

            @Override
            public void forceClose() {
                forceClosed.incrementAndGet();
            }
        };
    }

    private static void triggerWithdrawal(final McpSessionRetirement retirement, final String action,
                                          final SelectorData selector, final RuleData rule) {
        switch (action) {
            case "plugin-disable" -> retirement.pluginUpdated(PluginData.builder()
                    .namespaceId(NAMESPACE_A).enabled(false).build());
            case "plugin-withdraw" -> retirement.pluginWithdrawn(NAMESPACE_A);
            case "selector-disable" -> retirement.selectorUpdated(selector(NAMESPACE_A, selector.getId(), false, "{}"));
            case "selector-remove" -> retirement.selectorRemoved(selector);
            case "rule-disable" -> retirement.ruleUpdated(rule(NAMESPACE_A, selector.getId(), rule.getId(), "toolA", false, "{}"));
            case "rule-remove" -> retirement.ruleRemoved(rule);
            default -> throw new IllegalArgumentException("Unknown action: " + action);
        }
    }

    private static SelectorData selector(final String namespaceId, final String id, final boolean enabled, final String handle) {
        ConditionData condition = new ConditionData();
        condition.setParamType("uri");
        condition.setOperator("match");
        condition.setParamName("/");
        condition.setParamValue("/mcp/**");
        return SelectorData.builder()
                .id(id)
                .namespaceId(namespaceId)
                .type(1)
                .matchMode(0)
                .continued(true)
                .sort(1)
                .enabled(enabled)
                .handle(handle)
                .conditionList(List.of(condition))
                .build();
    }

    private static RuleData rule(final String namespaceId, final String selectorId, final String id,
                                 final String name, final boolean enabled, final String handle) {
        return RuleData.builder()
                .id(id)
                .selectorId(selectorId)
                .namespaceId(namespaceId)
                .name(name)
                .matchMode(0)
                .sort(1)
                .enabled(enabled)
                .handle(handle)
                .conditionDataList(List.of())
                .build();
    }
}

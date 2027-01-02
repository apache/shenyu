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

package org.apache.shenyu.plugin.divide.handler;

import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.test.StepVerifier;

import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Unit tests for {@link DivideStreamRetirement}.
 */
class DivideStreamRetirementTest {

    private static final String NAMESPACE_A = "ns-a";

    private static final String NAMESPACE_B = "ns-b";

    @BeforeAll
    static void initSpringBeanUtils() {
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(context);
    }

    @Test
    void rejectsInvalidConfiguration() {
        assertThrows(NullPointerException.class, () -> new DivideStreamRetirement(null, 1));
        assertThrows(IllegalArgumentException.class, () -> new DivideStreamRetirement(Duration.ofMillis(-1), 1));
        assertThrows(IllegalArgumentException.class, () -> new DivideStreamRetirement(Duration.ZERO, 0));
        assertThrows(IllegalArgumentException.class, () -> new DivideStreamRetirement(Duration.ZERO, -5));
        assertThrows(IllegalArgumentException.class, () -> new DivideStreamRetirement(Duration.ofSeconds(Long.MAX_VALUE), 1));
    }

    @Test
    void capacityBoundRejectsExcessRequestsAndReleasesSlots() {
        SelectorData selector = selector(NAMESPACE_A, "sel-1", true, "{}");
        RuleData rule = rule(NAMESPACE_A, "sel-1", "rule-1", true, "{\"timeout\":3000}");
        Sinks.Empty<Void> finish = Sinks.empty();
        AtomicInteger calls = new AtomicInteger();

        try (DivideStreamRetirement retirement = new DivideStreamRetirement(Duration.ofMinutes(1), 1)) {
            MockServerWebExchange first = MockServerWebExchange.from(MockServerHttpRequest.get("/stream"));
            MockServerWebExchange overflow = MockServerWebExchange.from(MockServerHttpRequest.get("/stream"));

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

            MockServerWebExchange failing = MockServerWebExchange.from(MockServerHttpRequest.get("/stream"));
            StepVerifier.create(retirement.track(failing, selector, rule, () -> Mono.error(new IllegalStateException("boom"))))
                    .expectError(IllegalStateException.class)
                    .verify(Duration.ofSeconds(2));
            assertEquals(0, retirement.size());
        }
    }

    @Test
    void identicalReplaysDoNotStartGrace() {
        SelectorData selector = selector(NAMESPACE_A, "sel-1", true, "{\"a\":1,\"b\":2}");
        RuleData rule = rule(NAMESPACE_A, "sel-1", "rule-1", true, "{\"loadBalance\":\"random\",\"retry\":0}");
        Upstream u1 = upstream("127.0.0.1:8081", 10, Map.of("env", "stable"));
        Upstream u2 = upstream("127.0.0.1:8082", 20, Map.of("env", "canary"));
        Sinks.Empty<Void> finish = Sinks.empty();

        try (DivideStreamRetirement retirement = new DivideStreamRetirement(Duration.ofMinutes(1), 2)) {
            retirement.pluginUpdated(PluginData.builder().namespaceId(NAMESPACE_A).enabled(true)
                    .config("{\"k1\":\"v1\",\"k2\":\"v2\"}").build());
            retirement.upstreamsUpdated(NAMESPACE_A, "sel-1", List.of(u1, u2));

            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/stream"));
            StepVerifier.create(retirement.track(exchange, selector, rule, finish::asMono))
                    .then(() -> {
                        retirement.pluginUpdated(PluginData.builder().namespaceId(NAMESPACE_A).enabled(true)
                                .config("{\"k2\":\"v2\",\"k1\":\"v1\"}").build());
                        retirement.selectorUpdated(selector(NAMESPACE_A, "sel-1", true, "{\"b\":2,\"a\":1}"));
                        retirement.ruleUpdated(rule(NAMESPACE_A, "sel-1", "rule-1", true, "{\"retry\":0,\"loadBalance\":\"random\"}"));
                        retirement.upstreamsUpdated(NAMESPACE_A, "sel-1", List.of(u2, u1));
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
        SelectorData selectorA = selector(NAMESPACE_A, "sel-1", true, "{}");
        RuleData ruleA = rule(NAMESPACE_A, "sel-1", "rule-1", true, "{\"retry\":0}");
        Sinks.Empty<Void> finish = Sinks.empty();

        try (DivideStreamRetirement retirement = new DivideStreamRetirement(Duration.ZERO, 2)) {
            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/stream"));
            StepVerifier.create(retirement.track(exchange, selectorA, ruleA, finish::asMono))
                    .then(() -> {
                        retirement.pluginUpdated(PluginData.builder().namespaceId(NAMESPACE_B).enabled(true)
                                .config("{\"changed\":true}").build());
                        retirement.pluginWithdrawn(NAMESPACE_B);
                        retirement.selectorRemoved(selector(NAMESPACE_B, "sel-1", true, "{}"));
                        retirement.ruleRemoved(rule(NAMESPACE_B, "sel-1", "rule-1", true, "{\"retry\":0}"));
                        retirement.upstreamsUpdated(NAMESPACE_B, "sel-1", List.of(upstream("127.0.0.1:9090", 1, Map.of())));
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
        SelectorData selector = selector(NAMESPACE_A, "sel-1", true, "{}");
        RuleData rule = rule(NAMESPACE_A, "sel-1", "rule-1", true, "{\"retry\":0}");

        try (DivideStreamRetirement retirement = new DivideStreamRetirement(Duration.ofMillis(350), 2)) {
            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/stream"));
            StepVerifier.create(retirement.track(exchange, selector, rule, Mono::never))
                    .then(() -> {
                        retirement.ruleUpdated(rule(NAMESPACE_A, "sel-1", "rule-1", true, "{\"retry\":1}"));
                        assertEquals(1, retirement.snapshot().retiring());
                        assertTrue(retirement.snapshot().remainingMillis() > 0);
                    })
                    .thenAwait(Duration.ofMillis(120))
                    .then(() -> {
                        final long remainingBefore = retirement.snapshot().remainingMillis();
                        retirement.ruleUpdated(rule(NAMESPACE_A, "sel-1", "rule-1", true, "{\"retry\":2}"));
                        retirement.upstreamsUpdated(NAMESPACE_A, "sel-1", List.of(upstream("127.0.0.1:8083", 1, Map.of())));
                        assertEquals(1, retirement.snapshot().retiring());
                        assertTrue(retirement.snapshot().remainingMillis() <= remainingBefore);
                    })
                    .verifyComplete();
            assertEquals(HttpStatus.SERVICE_UNAVAILABLE, exchange.getResponse().getStatusCode());
            assertEquals(0, retirement.size());
            assertEquals(0, retirement.snapshot().retiring());
        }
    }

    @Test
    void zeroGraceImmediatelyRetiresOnOrdinaryReplacement() {
        SelectorData selector = selector(NAMESPACE_A, "sel-1", true, "{}");
        RuleData rule = rule(NAMESPACE_A, "sel-1", "rule-1", true, "{\"retry\":0}");

        try (DivideStreamRetirement retirement = new DivideStreamRetirement(Duration.ZERO, 1)) {
            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/stream"));
            StepVerifier.create(retirement.track(exchange, selector, rule, Mono::never))
                    .then(() -> retirement.upstreamsUpdated(NAMESPACE_A, "sel-1",
                            List.of(upstream("127.0.0.1:8089", 1, Map.of()))))
                    .verifyComplete();
            assertEquals(HttpStatus.SERVICE_UNAVAILABLE, exchange.getResponse().getStatusCode());
            assertEquals(0, retirement.size());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {
        "plugin-disable",
        "plugin-withdraw",
        "selector-disable",
        "selector-remove",
        "rule-disable",
        "rule-remove",
        "upstreams-remove"
    })
    void explicitWithdrawalImmediatelyInterruptsSessionInGrace(final String action) {
        SelectorData selector = selector(NAMESPACE_A, "sel-1", true, "{}");
        RuleData rule = rule(NAMESPACE_A, "sel-1", "rule-1", true, "{\"retry\":0}");

        try (DivideStreamRetirement retirement = new DivideStreamRetirement(Duration.ofMinutes(5), 1)) {
            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/stream"));
            StepVerifier.create(retirement.track(exchange, selector, rule, Mono::never))
                    .then(() -> {
                        retirement.ruleUpdated(rule(NAMESPACE_A, "sel-1", "rule-1", true, "{\"retry\":1}"));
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
    void closeAbortsTrackedSessionsAndRejectsFurtherAdmissions() {
        SelectorData selector = selector(NAMESPACE_A, "sel-1", true, "{}");
        RuleData rule = rule(NAMESPACE_A, "sel-1", "rule-1", true, "{\"retry\":0}");
        DivideStreamRetirement retirement = new DivideStreamRetirement(Duration.ofMinutes(1), 2);
        MockServerWebExchange active = MockServerWebExchange.from(MockServerHttpRequest.get("/stream"));

        StepVerifier.create(retirement.track(active, selector, rule, Mono::never))
                .then(retirement::close)
                .verifyComplete();

        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, active.getResponse().getStatusCode());
        assertEquals(0, retirement.size());

        MockServerWebExchange afterClose = MockServerWebExchange.from(MockServerHttpRequest.get("/stream"));
        StepVerifier.create(retirement.track(afterClose, selector, rule, Mono::empty)).verifyComplete();
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, afterClose.getResponse().getStatusCode());
    }

    private static void triggerWithdrawal(final DivideStreamRetirement retirement, final String action,
                                          final SelectorData selector, final RuleData rule) {
        switch (action) {
            case "plugin-disable" -> retirement.pluginUpdated(PluginData.builder()
                    .namespaceId(NAMESPACE_A).enabled(false).build());
            case "plugin-withdraw" -> retirement.pluginWithdrawn(NAMESPACE_A);
            case "selector-disable" -> retirement.selectorUpdated(selector(NAMESPACE_A, selector.getId(), false, "{}"));
            case "selector-remove" -> retirement.selectorRemoved(selector);
            case "rule-disable" -> retirement.ruleUpdated(rule(NAMESPACE_A, selector.getId(), rule.getId(), false, "{}"));
            case "rule-remove" -> retirement.ruleRemoved(rule);
            case "upstreams-remove" -> retirement.upstreamsRemoved(selector.getId());
            default -> throw new IllegalArgumentException("Unknown action: " + action);
        }
    }

    private static SelectorData selector(final String namespaceId, final String id, final boolean enabled, final String handle) {
        ConditionData condition = new ConditionData();
        condition.setParamType("uri");
        condition.setOperator("match");
        condition.setParamName("/");
        condition.setParamValue("/stream/**");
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
                                 final boolean enabled, final String handle) {
        ConditionData condition = new ConditionData();
        condition.setParamType("uri");
        condition.setOperator("match");
        condition.setParamName("/");
        condition.setParamValue("/stream/**");
        return RuleData.builder()
                .id(id)
                .selectorId(selectorId)
                .namespaceId(namespaceId)
                .matchMode(0)
                .sort(1)
                .enabled(enabled)
                .handle(handle)
                .conditionDataList(List.of(condition))
                .build();
    }

    private static Upstream upstream(final String url, final int weight, final Map<String, String> labels) {
        Upstream upstream = Upstream.builder()
                .protocol("http://")
                .url(url)
                .weight(weight)
                .status(true)
                .ready(true)
                .build();
        upstream.setLabels(labels);
        return upstream;
    }
}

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

package org.apache.shenyu.plugin.divide;

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.impl.DivideRuleHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.apache.shenyu.plugin.divide.canary.DefaultCanaryDecisionService;
import org.apache.shenyu.plugin.divide.handler.DividePluginDataHandler;
import org.apache.shenyu.plugin.divide.handler.DivideStreamRetirement;
import org.apache.shenyu.plugin.divide.handler.DivideUpstreamDataHandler;
import org.apache.shenyu.plugin.httpclient.NettyHttpClientPlugin;
import org.apache.shenyu.plugin.response.ResponsePlugin;
import org.apache.shenyu.plugin.response.strategy.NettyClientMessageWriter;
import org.apache.shenyu.plugin.uri.URIPlugin;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamKey;
import org.apache.shenyu.web.handler.GlobalErrorHandler;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.http.server.reactive.ReactorHttpHandlerAdapter;
import org.springframework.web.reactive.function.client.WebClient;
import org.springframework.web.reactive.function.client.WebClientResponseException;
import org.springframework.web.server.ServerWebExchange;
import org.springframework.web.server.adapter.WebHttpHandlerBuilder;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.netty.DisposableServer;
import reactor.netty.http.client.HttpClient;
import reactor.netty.http.server.HttpServer;
import reactor.test.StepVerifier;

import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * End-to-end loopback HTTP/SSE tests for {@link DivideStreamRetirement} through
 * {@link DividePlugin}, {@link NettyHttpClientPlugin}, {@link ResponsePlugin}, and {@link GlobalErrorHandler}.
 */
class DivideStreamRetirementHttpTest {

    private static final Duration TIMEOUT = Duration.ofSeconds(10);

    private static final String FIRST_EVENT = "data: hello\n\n";

    private static final String TERMINAL_EVENT = "data: [DONE]\n\n";

    @BeforeAll
    static void initSpringBeanUtils() {
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(context);
    }

    @Test
    void upstreamReplacementRoutesNewRequestsWhileOriginalSseStreamFinishesWithinGrace() {
        Sinks.One<String> finishOriginal = Sinks.one();
        AtomicInteger replacementCalls = new AtomicInteger();
        DisposableServer replacement = HttpServer.create().host("127.0.0.1").port(0)
                .handle((request, response) -> {
                    replacementCalls.incrementAndGet();
                    return response.header("Content-Type", "text/event-stream")
                            .sendString(Flux.just("data: replacement\n\n", TERMINAL_EVENT));
                })
                .bindNow();
        try (DivideStreamRetirement retirement = new DivideStreamRetirement(Duration.ofMinutes(1), 2);
             Probe probe = new Probe(Flux.just(FIRST_EVENT).concatWith(finishOriginal.asMono()), 0, retirement)) {
            StepVerifier.create(probe.events())
                    .expectNext("hello")
                    .then(() -> {
                        probe.publishUpstream(replacement.port());
                        assertEquals(1, retirement.snapshot().retiring());
                        assertTrue(retirement.snapshot().remainingMillis() > 0);
                        StepVerifier.create(probe.events())
                                .expectNext("replacement")
                                .expectNext("[DONE]")
                                .expectComplete()
                                .verify(TIMEOUT);
                        assertEquals(1, retirement.snapshot().retiring());
                        finishOriginal.tryEmitValue(TERMINAL_EVENT);
                    })
                    .expectNext("[DONE]")
                    .expectComplete()
                    .verify(TIMEOUT);
            assertEquals(1, probe.upstreamCalls());
            assertEquals(1, replacementCalls.get());
            await().atMost(TIMEOUT).until(() -> retirement.size() == 0);
        } finally {
            replacement.disposeNow();
        }
    }

    @Test
    void repeatedReloadCannotExtendGraceAndExpiryAbortsCommittedSseAndCancelsUpstream() {
        try (DivideStreamRetirement retirement = new DivideStreamRetirement(Duration.ofMillis(600), 1);
             Probe probe = new Probe(Flux.just(FIRST_EVENT).concatWith(Flux.never()), 2, retirement)) {
            StepVerifier.create(probe.events())
                    .expectNext("hello")
                    .then(() -> probe.publishRule(1))
                    .expectNoEvent(Duration.ofMillis(150))
                    .then(() -> {
                        long remaining = retirement.snapshot().remainingMillis();
                        assertTrue(remaining > 0);
                        probe.publishRule(2);
                        assertEquals(1, retirement.snapshot().retiring());
                        assertTrue(retirement.snapshot().remainingMillis() <= remaining);
                    })
                    .expectError()
                    .verify(TIMEOUT);
            assertTrue(probe.awaitUpstreamCancelled());
            assertEquals(1, probe.upstreamCalls());
            await().atMost(TIMEOUT).until(() -> retirement.size() == 0);
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {
        "rule-delete",
        "rule-disable",
        "selector-delete",
        "selector-disable",
        "plugin-disable",
        "plugin-absent",
        "upstreams-remove"
    })
    void explicitWithdrawalInterruptsCommittedSseStreamAlreadyInGrace(final String withdrawal) {
        try (DivideStreamRetirement retirement = new DivideStreamRetirement(Duration.ofMinutes(1), 1);
             Probe probe = new Probe(Flux.just(FIRST_EVENT).concatWith(Flux.never()), 0, retirement)) {
            StepVerifier.create(probe.events())
                    .expectNext("hello")
                    .then(() -> {
                        probe.publishRule(1);
                        assertEquals(1, retirement.snapshot().retiring());
                        probe.withdraw(withdrawal);
                    })
                    .expectError()
                    .verify(TIMEOUT);
            assertTrue(probe.awaitUpstreamCancelled());
            assertEquals(1, probe.upstreamCalls());
            await().atMost(TIMEOUT).until(() -> retirement.size() == 0);
        }
    }

    @Test
    void preCommitRetirementReturns503AndCancelsUpstreamWithoutRetry() {
        try (DivideStreamRetirement retirement = new DivideStreamRetirement(Duration.ofMinutes(1), 1);
             Probe probe = new Probe(Flux.never(), 2, retirement)) {
            StepVerifier.create(probe.events())
                    .then(() -> {
                        assertTrue(probe.awaitUpstreamStarted());
                        StepVerifier.create(probe.events())
                                .expectError(WebClientResponseException.ServiceUnavailable.class)
                                .verify(TIMEOUT);
                        probe.withdraw("rule-delete");
                    })
                    .expectError(WebClientResponseException.ServiceUnavailable.class)
                    .verify(TIMEOUT);
            assertTrue(probe.awaitUpstreamCancelled());
            assertEquals(1, probe.upstreamCalls());
            await().atMost(TIMEOUT).until(() -> retirement.size() == 0);
        }
    }

    @Test
    void downstreamDisconnectDuringGraceCancelsUpstreamAndReleasesSlot() {
        try (DivideStreamRetirement retirement = new DivideStreamRetirement(Duration.ofMinutes(1), 1);
             Probe probe = new Probe(Flux.just(FIRST_EVENT).concatWith(Flux.never()), 0, retirement)) {
            StepVerifier.create(probe.events())
                    .expectNext("hello")
                    .then(() -> {
                        probe.publishRule(1);
                        assertEquals(1, retirement.snapshot().retiring());
                    })
                    .thenCancel()
                    .verify(TIMEOUT);
            assertTrue(probe.awaitUpstreamCancelled());
            await().atMost(TIMEOUT).until(() -> retirement.size() == 0);
        }
    }

    @Test
    void identicalReplayLeavesLiveSseStreamOpen() {
        Sinks.One<String> finish = Sinks.one();
        try (DivideStreamRetirement retirement = new DivideStreamRetirement(Duration.ZERO, 1);
             Probe probe = new Probe(Flux.just(FIRST_EVENT).concatWith(finish.asMono()), 0, retirement)) {
            StepVerifier.create(probe.events())
                    .expectNext("hello")
                    .then(() -> {
                        probe.replayCurrentConfig();
                        assertEquals(0, retirement.snapshot().retiring());
                        assertEquals(1, retirement.size());
                        finish.tryEmitValue(TERMINAL_EVENT);
                    })
                    .expectNext("[DONE]")
                    .expectComplete()
                    .verify(TIMEOUT);
            await().atMost(TIMEOUT).until(() -> retirement.size() == 0);
        }
    }

    /**
     * Real loopback Divide gateway fixture with Netty upstream, NettyHttpClientPlugin, ResponsePlugin, and GlobalErrorHandler.
     */
    private static final class Probe implements AutoCloseable {

        private static final AtomicInteger SEQUENCE = new AtomicInteger();

        private static final String NAMESPACE = Constants.SYS_DEFAULT_NAMESPACE_ID;

        private final String selectorId;

        private final DividePluginDataHandler pluginHandler;

        private final DivideUpstreamDataHandler upstreamHandler;

        private final DisposableServer upstream;

        private final DisposableServer gateway;

        private final AtomicInteger upstreamCalls = new AtomicInteger();

        private final CountDownLatch upstreamStarted = new CountDownLatch(1);

        private final CountDownLatch upstreamCancelled = new CountDownLatch(1);

        private volatile SelectorData selector;

        private volatile RuleData rule;

        private volatile int currentUpstreamPort;

        Probe(final Flux<String> upstreamBody, final int retryTimes, final DivideStreamRetirement retirement) {
            this.selectorId = "divide-stream-retirement-" + SEQUENCE.incrementAndGet();
            DivideProfileRoutes profileRoutes = new DivideProfileRoutes(NAMESPACE);
            UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(5, 10_000L);
            this.pluginHandler = new DividePluginDataHandler(null, profileRoutes, breaker, retirement);
            this.upstreamHandler = new DivideUpstreamDataHandler(null, profileRoutes, breaker, retirement);
            this.upstream = HttpServer.create().host("127.0.0.1").port(0)
                    .handle((request, response) -> {
                        upstreamCalls.incrementAndGet();
                        upstreamStarted.countDown();
                        if (Flux.never().equals(upstreamBody)) {
                            return Mono.<Void>never().doOnCancel(upstreamCancelled::countDown);
                        }
                        return response.header("Content-Type", "text/event-stream")
                                .sendString(upstreamBody.doOnCancel(upstreamCancelled::countDown))
                                .then();
                    })
                    .bindNow();
            this.selector = buildSelector(true);
            this.pluginHandler.handlerSelector(this.selector);
            publishRule(retryTimes);
            publishUpstream(this.upstream.port());

            DividePlugin dividePlugin = new DividePlugin(new DefaultCanaryDecisionService(), profileRoutes, breaker, retirement);
            List<ShenyuPlugin> downstreamPlugins = List.of(
                    new URIPlugin(),
                    new NettyHttpClientPlugin(HttpClient.create().disableRetry(true), Constants.BYTES_PER_MB),
                    new ResponsePlugin(Map.of(RpcTypeEnum.HTTP.getName(), new NettyClientMessageWriter()))
            );
            ReactorHttpHandlerAdapter adapter = new ReactorHttpHandlerAdapter(
                    WebHttpHandlerBuilder.webHandler(exchange -> {
                        ShenyuContext context = new ShenyuContext();
                        context.setRpcType(RpcTypeEnum.HTTP.getName());
                        context.setPath("/events");
                        context.setRealUrl("/events");
                        context.setHttpMethod("GET");
                        exchange.getAttributes().put(Constants.CONTEXT, context);
                        return dividePlugin.doExecute(exchange, new SimplePluginChain(downstreamPlugins), selector, rule);
                    }).exceptionHandler(new GlobalErrorHandler()).build());
            try {
                this.gateway = HttpServer.create().host("127.0.0.1").port(0).handle(adapter).bindNow();
            } catch (RuntimeException ex) {
                this.upstream.disposeNow();
                throw ex;
            }
        }

        private SelectorData buildSelector(final boolean enabled) {
            return SelectorData.builder()
                    .id(selectorId)
                    .namespaceId(NAMESPACE)
                    .pluginName(PluginEnum.DIVIDE.getName())
                    .type(1)
                    .matchMode(0)
                    .continued(true)
                    .sort(1)
                    .enabled(enabled)
                    .handle("[]")
                    .conditionList(List.of())
                    .build();
        }

        void publishRule(final int retryTimes) {
            DivideRuleHandle handle = DivideRuleHandle.newInstance();
            handle.setRetry(retryTimes);
            handle.setTimeout(30_000L);
            RuleData updated = RuleData.builder()
                    .id("rule-" + selectorId)
                    .selectorId(selectorId)
                    .namespaceId(NAMESPACE)
                    .pluginName(PluginEnum.DIVIDE.getName())
                    .matchMode(0)
                    .sort(1)
                    .enabled(true)
                    .handle(GsonUtils.getGson().toJson(handle))
                    .conditionDataList(List.of())
                    .build();
            this.rule = updated;
            pluginHandler.handlerRule(updated);
        }

        void publishUpstream(final int port) {
            this.currentUpstreamPort = port;
            DiscoveryUpstreamData data = DiscoveryUpstreamData.builder()
                    .protocol("http://")
                    .url("127.0.0.1:" + port)
                    .weight(100)
                    .status(0)
                    .props("{\"healthCheckEnabled\":false}")
                    .namespaceId(NAMESPACE)
                    .build();
            DiscoverySyncData syncData = new DiscoverySyncData();
            syncData.setSelectorId(selectorId);
            syncData.setPluginName(PluginEnum.DIVIDE.getName());
            syncData.setNamespaceId(NAMESPACE);
            syncData.setUpstreamDataList(List.of(data));
            upstreamHandler.handlerDiscoveryUpstreamData(syncData);
        }

        void replayCurrentConfig() {
            pluginHandler.handlerPlugin(PluginData.builder().namespaceId(NAMESPACE).enabled(true).config("").build());
            pluginHandler.handlerSelector(selector);
            pluginHandler.handlerRule(rule);
            publishUpstream(currentUpstreamPort);
        }

        void withdraw(final String action) {
            switch (action) {
                case "rule-delete" -> pluginHandler.removeRule(rule);
                case "rule-disable" -> pluginHandler.handlerRule(RuleData.builder()
                        .id(rule.getId())
                        .selectorId(selectorId)
                        .namespaceId(NAMESPACE)
                        .pluginName(PluginEnum.DIVIDE.getName())
                        .enabled(false)
                        .handle(rule.getHandle())
                        .build());
                case "selector-delete" -> pluginHandler.removeSelector(selector);
                case "selector-disable" -> pluginHandler.handlerSelector(buildSelector(false));
                case "plugin-disable" -> pluginHandler.handlerPlugin(PluginData.builder()
                        .namespaceId(NAMESPACE).name(PluginEnum.DIVIDE.getName()).enabled(false).build());
                case "plugin-absent" -> pluginHandler.onPluginSnapshotAbsent(NAMESPACE);
                case "upstreams-remove" -> upstreamHandler.removeDiscoveryUpstreamData(
                        new DiscoveryUpstreamKey(PluginEnum.DIVIDE.getName(), selectorId, null));
                default -> throw new IllegalArgumentException("Unknown withdrawal: " + action);
            }
        }

        Flux<String> events() {
            return WebClient.create()
                    .get()
                    .uri("http://127.0.0.1:" + gateway.port() + "/events")
                    .retrieve()
                    .bodyToFlux(String.class);
        }

        int upstreamCalls() {
            return upstreamCalls.get();
        }

        boolean awaitUpstreamStarted() {
            return awaitLatch(upstreamStarted);
        }

        boolean awaitUpstreamCancelled() {
            return awaitLatch(upstreamCancelled);
        }

        private static boolean awaitLatch(final CountDownLatch latch) {
            try {
                return latch.await(TIMEOUT.toMillis(), TimeUnit.MILLISECONDS);
            } catch (InterruptedException ex) {
                Thread.currentThread().interrupt();
                return false;
            }
        }

        @Override
        public void close() {
            gateway.disposeNow();
            upstream.disposeNow();
            pluginHandler.removeRule(rule);
            pluginHandler.removeSelector(selector);
            UpstreamCacheManager.getInstance().removeByKey(selectorId);
        }
    }

    private static final class SimplePluginChain implements ShenyuPluginChain {

        private final List<ShenyuPlugin> plugins;

        private final int index;

        private SimplePluginChain(final List<ShenyuPlugin> plugins) {
            this(plugins, 0);
        }

        private SimplePluginChain(final List<ShenyuPlugin> plugins, final int index) {
            this.plugins = plugins;
            this.index = index;
        }

        @Override
        public Mono<Void> execute(final ServerWebExchange exchange) {
            if (index >= plugins.size()) {
                return Mono.empty();
            }
            ShenyuPlugin plugin = plugins.get(index);
            return plugin.execute(exchange, new SimplePluginChain(plugins, index + 1));
        }
    }
}

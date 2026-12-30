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

package org.apache.shenyu.bootstrap.http;

import io.micrometer.core.instrument.simple.SimpleMeterRegistry;
import io.netty.buffer.Unpooled;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.HttpRouteResponseHeaders;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.alert.AlarmService;
import org.apache.shenyu.plugin.divide.DividePlugin;
import org.apache.shenyu.plugin.divide.handler.DividePluginDataHandler;
import org.apache.shenyu.plugin.httpclient.NettyHttpClientPlugin;
import org.apache.shenyu.plugin.httpclient.WebClientPlugin;
import org.apache.shenyu.plugin.response.ResponsePlugin;
import org.apache.shenyu.plugin.response.strategy.MessageWriter;
import org.apache.shenyu.plugin.response.strategy.NettyClientMessageWriter;
import org.apache.shenyu.plugin.response.strategy.WebClientMessageWriter;
import org.apache.shenyu.plugin.uri.URIPlugin;
import org.apache.shenyu.web.handler.GlobalErrorHandler;
import org.apache.shenyu.web.handler.ShenyuWebHandler;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.reactivestreams.Publisher;
import org.springframework.boot.context.properties.bind.Bindable;
import org.springframework.boot.context.properties.bind.Binder;
import org.springframework.boot.context.properties.source.MapConfigurationPropertySource;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.http.client.reactive.ReactorClientHttpConnector;
import org.springframework.http.server.reactive.ReactorHttpHandlerAdapter;
import org.springframework.web.reactive.function.client.WebClient;
import org.springframework.web.server.ServerWebExchange;
import org.springframework.web.server.adapter.WebHttpHandlerBuilder;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Signal;
import reactor.core.publisher.Sinks;
import reactor.core.scheduler.Scheduler;
import reactor.netty.DisposableServer;
import reactor.netty.http.client.HttpClient;
import reactor.netty.http.server.HttpServer;
import reactor.netty.http.server.HttpServerRequest;
import reactor.netty.http.server.HttpServerResponse;
import reactor.netty.resources.ConnectionProvider;

import java.lang.reflect.Field;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class SharedHttpRequestDeadlineTest {

    private static final String LOOPBACK = "127.0.0.1";

    private static final String PATH = "/deadline-boundary";

    private static final String HOLD_PATH = "/hold-probe-worker";

    private static final String FRONT_CHECK_PATH = "/plugin-check";

    private static final String POOL_HOLDER_PATH = "/hold-origin-connection";

    private static final long ROUTE_MILLIS = 450L;

    private static final Duration PRE_DIVIDE_DELAY = Duration.ofMillis(750);

    private static final Duration UPSTREAM_DELAY = Duration.ofMillis(1100);

    @ParameterizedTest
    @ValueSource(strings = {"netty", "webclient"})
    void queuePluginCallAndTwoAttemptsConsumeOneBudget(final String transport) throws Exception {
        try (GatewayFixture fixture = new GatewayFixture(transport, 1500)) {
            fixture.configure("{\"timeout\":550,\"retry\":1,\"retryBackOffSpec\":\"default\"}");
            fixture.origin.scenario.set(Scenario.COMBINED);
            final CompletableFuture<Observation> holder = request(fixture.gateway, HOLD_PATH).toFuture();
            final CompletableFuture<Observation> timed;
            try {
                assertTrue(fixture.queue.workerBusy.await(3, TimeUnit.SECONDS));
                timed = request(fixture.gateway, PATH).toFuture();
                assertTrue(fixture.queue.queued.await(3, TimeUnit.SECONDS));
                assertThrows(TimeoutException.class, () -> timed.get(320, TimeUnit.MILLISECONDS));
            } finally {
                fixture.queue.releaseWorker.countDown();
            }
            assertEquals(204, holder.get(3, TimeUnit.SECONDS).status());
            try {
                assertTrue(fixture.origin.frontCheckArrived.await(3, TimeUnit.SECONDS));
                assertThrows(TimeoutException.class, () -> timed.get(380, TimeUnit.MILLISECONDS));
            } finally {
                fixture.origin.releaseFrontCheck.tryEmitEmpty();
            }
            final Observation result = timed.get(3, TimeUnit.SECONDS);
            assertEquals(504, result.status(), result.toString());
            assertTrue(result.body().contains("Shared HTTP request deadline exceeded"), result.toString());
            assertEquals(2, fixture.origin.calls.get());
            assertEquals(1, fixture.expirations());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"netty", "webclient"})
    void scopesTheAdmissionDeadlineToTheExactOriginalPath(final String transport) throws Exception {
        try (GatewayFixture fixture = new GatewayFixture(transport, 500)) {
            fixture.configure("{\"timeout\":2000}");
            fixture.origin.scenario.set(Scenario.DELAY_BEFORE_DIVIDE);
            final Observation other = request(fixture.gateway, PATH + "-other").block(Duration.ofSeconds(4));
            assertNotNull(other);
            assertEquals(200, other.status());
            final Observation selected = request(fixture.gateway, PATH + "?q=1").block(Duration.ofSeconds(4));
            assertNotNull(selected);
            assertEquals(504, selected.status());
            assertEquals(1, fixture.origin.calls.get());
            assertEquals(1, fixture.expirations());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"netty", "webclient"})
    void admissionCancelsTheFrontPluginBeforeDivide(final String transport) throws Exception {
        try (GatewayFixture fixture = new GatewayFixture(transport, 500)) {
            fixture.configure("{\"timeout\":2000}");
            fixture.origin.scenario.set(Scenario.STALLED_FRONT);
            final Observation response = request(fixture.gateway);
            assertEquals(504, response.status(), response.toString());
            assertTrue(fixture.queue.frontCancelled.await(1, TimeUnit.SECONDS));
            assertNull(fixture.admissionAgeAtDivide.get());
            assertEquals(0, fixture.origin.calls.get());
            assertEquals(1, fixture.expirations());
            assertTrue(response.elapsedMs() >= 500 && response.elapsedMs() < 2000, response.toString());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"netty", "webclient"})
    void admissionExpiresWhileTheOnlyWorkerIsStillOccupied(final String transport) throws Exception {
        try (GatewayFixture fixture = new GatewayFixture(transport, 500)) {
            fixture.configure("{\"timeout\":2000}");
            fixture.origin.scenario.set(Scenario.QUEUED);
            final CompletableFuture<Observation> holder = request(fixture.gateway, HOLD_PATH).toFuture();
            try {
                assertTrue(fixture.queue.workerBusy.await(3, TimeUnit.SECONDS));
                final Observation waiting = request(fixture.gateway, PATH).block(Duration.ofSeconds(2));
                assertNotNull(waiting);
                assertEquals(504, waiting.status(), waiting.toString());
                assertTrue(waiting.elapsedMs() >= 500, waiting.toString());
                assertNull(fixture.admissionAgeAtDivide.get());
            } finally {
                fixture.queue.releaseWorker.countDown();
            }
            assertEquals(204, holder.get(3, TimeUnit.SECONDS).status());
            fixture.scheduler.schedule(() -> fixture.queue.drained.countDown());
            assertTrue(fixture.queue.drained.await(3, TimeUnit.SECONDS));
            assertNull(fixture.admissionAgeAtDivide.get());
            assertEquals(0, fixture.origin.calls.get());
            assertEquals(1, fixture.expirations());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"netty", "webclient"})
    void legacyRouteTimeoutStartsAtDivide(final String transport) throws Exception {
        try (GatewayFixture fixture = new GatewayFixture(transport)) {
            fixture.configure("{\"requestTimeout\":" + ROUTE_MILLIS + ",\"timeout\":2000,\"retry\":0}");
            final Observation fast = request(fixture.gateway);
            assertEquals(200, fast.status(), fast.toString());
            assertEquals("{}", fast.body());
            final String normalRequest = fixture.origin.observedRequest.get();

            final int beforeDelay = fixture.origin.calls.get();
            fixture.origin.scenario.set(Scenario.DELAY_BEFORE_DIVIDE);
            final Observation beforeDivide = request(fixture.gateway);
            final long beforeDivideAge = fixture.admissionAgeAtDivide.get().toMillis();
            assertEquals(200, beforeDivide.status(), beforeDivide.toString());
            assertEquals(beforeDelay + 1, fixture.origin.calls.get());
            assertEquals(0, fixture.expirations());
            assertTrue(beforeDivideAge >= ROUTE_MILLIS, beforeDivide.toString());

            fixture.origin.scenario.set(Scenario.SLOW_HEADERS);
            final Observation headers = request(fixture.gateway);
            assertEquals(504, headers.status(), headers.toString());

            fixture.origin.scenario.set(Scenario.SSE);
            final Observation sse = request(fixture.gateway);
            assertEquals(200, sse.status(), sse.toString());
            assertEquals(normalRequest, fixture.origin.observedRequest.get());
            assertEquals("application/json", fast.contentType());
            assertEquals("text/event-stream", sse.contentType());
            assertEquals("data: item\n\n", sse.body());

            fixture.origin.scenario.set(Scenario.QUEUED);
            fixture.queue.verify(fixture.gateway, fixture.admissionAgeAtDivide, 200);
            assertEquals(beforeDelay + 4, fixture.origin.calls.get());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"netty", "webclient"})
    void appliesDifferentDeadlinesToFiniteAndStreamingResponses(final String transport) throws Exception {
        try (GatewayFixture fixture = new GatewayFixture(transport, 450)) {
            fixture.configure("{\"timeout\":2000,\"retry\":0}");
            fixture.origin.scenario.set(Scenario.SLOW_STREAM_BODY);
            final Observation sse = request(fixture.gateway);
            assertEquals(200, sse.status(), sse.toString());
            assertEquals("data: first\n\ndata: last\n\n", sse.body());
            assertTrue(sse.elapsedMs() > ROUTE_MILLIS);

            fixture.origin.scenario.set(Scenario.SLOW_FINITE_BODY);
            final CountDownLatch noBodyCancellation = fixture.origin.observeCancellation();
            final Observation stalled = request(fixture.gateway);
            assertEquals(504, stalled.status(), stalled.toString());
            assertTrue(stalled.body().contains("Shared HTTP request deadline exceeded"), stalled.toString());
            assertTrue(noBodyCancellation.await(3, TimeUnit.SECONDS));

            fixture.origin.scenario.set(Scenario.PARTIAL_FINITE_BODY);
            final CountDownLatch partialCancellation = fixture.origin.observeCancellation();
            final int beforePartial = fixture.origin.calls.get();
            final Signal<Observation> partial = request(fixture.gateway, PATH).materialize().block(Duration.ofSeconds(8));
            assertNotNull(partial);
            assertTrue(partial.isOnError(), partial.toString());
            assertEquals(200, fixture.committedStatus.get());
            assertTrue(partialCancellation.await(3, TimeUnit.SECONDS));
            assertEquals(beforePartial + 1, fixture.origin.calls.get());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"netty", "webclient"})
    void onlyTheAcceptedUpstreamContentTypeCanReleaseTheSharedLimit(final String transport) throws Exception {
        try (GatewayFixture fixture = new GatewayFixture(transport, 450)) {
            fixture.configure("{\"timeout\":2000,\"retry\":0}");
            fixture.origin.scenario.set(Scenario.GATEWAY_ONLY_SSE_HEADER);
            final Observation response = request(fixture.gateway);
            assertEquals(504, response.status(), response.toString());
            assertTrue(response.body().contains("Shared HTTP request deadline exceeded"));
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"netty", "webclient"})
    void cancelsPendingAcquisitionAndKeepsThePoolUsable(final String transport) throws Exception {
        try (GatewayFixture fixture = new GatewayFixture(transport, 450)) {
            fixture.configure("{\"timeout\":2000,\"retry\":0}");
            final CompletableFuture<Integer> holder = fixture.upstreamTransport.get().uri(fixture.origin.url(POOL_HOLDER_PATH))
                    .responseSingle((response, body) -> body.thenReturn(response.status().code())).toFuture();
            try {
                assertTrue(fixture.origin.poolHolderArrived.await(3, TimeUnit.SECONDS));
                final Observation waiting = request(fixture.gateway);
                assertEquals(504, waiting.status(), waiting.toString());
                assertEquals(1, fixture.origin.calls.get());
            } finally {
                fixture.origin.releasePoolHolder.tryEmitEmpty();
            }
            assertEquals(200, holder.get(3, TimeUnit.SECONDS));
            assertEquals(200, request(fixture.gateway).status());
            assertEquals(2, fixture.origin.calls.get());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"netty", "webclient"})
    void sharedBudgetAloneReleasesACommittedResponse(final String transport) throws Exception {
        try (GatewayFixture fixture = new GatewayFixture(transport, 700)) {
            fixture.configure("{\"timeout\":2000,\"retry\":0}");
            fixture.origin.scenario.set(Scenario.PARTIAL_FINITE_BODY);
            final CountDownLatch cancelled = fixture.origin.observeCancellation();

            final Signal<Observation> expired = request(fixture.gateway, PATH).materialize().block(Duration.ofSeconds(8));
            assertNotNull(expired);
            assertTrue(expired.isOnError(), expired.toString());
            assertEquals(200, fixture.committedStatus.get());
            assertTrue(cancelled.await(3, TimeUnit.SECONDS));

            fixture.origin.scenario.set(Scenario.FAST);
            final Observation next = request(fixture.gateway);
            assertEquals(200, next.status(), next.toString());
            assertEquals("application/json", next.contentType());
            assertEquals(2, fixture.origin.calls.get());
            assertEquals(1, fixture.expirations());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"netty", "webclient"})
    void downstreamCancellationReleasesTheOriginalUpstreamCall(final String transport) throws Exception {
        try (GatewayFixture fixture = new GatewayFixture(transport, 5000)) {
            fixture.configure("{\"timeout\":4000,\"retry\":0}");
            fixture.origin.scenario.set(Scenario.SLOW_HEADERS);
            final CountDownLatch arrived = fixture.origin.observeArrival();
            final CountDownLatch cancelled = fixture.origin.observeCancellation();
            final CompletableFuture<Observation> request = request(fixture.gateway, PATH).toFuture();
            try {
                assertTrue(arrived.await(3, TimeUnit.SECONDS));
                assertTrue(request.cancel(true));
                assertTrue(cancelled.await(3, TimeUnit.SECONDS));
                fixture.origin.scenario.set(Scenario.FAST);
                assertEquals(200, request(fixture.gateway).status());
                assertEquals(2, fixture.origin.calls.get());
            } finally {
                request.cancel(true);
            }
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"netty", "webclient"})
    void recreatesMissingResponseHeadersForAnOptedInRoute(final String transport) throws Exception {
        try (GatewayFixture fixture = new GatewayFixture(transport, 1500)) {
            fixture.configure("{\"requestTimeout\":300,\"timeout\":2000,\"retry\":0}");
            fixture.origin.scenario.set(Scenario.MISSING_BUDGET_HEADERS);
            final Observation response = request(fixture.gateway);
            assertEquals(504, response.status(), response.toString());
            assertTrue(response.body().contains("HTTPRoute deadline exceeded"), response.toString());
            assertEquals(0, fixture.expirations());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"netty", "webclient"})
    void preservesTheEarlierHttpRouteDeadline(final String transport) throws Exception {
        try (GatewayFixture fixture = new GatewayFixture(transport, 900)) {
            fixture.configure("{\"requestTimeout\":250,\"timeout\":2000,\"retry\":0}");
            fixture.origin.scenario.set(Scenario.SLOW_HEADERS);
            final Observation response = request(fixture.gateway);
            assertEquals(504, response.status(), response.toString());
            assertTrue(response.body().contains("HTTPRoute deadline exceeded"), response.toString());
            assertEquals(0, fixture.expirations());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"netty", "webclient"})
    void keepsTheSameBudgetAcrossRetryBackoff(final String transport) throws Exception {
        try (GatewayFixture fixture = new GatewayFixture(transport, 450)) {
            fixture.configure("{\"timeout\":150,\"retry\":2,\"retryBackOffSpec\":\"fixed\"}");
            fixture.origin.scenario.set(Scenario.SLOW_HEADERS);
            final CountDownLatch firstAttemptCancelled = fixture.origin.observeCancellation();
            final Observation blockedRetry = request(fixture.gateway);
            assertEquals(504, blockedRetry.status(), blockedRetry.toString());
            assertTrue(blockedRetry.body().contains("Shared HTTP request deadline exceeded"));
            assertTrue(firstAttemptCancelled.await(3, TimeUnit.SECONDS));
            assertEquals(1, fixture.origin.calls.get());

            fixture.configure("{\"timeout\":160,\"retry\":1,\"retryBackOffSpec\":\"default\"}");
            fixture.origin.scenario.set(Scenario.RETRY_ONCE);
            final int beforeRetry = fixture.origin.calls.get();
            assertEquals(200, request(fixture.gateway).status());
            assertEquals(beforeRetry + 2, fixture.origin.calls.get());
        }
    }

    private static DividePlugin matchedDivide(final SelectorData selector, final RuleData rule,
                                              final AtomicReference<Duration> admissionAgeAtDivide) {
        return new DividePlugin() {
            @Override
            public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
                final Long started = exchange.getAttribute(Constants.CHAIN_START_TIME);
                assertNotNull(started);
                admissionAgeAtDivide.set(Duration.ofNanos(System.nanoTime() - started));
                return super.doExecute(exchange, chain, selector, rule);
            }
        };
    }

    private static ShenyuConfig fixedWorkerConfig(final long budgetMillis) {
        final ShenyuConfig config = new ShenyuConfig();
        new Binder(new MapConfigurationPropertySource(Map.of("shenyu.http-request-budget.paths[0]", PATH,
                "shenyu.http-request-budget.timeout-millis", budgetMillis))).bind("shenyu", Bindable.ofInstance(config));
        config.getScheduler().setEnabled(true);
        config.getScheduler().setType("fixed");
        config.getScheduler().setThreads(1);
        return config;
    }

    private static Scheduler workerScheduler(final ShenyuWebHandler handler) throws ReflectiveOperationException {
        final Field scheduler = ShenyuWebHandler.class.getDeclaredField("scheduler");
        scheduler.setAccessible(true);
        return (Scheduler) scheduler.get(handler);
    }

    private static ShenyuPlugin front(final OriginProbe origin, final QueueProbe queue) {
        return new ShenyuPlugin() {
            @Override
            public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
                if (HOLD_PATH.equals(exchange.getRequest().getPath().value())) {
                    return queue.occupyWorker(exchange);
                }
                final ShenyuContext context = new ShenyuContext();
                context.setRpcType("http");
                context.setPath(PATH);
                context.setRealUrl(PATH);
                exchange.getAttributes().put(Constants.CONTEXT, context);
                if (origin.scenario.get() == Scenario.STALLED_FRONT) {
                    return Mono.delay(Duration.ofSeconds(2)).then(Mono.defer(() -> chain.execute(exchange))).doOnCancel(queue.frontCancelled::countDown);
                }
                if (origin.scenario.get() == Scenario.MISSING_BUDGET_HEADERS) {
                    exchange.getAttributes().remove(HttpRouteResponseHeaders.ATTRIBUTE);
                }
                if (origin.scenario.get() == Scenario.COMBINED) {
                    return HttpClient.create().get().uri(origin.url(FRONT_CHECK_PATH)).responseSingle((response, body) -> body.then())
                            .then(Mono.defer(() -> chain.execute(exchange)));
                }
                return origin.scenario.get() == Scenario.DELAY_BEFORE_DIVIDE
                        ? Mono.delay(PRE_DIVIDE_DELAY).then(Mono.defer(() -> chain.execute(exchange))) : chain.execute(exchange);
            }

            @Override
            public int getOrder() {
                return 0;
            }
        };
    }

    private static ShenyuPlugin holdBeforeWriting(final AtomicReference<Scenario> scenario) {
        return new ShenyuPlugin() {
            @Override
            public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
                return scenario.get() == Scenario.SLOW_FINITE_BODY || scenario.get() == Scenario.GATEWAY_ONLY_SSE_HEADER
                        ? Mono.delay(UPSTREAM_DELAY).then(Mono.defer(() -> chain.execute(exchange))) : chain.execute(exchange);
            }

            @Override
            public int getOrder() {
                // Run after the HTTP client plugin and immediately before ResponsePlugin (420).
                return 419;
            }
        };
    }

    private static Observation request(final DisposableServer gateway) {
        return request(gateway, PATH).block(Duration.ofSeconds(8));
    }

    private static Mono<Observation> request(final DisposableServer gateway, final String path) {
        final long started = System.nanoTime();
        return HttpClient.create().disableRetry(true).headers(headers -> headers.set("Accept", "*/*"))
                .get().uri("http://" + LOOPBACK + ":" + gateway.port() + path)
                .responseSingle((response, body) -> body.asString().defaultIfEmpty("").map(value -> new Observation(response.status().code(),
                        response.responseHeaders().get("Content-Type"), value, TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - started))));
    }

    private enum Scenario {
        FAST,
        COMBINED,
        STALLED_FRONT,
        DELAY_BEFORE_DIVIDE,
        SLOW_HEADERS,
        SSE,
        QUEUED,
        SLOW_STREAM_BODY,
        SLOW_FINITE_BODY,
        PARTIAL_FINITE_BODY,
        RETRY_ONCE,
        GATEWAY_ONLY_SSE_HEADER,
        MISSING_BUDGET_HEADERS
    }

    private static final class GatewayFixture implements AutoCloseable {

        private final GenericApplicationContext context = new GenericApplicationContext();

        private final OriginProbe origin = new OriginProbe();

        private final QueueProbe queue = new QueueProbe();

        private final RuleData rule = new RuleData();

        private final SelectorData selector = new SelectorData();

        private final DividePluginDataHandler divideConfig = new DividePluginDataHandler();

        private final AtomicReference<Duration> admissionAgeAtDivide = new AtomicReference<>();

        private final SimpleMeterRegistry meters = new SimpleMeterRegistry();

        private final AtomicInteger committedStatus = new AtomicInteger();

        private final ConnectionProvider pool;

        private final HttpClient upstreamTransport;

        private final Scheduler scheduler;

        private final DisposableServer gateway;

        private GatewayFixture(final String transport) throws Exception {
            this(transport, 0);
        }

        private GatewayFixture(final String transport, final long budgetMillis) throws Exception {
            context.registerBean(ShenyuResult.class, DefaultShenyuResult::new);
            context.registerBean(ShenyuConfig.class, ShenyuConfig::new);
            context.registerBean(AlarmService.class, () -> ignored -> { });
            context.refresh();
            SpringBeanUtils.getInstance().setApplicationContext(context);
            selector.setId("deadline-boundary-" + UUID.randomUUID());
            rule.setId(selector.getId() + "-rule");
            rule.setSelectorId(selector.getId());
            UpstreamCacheManager.getInstance().submit(selector.getId(), List.of(Upstream.builder().protocol("http://")
                    .url(LOOPBACK + ":" + origin.server.port()).weight(100).status(true).healthCheckEnabled(false).build()));
            final boolean netty = "netty".equals(transport);
            pool = ConnectionProvider.builder(selector.getId()).maxConnections(1).pendingAcquireTimeout(Duration.ofSeconds(5)).build();
            upstreamTransport = HttpClient.create(pool).disableRetry(true);
            final ShenyuPlugin forward = netty ? new NettyHttpClientPlugin(upstreamTransport)
                    : new WebClientPlugin(WebClient.builder().clientConnector(new ReactorClientHttpConnector(upstreamTransport)).build());
            final MessageWriter writer = netty ? new NettyClientMessageWriter() : new WebClientMessageWriter();
            final ShenyuWebHandler handler = new ShenyuWebHandler(List.of(front(origin, queue), matchedDivide(selector, rule, admissionAgeAtDivide),
                    new URIPlugin(), forward, holdBeforeWriting(origin.scenario), new ResponsePlugin(Map.of("http", writer))), null, fixedWorkerConfig(budgetMillis));
            handler.bindTo(meters);
            scheduler = workerScheduler(handler);
            gateway = HttpServer.create().host(LOOPBACK).port(0).handle(new ReactorHttpHandlerAdapter(WebHttpHandlerBuilder.webHandler(exchange -> {
                if (origin.scenario.get() == Scenario.GATEWAY_ONLY_SSE_HEADER) {
                    exchange.getResponse().getHeaders().setContentType(MediaType.TEXT_EVENT_STREAM);
                }
                if (origin.scenario.get() == Scenario.PARTIAL_FINITE_BODY) {
                    exchange.getResponse().beforeCommit(() -> {
                        committedStatus.set(exchange.getResponse().getStatusCode().value());
                        return Mono.empty();
                    });
                }
                return queue.observeAdmission(exchange, handler, origin.scenario);
            }).exceptionHandler(new GlobalErrorHandler()).build())).bindNow();
        }

        private double expirations() {
            return meters.get("shenyu.shared.http.budget.exhausted").functionCounter().count();
        }

        private void configure(final String handle) {
            rule.setHandle(handle);
            divideConfig.handlerRule(rule);
        }

        @Override
        public void close() {
            gateway.disposeNow();
            scheduler.dispose();
            pool.disposeLater().block(Duration.ofSeconds(5));
            origin.server.disposeNow();
            divideConfig.removeRule(rule);
            UpstreamCacheManager.getInstance().removeByKey(selector.getId());
            context.close();
            meters.close();
        }
    }

    private static final class OriginProbe {

        private final AtomicReference<Scenario> scenario = new AtomicReference<>(Scenario.FAST);

        private final AtomicReference<String> observedRequest = new AtomicReference<>();

        private final AtomicInteger calls = new AtomicInteger();

        private final AtomicReference<CountDownLatch> arrived = new AtomicReference<>();

        private final AtomicReference<CountDownLatch> cancelled = new AtomicReference<>();

        private final Sinks.Empty<Void> releasePoolHolder = Sinks.empty();

        private final CountDownLatch frontCheckArrived = new CountDownLatch(1);

        private final Sinks.Empty<Void> releaseFrontCheck = Sinks.empty();

        private final CountDownLatch poolHolderArrived = new CountDownLatch(1);

        private final AtomicInteger retryCalls = new AtomicInteger();

        private final DisposableServer server = HttpServer.create().host(LOOPBACK).port(0).handle(this::serve).bindNow();

        private String url(final String path) {
            return "http://" + LOOPBACK + ":" + server.port() + path;
        }

        private CountDownLatch observeArrival() {
            final CountDownLatch latch = new CountDownLatch(1);
            arrived.set(latch);
            return latch;
        }

        private CountDownLatch observeCancellation() {
            final CountDownLatch latch = new CountDownLatch(1);
            cancelled.set(latch);
            return latch;
        }

        private Publisher<Void> serve(final HttpServerRequest request, final HttpServerResponse response) {
            if (FRONT_CHECK_PATH.equals(request.uri())) {
                frontCheckArrived.countDown();
                return releaseFrontCheck.asMono().then(Mono.defer(() -> response.send().then()));
            }
            calls.incrementAndGet();
            observedRequest.set(request.method() + " " + request.uri() + " Accept=" + request.requestHeaders().get("Accept"));
            signal(arrived);
            if (POOL_HOLDER_PATH.equals(request.uri())) {
                poolHolderArrived.countDown();
                return releasePoolHolder.asMono().then(Mono.defer(() -> response.sendString(Mono.just("held")).then()));
            }
            return switch (scenario.get()) {
                case SLOW_HEADERS, COMBINED, MISSING_BUDGET_HEADERS -> slowHeaders(response);
                case SSE -> response.header("Content-Type", "text/event-stream").sendString(Mono.just("data: item\n\n"));
                case SLOW_STREAM_BODY -> slowBody(response, "text/event-stream", "data: first\n\n", "data: last\n\n");
                case PARTIAL_FINITE_BODY -> slowBody(response, "application/json", "{\"part\":", "1}");
                case SLOW_FINITE_BODY -> response.header("Content-Type", "application/json").chunkedTransfer(true).sendHeaders().then()
                        .then(Mono.defer(() -> response.sendString(Mono.delay(UPSTREAM_DELAY).thenReturn("{}")).then())).doOnCancel(this::signalCancellation);
                case GATEWAY_ONLY_SSE_HEADER -> response.chunkedTransfer(true).sendHeaders().then()
                        .then(Mono.defer(() -> response.sendString(Mono.delay(UPSTREAM_DELAY).thenReturn("{}")).then()));
                case RETRY_ONCE -> retryCalls.getAndIncrement() == 0 ? slowHeaders(response) : normal(response);
                default -> normal(response);
            };
        }

        private Publisher<Void> normal(final HttpServerResponse response) {
            return response.header("Content-Type", "application/json").sendString(Mono.just("{}"));
        }

        private Mono<Void> slowHeaders(final HttpServerResponse response) {
            return Mono.delay(UPSTREAM_DELAY).then(Mono.defer(() -> Mono.from(normal(response)))).doOnCancel(this::signalCancellation);
        }

        private Mono<Void> slowBody(final HttpServerResponse response, final String contentType, final String first, final String last) {
            return response.header("Content-Type", contentType).chunkedTransfer(true).sendGroups(Flux.just(
                    Mono.fromSupplier(() -> Unpooled.copiedBuffer(first, StandardCharsets.UTF_8)),
                    Mono.delay(UPSTREAM_DELAY).map(ignored -> Unpooled.copiedBuffer(last, StandardCharsets.UTF_8))))
                    .then().doOnCancel(this::signalCancellation);
        }

        private void signalCancellation() {
            signal(cancelled);
        }

        private void signal(final AtomicReference<CountDownLatch> observer) {
            final CountDownLatch latch = observer.getAndSet(null);
            if (Objects.nonNull(latch)) {
                latch.countDown();
            }
        }
    }

    private static final class QueueProbe {

        private final CountDownLatch workerBusy = new CountDownLatch(1);

        private final CountDownLatch releaseWorker = new CountDownLatch(1);

        private final CountDownLatch frontCancelled = new CountDownLatch(1);

        private final CountDownLatch drained = new CountDownLatch(1);

        private final CountDownLatch queued = new CountDownLatch(1);

        private Mono<Void> occupyWorker(final ServerWebExchange exchange) {
            workerBusy.countDown();
            try {
                assertTrue(releaseWorker.await(5, TimeUnit.SECONDS));
            } catch (InterruptedException ex) {
                Thread.currentThread().interrupt();
                return Mono.error(ex);
            }
            exchange.getResponse().setStatusCode(HttpStatus.NO_CONTENT);
            return exchange.getResponse().setComplete();
        }

        private Mono<Void> observeAdmission(final ServerWebExchange exchange, final ShenyuWebHandler handler,
                                            final AtomicReference<Scenario> scenario) {
            final Mono<Void> result = handler.handle(exchange);
            return (scenario.get() == Scenario.QUEUED || scenario.get() == Scenario.COMBINED) && PATH.equals(exchange.getRequest().getPath().value())
                    ? result.doOnSubscribe(subscription -> queued.countDown()) : result;
        }

        private void verify(final DisposableServer gateway, final AtomicReference<Duration> admissionAgeAtDivide, final int expectedStatus) throws Exception {
            final CompletableFuture<Observation> held = request(gateway, HOLD_PATH).toFuture();
            final CompletableFuture<Observation> waiting;
            try {
                assertTrue(workerBusy.await(3, TimeUnit.SECONDS));
                waiting = request(gateway, PATH).toFuture();
                assertTrue(queued.await(3, TimeUnit.SECONDS));
                assertThrows(TimeoutException.class, () -> waiting.get(ROUTE_MILLIS + 150, TimeUnit.MILLISECONDS));
            } finally {
                releaseWorker.countDown();
            }
            final Observation result = waiting.get(5, TimeUnit.SECONDS);
            assertEquals(expectedStatus, result.status(), result.toString());
            assertEquals(204, held.get(5, TimeUnit.SECONDS).status());
            final long queuedMs = admissionAgeAtDivide.get().toMillis();
            assertTrue(queuedMs >= ROUTE_MILLIS);
        }
    }

    private record Observation(int status, String contentType, String body, long elapsedMs) {
    }
}

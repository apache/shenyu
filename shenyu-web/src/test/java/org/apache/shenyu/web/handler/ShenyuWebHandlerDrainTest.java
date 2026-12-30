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

package org.apache.shenyu.web.handler;

import io.netty.buffer.ByteBuf;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.utils.HttpRouteResponseHeaders;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.alert.AlarmService;
import org.apache.shenyu.plugin.base.utils.SharedHttpRequestDeadline;
import org.apache.shenyu.plugin.httpclient.NettyHttpClientPlugin;
import org.apache.shenyu.web.drain.DrainOutcome;
import org.apache.shenyu.web.drain.DrainSnapshot;
import org.apache.shenyu.web.drain.DrainState;
import org.apache.shenyu.web.drain.GatewayDrainCoordinator;
import org.apache.shenyu.web.loader.ShenyuLoaderService;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.http.server.reactive.ReactorHttpHandlerAdapter;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import org.springframework.web.server.adapter.WebHttpHandlerBuilder;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.netty.DisposableServer;
import reactor.netty.http.client.HttpClient;
import reactor.netty.http.server.HttpServer;
import reactor.test.StepVerifier;
import reactor.test.scheduler.VirtualTimeScheduler;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.concurrent.locks.LockSupport;
import java.util.function.BiFunction;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

/**
 * Tests for admission-gate rejection, handle release accounting, and uncommitted 504 header
 * restoration in {@link ShenyuWebHandler}.
 */
public final class ShenyuWebHandlerDrainTest {

    private static final String LOOPBACK = "127.0.0.1";

    private GenericApplicationContext context;

    @BeforeEach
    public void setUp() {
        GatewayRuntimeMetrics.reset();
        context = new GenericApplicationContext();
        context.registerBean(ShenyuResult.class, DefaultShenyuResult::new);
        context.registerBean(AlarmService.class, () -> ignored -> { });
        context.refresh();
        SpringBeanUtils.getInstance().setApplicationContext(context);
    }

    @AfterEach
    public void tearDown() {
        VirtualTimeScheduler.reset();
        GatewayRuntimeMetrics.reset();
        context.close();
    }

    @Test
    public void testClosedGateWrites503DirectlyWithoutMetricsOrPlugins() {
        GatewayRuntimeMetrics.setTrackingEnabled(true);
        GatewayDrainCoordinator coordinator = new GatewayDrainCoordinator(5_000L);
        coordinator.startShutdownDrain();

        AtomicBoolean pluginInvoked = new AtomicBoolean();
        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> {
                    pluginInvoked.set(true);
                    return Mono.empty();
                })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig(),
                coordinator);

        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/api/test"));
        handler.handle(exchange).block();

        assertFalse(pluginInvoked.get());
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, exchange.getResponse().getStatusCode());
        assertEquals("close", exchange.getResponse().getHeaders().getFirst(HttpHeaders.CONNECTION));
        assertNull(exchange.getResponse().getHeaders().getFirst(HttpHeaders.RETRY_AFTER));
        String body = exchange.getResponse().getBodyAsString().block();
        assertNotNull(body);
        assertTrue(body.contains(String.valueOf(ShenyuResultEnum.GATEWAY_DRAINING.getCode())));
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(1L, coordinator.snapshot().getRejected());
    }

    @Test
    public void testAllReleasePathsReleaseExactlyOnce() {
        GatewayDrainCoordinator coordinator = new GatewayDrainCoordinator(30_000L);
        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> {
                    String path = exchange.getRequest().getURI().getRawPath();
                    return switch (path) {
                        case "/error" -> Mono.error(new IllegalStateException("boom"));
                        case "/sync-throw" -> throw new IllegalStateException("sync");
                        case "/cancel" -> Mono.never();
                        default -> Mono.empty();
                    };
                })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig(),
                coordinator);

        handler.handle(MockServerWebExchange.from(MockServerHttpRequest.get("/ok"))).block();
        StepVerifier.create(handler.handle(MockServerWebExchange.from(MockServerHttpRequest.get("/error"))))
                .expectError(IllegalStateException.class).verify();
        StepVerifier.create(handler.handle(MockServerWebExchange.from(MockServerHttpRequest.get("/sync-throw"))))
                .expectError(IllegalStateException.class).verify();
        Disposable cancelled = handler.handle(MockServerWebExchange.from(MockServerHttpRequest.get("/cancel"))).subscribe();
        cancelled.dispose();

        assertEquals(0L, coordinator.snapshot().getActive());
        coordinator.startShutdownDrain();
        assertEquals(DrainState.DRAINED, coordinator.snapshot().getState());
        assertEquals(DrainOutcome.COMPLETED, coordinator.snapshot().getOutcome());
        assertEquals(0L, coordinator.snapshot().getRequested());
    }

    @Test
    public void testSharedBudgetPathRestoresGatewayHeadersOnUncommittedExpiry() {
        final VirtualTimeScheduler scheduler = VirtualTimeScheduler.getOrSet();
        GatewayDrainCoordinator coordinator = new GatewayDrainCoordinator(1_000L);
        ShenyuConfig config = new ShenyuConfig();
        config.getHttpRequestBudget().setPaths(Set.of("/budget"));
        config.getHttpRequestBudget().setTimeoutMillis(10_000L);

        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> {
                    assertNotNull(exchange.getAttribute(SharedHttpRequestDeadline.ATTRIBUTE));
                    assertNotNull(exchange.getAttribute(HttpRouteResponseHeaders.ATTRIBUTE));
                    exchange.getResponse().getHeaders().setContentType(MediaType.TEXT_EVENT_STREAM);
                    exchange.getResponse().getHeaders().set(HttpHeaders.CONTENT_ENCODING, "gzip");
                    exchange.getResponse().getHeaders().add(HttpHeaders.SET_COOKIE, "upstream=1");
                    exchange.getResponse().getHeaders().set(HttpHeaders.CACHE_CONTROL, "public, max-age=60");
                    return Mono.never();
                })),
                mock(ShenyuLoaderService.class),
                config,
                coordinator);

        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/budget"));
        exchange.getResponse().getHeaders().set(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN, "https://example.com");

        StepVerifier step = StepVerifier.create(handler.handle(exchange))
                .expectComplete()
                .verifyLater();
        coordinator.startShutdownDrain();
        scheduler.advanceTimeBy(Duration.ofSeconds(1));
        step.verify(Duration.ofSeconds(2));

        assertEquals(HttpStatus.GATEWAY_TIMEOUT, exchange.getResponse().getStatusCode());
        assertTrue(MediaType.APPLICATION_JSON.isCompatibleWith(exchange.getResponse().getHeaders().getContentType()));
        assertEquals("https://example.com", exchange.getResponse().getHeaders().getFirst(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN));
        assertEquals("close", exchange.getResponse().getHeaders().getFirst(HttpHeaders.CONNECTION));
        assertTrue(exchange.getResponse().getHeaders().getOrEmpty(HttpHeaders.CONTENT_ENCODING).isEmpty());
        assertTrue(exchange.getResponse().getHeaders().getOrEmpty(HttpHeaders.SET_COOKIE).isEmpty());
        assertTrue(exchange.getResponse().getHeaders().getOrEmpty(HttpHeaders.CACHE_CONTROL).isEmpty());
        String body = exchange.getResponse().getBodyAsString().block();
        assertNotNull(body);
        assertTrue(body.contains(String.valueOf(ShenyuResultEnum.GATEWAY_DRAIN_TIMEOUT.getCode())));

        DrainSnapshot snapshot = coordinator.snapshot();
        assertEquals(DrainState.DRAINED, snapshot.getState());
        assertEquals(DrainOutcome.EXPIRED, snapshot.getOutcome());
        assertEquals(1L, snapshot.getExpired());
    }

    @Test
    public void testRealNettyHttpClientPluginExpiryStripsUpstreamHeadersAndKeepsCors() throws InterruptedException {
        DisposableServer upstream = HttpServer.create().host(LOOPBACK).port(0)
                .handle((request, response) -> {
                    response.header(HttpHeaders.CONTENT_TYPE, MediaType.TEXT_EVENT_STREAM_VALUE);
                    response.header(HttpHeaders.CONTENT_ENCODING, "gzip");
                    response.header(HttpHeaders.SET_COOKIE, "upstream=secret");
                    response.header(HttpHeaders.CACHE_CONTROL, "public, max-age=300");
                    return response.send(Mono.<ByteBuf>never());
                }).bindNow();

        GatewayDrainCoordinator coordinator = new GatewayDrainCoordinator(250L);
        CountDownLatch headersCopied = new CountDownLatch(1);
        NettyHttpClientPlugin httpClientPlugin = new NettyHttpClientPlugin(HttpClient.create().disableRetry(true), Constants.BYTES_PER_MB);
        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(
                        plugin((exchange, chain) -> {
                            ShenyuContext shenyuContext = new ShenyuContext();
                            shenyuContext.setHttpMethod("GET");
                            exchange.getAttributes().put(Constants.CONTEXT, shenyuContext);
                            exchange.getAttributes().put(Constants.HTTP_URI, URI.create("http://" + LOOPBACK + ":" + upstream.port() + "/sse"));
                            return chain.execute(exchange);
                        }),
                        httpClientPlugin,
                        plugin((exchange, chain) -> {
                            headersCopied.countDown();
                            return Mono.never();
                        })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig(),
                coordinator);

        DisposableServer gateway = HttpServer.create().host(LOOPBACK).port(0)
                .handle(new ReactorHttpHandlerAdapter(WebHttpHandlerBuilder.webHandler(exchange -> {
                    exchange.getResponse().getHeaders().set(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN, "https://app.example");
                    return handler.handle(exchange);
                }).exceptionHandler(new GlobalErrorHandler()).build()))
                .bindNow();

        try {
            var responseMono = HttpClient.create()
                    .baseUrl("http://" + LOOPBACK + ":" + gateway.port())
                    .get()
                    .uri("/sse")
                    .responseSingle((res, bytes) -> bytes.asString(StandardCharsets.UTF_8)
                            .defaultIfEmpty("")
                            .map(body -> new ResponseView(res.status().code(), res.responseHeaders(), body)));

            AtomicBoolean drainTriggered = new AtomicBoolean();
            Thread drainThread = new Thread(() -> {
                try {
                    if (headersCopied.await(10L, TimeUnit.SECONDS)) {
                        drainTriggered.set(true);
                        coordinator.startShutdownDrain();
                    }
                } catch (InterruptedException ex) {
                    Thread.currentThread().interrupt();
                }
            });
            drainThread.start();

            ResponseView view = responseMono.block(Duration.ofSeconds(15));
            drainThread.join(2_000L);
            assertTrue(drainTriggered.get(), "Expected upstream headers to be copied before starting drain");
            assertNotNull(view);
            assertEquals(HttpStatus.GATEWAY_TIMEOUT.value(), view.statusCode);
            assertTrue(view.body.contains(String.valueOf(ShenyuResultEnum.GATEWAY_DRAIN_TIMEOUT.getCode())));
            assertTrue(view.headers.get(HttpHeaders.CONTENT_TYPE).startsWith(MediaType.APPLICATION_JSON_VALUE));
            assertEquals("https://app.example", view.headers.get(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN));
            assertEquals("close", view.headers.get(HttpHeaders.CONNECTION));
            assertNull(view.headers.get(HttpHeaders.CONTENT_ENCODING));
            assertNull(view.headers.get(HttpHeaders.SET_COOKIE));
            assertNull(view.headers.get(HttpHeaders.CACHE_CONTROL));
        } finally {
            gateway.disposeNow();
            upstream.disposeNow();
        }
    }

    @Test
    public void testDisabledModePreservesBehavior() {
        GatewayRuntimeMetrics.setTrackingEnabled(true);
        AtomicBoolean invoked = new AtomicBoolean();
        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> {
                    invoked.set(true);
                    return Mono.empty();
                })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig());

        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/normal"));
        handler.handle(exchange).block();
        assertTrue(invoked.get());
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
    }

    @Test
    public void testDefaultRouteAttachesAdmissionOwnedHeadersAndBlocksLateUpstreamApply() throws InterruptedException {
        GatewayDrainCoordinator coordinator = new GatewayDrainCoordinator(100L);
        final CountDownLatch insideApply = new CountDownLatch(1);
        final CountDownLatch releaseApply = new CountDownLatch(1);
        final CountDownLatch cancelled = new CountDownLatch(1);
        AtomicReference<HttpRouteResponseHeaders> guardRef = new AtomicReference<>();
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/default"));
        exchange.getResponse().getHeaders().set(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN, "https://cors.example");
        final AtomicBoolean beforeCommitLookupBlocked = registerBeforeCommitLookupCheck(exchange);

        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((ex, chain) -> {
                    assertTrue(HttpRouteResponseHeaders.isAdmissionOwned(ex));
                    guardRef.set(ex.getAttribute(HttpRouteResponseHeaders.ATTRIBUTE));
                    return Mono.<Void>never().doOnCancel(cancelled::countDown);
                })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig(),
                coordinator);

        final StepVerifier step = StepVerifier.create(handler.handle(exchange))
                .expectComplete()
                .verifyLater();
        assertNotNull(guardRef.get());

        AtomicReference<Throwable> upstreamFailure = new AtomicReference<>();
        Thread upstreamThread = new Thread(() -> {
            try {
                HttpRouteResponseHeaders.apply(exchange, () -> {
                    insideApply.countDown();
                    try {
                        releaseApply.await(5L, TimeUnit.SECONDS);
                    } catch (InterruptedException ex) {
                        Thread.currentThread().interrupt();
                    }
                    exchange.getResponse().setStatusCode(HttpStatus.OK);
                    exchange.getResponse().getHeaders().set("X-Upstream", "first");
                });
            } catch (Throwable ex) {
                upstreamFailure.set(ex);
            }
        });
        upstreamThread.start();
        assertTrue(insideApply.await(5L, TimeUnit.SECONDS));

        coordinator.startShutdownDrain();
        assertTrue(cancelled.await(5L, TimeUnit.SECONDS));
        releaseApply.countDown();
        upstreamThread.join(5_000L);
        step.verify(Duration.ofSeconds(5));
        awaitDrained(coordinator);

        assertNull(upstreamFailure.get());
        assertTrue(beforeCommitLookupBlocked.get());
        assertEquals(HttpStatus.GATEWAY_TIMEOUT, exchange.getResponse().getStatusCode());
        assertEquals("https://cors.example", exchange.getResponse().getHeaders().getFirst(HttpHeaders.ACCESS_CONTROL_ALLOW_ORIGIN));
        assertNull(exchange.getResponse().getHeaders().getFirst("X-Upstream"));
        assertNull(exchange.getAttribute(HttpRouteResponseHeaders.ATTRIBUTE));

        // Second restore after drain must not overwrite drain headers.
        String drainConnection = exchange.getResponse().getHeaders().getFirst(HttpHeaders.CONNECTION);
        String drainContentType = exchange.getResponse().getHeaders().getFirst(HttpHeaders.CONTENT_TYPE);
        guardRef.get().restore(exchange);
        assertEquals(drainConnection, exchange.getResponse().getHeaders().getFirst(HttpHeaders.CONNECTION));
        assertEquals(drainContentType, exchange.getResponse().getHeaders().getFirst(HttpHeaders.CONTENT_TYPE));

        // A late callback holding the captured guard cannot mutate the 504 response even after attribute cleanup.
        boolean lateApplied = HttpRouteResponseHeaders.apply(exchange, guardRef.get(), () -> {
            exchange.getResponse().setStatusCode(HttpStatus.OK);
            exchange.getResponse().getHeaders().set("X-Upstream", "late");
        });
        assertFalse(lateApplied);
        assertEquals(HttpStatus.GATEWAY_TIMEOUT, exchange.getResponse().getStatusCode());
        assertNull(exchange.getResponse().getHeaders().getFirst("X-Upstream"));
    }

    @Test
    public void testSharedBudgetCancellationPreservesDrainResponseHeadersOwnership() {
        final VirtualTimeScheduler scheduler = VirtualTimeScheduler.getOrSet();
        GatewayDrainCoordinator coordinator = new GatewayDrainCoordinator(1_000L);
        ShenyuConfig config = new ShenyuConfig();
        config.getHttpRequestBudget().setPaths(Set.of("/budget-race"));
        config.getHttpRequestBudget().setTimeoutMillis(10_000L);

        AtomicReference<HttpRouteResponseHeaders> guardRef = new AtomicReference<>();
        AtomicBoolean cancelledSawSameGuard = new AtomicBoolean();
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/budget-race"));
        final AtomicBoolean beforeCommitLookupBlocked = registerBeforeCommitLookupCheck(exchange);

        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((ex, chain) -> {
                    assertNotNull(ex.getAttribute(SharedHttpRequestDeadline.ATTRIBUTE));
                    assertTrue(HttpRouteResponseHeaders.isAdmissionOwned(ex));
                    guardRef.set(ex.getAttribute(HttpRouteResponseHeaders.ATTRIBUTE));
                    return Mono.<Void>never().doOnCancel(() ->
                            cancelledSawSameGuard.set(ex.getAttribute(HttpRouteResponseHeaders.ATTRIBUTE) == guardRef.get()));
                })),
                mock(ShenyuLoaderService.class),
                config,
                coordinator);

        final StepVerifier step = StepVerifier.create(handler.handle(exchange))
                .expectComplete()
                .verifyLater();
        coordinator.startShutdownDrain();
        scheduler.advanceTimeBy(Duration.ofSeconds(1));
        step.verify(Duration.ofSeconds(2));
        awaitDrained(coordinator);

        assertTrue(cancelledSawSameGuard.get());
        assertTrue(beforeCommitLookupBlocked.get());
        assertEquals(HttpStatus.GATEWAY_TIMEOUT, exchange.getResponse().getStatusCode());
        assertNull(exchange.getAttribute(HttpRouteResponseHeaders.ATTRIBUTE));
        assertNotNull(guardRef.get());

        // Even after doFinally removes the attribute, a late callback holding the captured guard is rejected.
        AtomicBoolean lateApplied = new AtomicBoolean();
        assertFalse(HttpRouteResponseHeaders.apply(exchange, guardRef.get(), () -> {
            lateApplied.set(true);
            exchange.getResponse().setStatusCode(HttpStatus.OK);
        }));
        assertFalse(lateApplied.get());
        assertEquals(HttpStatus.GATEWAY_TIMEOUT, exchange.getResponse().getStatusCode());
    }

    private static AtomicBoolean registerBeforeCommitLookupCheck(final MockServerWebExchange exchange) {
        AtomicBoolean blocked = new AtomicBoolean();
        exchange.getResponse().beforeCommit(() -> {
            AtomicBoolean applied = new AtomicBoolean();
            HttpRouteResponseHeaders.apply(exchange, () -> {
                applied.set(true);
                exchange.getResponse().setStatusCode(HttpStatus.OK);
                exchange.getResponse().getHeaders().set("X-Upstream", "before-commit");
            });
            blocked.set(!applied.get());
            return Mono.empty();
        });
        return blocked;
    }

    private static void awaitDrained(final GatewayDrainCoordinator coordinator) {
        long deadlineNanos = System.nanoTime() + TimeUnit.SECONDS.toNanos(5L);
        while (coordinator.snapshot().getState() != DrainState.DRAINED && System.nanoTime() < deadlineNanos) {
            LockSupport.parkNanos(TimeUnit.MILLISECONDS.toNanos(1L));
        }
        assertEquals(DrainState.DRAINED, coordinator.snapshot().getState());
    }

    private static ShenyuPlugin plugin(final BiFunction<ServerWebExchange, ShenyuPluginChain, Mono<Void>> delegate) {
        return new ShenyuPlugin() {

            @Override
            public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
                return delegate.apply(exchange, chain);
            }

            @Override
            public int getOrder() {
                return 0;
            }
        };
    }

    private static final class ResponseView {

        private final int statusCode;

        private final io.netty.handler.codec.http.HttpHeaders headers;

        private final String body;

        private ResponseView(final int statusCode,
                             final io.netty.handler.codec.http.HttpHeaders headers,
                             final String body) {
            this.statusCode = statusCode;
            this.headers = headers;
            this.body = body;
        }
    }
}

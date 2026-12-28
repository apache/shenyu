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

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.utils.HttpToolDispatchGuard;
import org.apache.shenyu.plugin.base.revision.NamespaceRevisionRegistry;
import org.apache.shenyu.web.loader.ShenyuLoaderService;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.http.server.reactive.ServerHttpResponse;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;

import java.nio.charset.StandardCharsets;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Tests for in-flight request and SSE stream gauge tracking in {@link ShenyuWebHandler}.
 */
public final class ShenyuWebHandlerMetricsTest {

    @BeforeEach
    public void setUp() {
        GatewayRuntimeMetrics.reset();
        GatewayRuntimeMetrics.setTrackingEnabled(true);
    }

    @AfterEach
    public void tearDown() {
        GatewayRuntimeMetrics.reset();
    }

    @Test
    public void testDisabledTrackingSkipsInFlightAndBeforeCommitHooks() {
        GatewayRuntimeMetrics.setTrackingEnabled(false);
        ServerWebExchange exchange = mock(ServerWebExchange.class);
        ServerHttpResponse response = mock(ServerHttpResponse.class);
        when(exchange.getRequest()).thenReturn(MockServerHttpRequest.get("/disabled").build());
        when(exchange.getResponse()).thenReturn(response);
        when(exchange.getAttributes()).thenReturn(new java.util.HashMap<>());

        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((ex, chain) -> {
                    assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
                    return Mono.empty();
                })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig());

        handler.handle(exchange).block();
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
        org.mockito.Mockito.verify(response, org.mockito.Mockito.never()).beforeCommit(any());
    }

    @Test
    public void testTrackedRequestWaitingForFirstRevisionReleasesInFlightCount() {
        NamespaceRevisionRegistry revisions = new NamespaceRevisionRegistry();
        revisions.expectNamespaceRevision("pending");
        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> Mono.error(new AssertionError("A pending revision must prevent plugin execution")))),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig());
        handler.setNamespaceRevisionRegistry(revisions);
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/pending"));
        exchange.getResponse().beforeCommit(() -> {
            assertEquals(1L, GatewayRuntimeMetrics.getInFlightRequests());
            return Mono.empty();
        });

        handler.handle(exchange).block();
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, exchange.getResponse().getStatusCode());
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
    }

    @Test
    public void testRejectedDelegatedRouteReleasesParentRequestGauge() {
        MockServerWebExchange parent = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp"));
        MockServerWebExchange child = MockServerWebExchange.from(MockServerHttpRequest.get("/orders"));
        HttpToolDispatchGuard guard = mock(HttpToolDispatchGuard.class);
        IllegalStateException denied = new IllegalStateException("route changed");
        doThrow(denied).when(guard).checkRoute(child);
        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> {
                    assertSame(parent, exchange);
                    assertEquals(1L, GatewayRuntimeMetrics.getInFlightRequests());
                    return chain.fork(guard).execute(child);
                })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig());

        assertSame(denied, assertThrows(IllegalStateException.class, () -> handler.handle(parent).block()));
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
    }

    @Test
    public void testInFlightTracksCompletionErrorAndCancellationWithoutLeak() {
        Sinks.Empty<Void> gate = Sinks.empty();
        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> gate.asMono())),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig());

        Disposable sub = handler.handle(MockServerWebExchange.from(MockServerHttpRequest.get("/test"))).subscribe();
        assertEquals(1L, GatewayRuntimeMetrics.getInFlightRequests());
        sub.dispose();
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());

        ShenyuWebHandler errorHandler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> Mono.error(new IllegalStateException("boom")))),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig());
        assertThrows(IllegalStateException.class, () -> errorHandler.handle(
                MockServerWebExchange.from(MockServerHttpRequest.get("/err"))).block());
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
    }

    @Test
    public void testSseStreamGaugeTracksCommitAndReleasesOnCancel() {
        Sinks.Many<String> stream = Sinks.many().unicast().onBackpressureBuffer();
        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> {
                    exchange.getResponse().getHeaders().setContentType(MediaType.TEXT_EVENT_STREAM);
                    Flux<org.springframework.core.io.buffer.DataBuffer> body = stream.asFlux()
                            .map(chunk -> exchange.getResponse().bufferFactory()
                                    .wrap(chunk.getBytes(StandardCharsets.UTF_8)));
                    return exchange.getResponse().writeAndFlushWith(body.map(Flux::just));
                })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig());

        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/sse"));
        final Disposable sub = handler.handle(exchange).subscribe();
        assertEquals(1L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());

        stream.tryEmitNext("data: hello\n\n");
        assertEquals(1L, GatewayRuntimeMetrics.getActiveSseStreams());

        sub.dispose();
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
    }

    @Test
    public void testSseMediaTypeExcludesWildcardsAndIncludesParameterizedEventStream() {
        Sinks.Many<String> wildcardStream = Sinks.many().unicast().onBackpressureBuffer();
        ShenyuWebHandler wildcardHandler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> {
                    exchange.getResponse().getHeaders().setContentType(MediaType.parseMediaType("text/*"));
                    Flux<org.springframework.core.io.buffer.DataBuffer> body = wildcardStream.asFlux()
                            .map(chunk -> exchange.getResponse().bufferFactory()
                                    .wrap(chunk.getBytes(StandardCharsets.UTF_8)));
                    return exchange.getResponse().writeAndFlushWith(body.map(Flux::just));
                })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig());

        final Disposable wildcardSub = wildcardHandler.handle(
                MockServerWebExchange.from(MockServerHttpRequest.get("/wildcard"))).subscribe();
        wildcardStream.tryEmitNext("hello");
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
        wildcardSub.dispose();

        Sinks.Many<String> allStream = Sinks.many().unicast().onBackpressureBuffer();
        ShenyuWebHandler allHandler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> {
                    exchange.getResponse().getHeaders().setContentType(MediaType.ALL);
                    Flux<org.springframework.core.io.buffer.DataBuffer> body = allStream.asFlux()
                            .map(chunk -> exchange.getResponse().bufferFactory()
                                    .wrap(chunk.getBytes(StandardCharsets.UTF_8)));
                    return exchange.getResponse().writeAndFlushWith(body.map(Flux::just));
                })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig());

        final Disposable allSub = allHandler.handle(
                MockServerWebExchange.from(MockServerHttpRequest.get("/all"))).subscribe();
        allStream.tryEmitNext("hello");
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
        allSub.dispose();

        Sinks.Many<String> sseStream = Sinks.many().unicast().onBackpressureBuffer();
        ShenyuWebHandler sseHandler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> {
                    exchange.getResponse().getHeaders().setContentType(
                            MediaType.parseMediaType("text/event-stream;charset=UTF-8"));
                    Flux<org.springframework.core.io.buffer.DataBuffer> body = sseStream.asFlux()
                            .map(chunk -> exchange.getResponse().bufferFactory()
                                    .wrap(chunk.getBytes(StandardCharsets.UTF_8)));
                    return exchange.getResponse().writeAndFlushWith(body.map(Flux::just));
                })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig());

        final Disposable sseSub = sseHandler.handle(
                MockServerWebExchange.from(MockServerHttpRequest.get("/sse-utf8"))).subscribe();
        sseStream.tryEmitNext("data: ok\n\n");
        assertEquals(1L, GatewayRuntimeMetrics.getActiveSseStreams());
        sseSub.dispose();
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
    }

    @Test
    public void testBeforeCommitSyncFailureStillReleasesInFlightGauge() {
        ServerWebExchange exchange = mock(ServerWebExchange.class);
        ServerHttpResponse response = mock(ServerHttpResponse.class);
        when(exchange.getResponse()).thenReturn(response);
        doThrow(new IllegalStateException("beforeCommit failed")).when(response).beforeCommit(any());

        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig());

        assertThrows(IllegalStateException.class, () -> handler.handle(exchange).block());
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
    }

    @Test
    public void testInvalidResponseContentTypeDoesNotFailCommitOrLeakMetrics() {
        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> {
                    exchange.getResponse().setStatusCode(HttpStatus.OK);
                    exchange.getResponse().getHeaders().set(HttpHeaders.CONTENT_TYPE, "bad");
                    return exchange.getResponse().writeWith(Mono.just(exchange.getResponse().bufferFactory()
                            .wrap("A".getBytes(StandardCharsets.UTF_8))));
                })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig());

        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/invalid-ct"));
        handler.handle(exchange).block();

        assertEquals(HttpStatus.OK, exchange.getResponse().getStatusCode());
        String body = DataBufferUtils.join(exchange.getResponse().getBody())
                .map(buf -> {
                    byte[] bytes = new byte[buf.readableByteCount()];
                    buf.read(bytes);
                    DataBufferUtils.release(buf);
                    return new String(bytes, StandardCharsets.UTF_8);
                })
                .block();
        assertEquals("A", body);
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
    }

    @Test
    public void testAfterThrowingExceptionStillReleasesInFlightAndSseGauges() {
        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> {
                    exchange.getAttributes().put(org.apache.shenyu.common.constant.Constants.CHAIN_START_TIME, "bad");
                    exchange.getResponse().getHeaders().setContentType(MediaType.TEXT_EVENT_STREAM);
                    return exchange.getResponse().writeWith(Mono.just(exchange.getResponse().bufferFactory()
                            .wrap("data: hi\n\n".getBytes(StandardCharsets.UTF_8))));
                })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig());

        java.util.concurrent.atomic.AtomicReference<Throwable> dropped = new java.util.concurrent.atomic.AtomicReference<>();
        reactor.core.publisher.Hooks.onErrorDropped(dropped::set);
        try {
            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/after-err"));
            handler.handle(exchange).block();
            assertEquals(ClassCastException.class, dropped.get().getClass());
            assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
            assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
        } finally {
            reactor.core.publisher.Hooks.resetOnErrorDropped();
        }
    }

    private ShenyuPlugin plugin(final PluginAction action) {
        return new ShenyuPlugin() {
            @Override
            public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
                return action.execute(exchange, chain);
            }

            @Override
            public int getOrder() {
                return 0;
            }

            @Override
            public String named() {
                return "test-metrics-plugin";
            }
        };
    }

    @FunctionalInterface
    private interface PluginAction {
        Mono<Void> execute(ServerWebExchange exchange, ShenyuPluginChain chain);
    }
}

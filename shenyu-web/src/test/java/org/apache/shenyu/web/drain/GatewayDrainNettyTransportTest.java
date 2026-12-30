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

package org.apache.shenyu.web.drain;

import io.netty.handler.codec.http.HttpHeaders;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.alert.AlarmService;
import org.apache.shenyu.web.handler.GlobalErrorHandler;
import org.apache.shenyu.web.handler.ShenyuWebHandler;
import org.apache.shenyu.web.loader.ShenyuLoaderService;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.http.server.reactive.ReactorHttpHandlerAdapter;
import org.springframework.web.server.ServerWebExchange;
import org.springframework.web.server.adapter.WebHttpHandlerBuilder;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.netty.DisposableServer;
import reactor.netty.http.HttpProtocol;
import reactor.netty.http.client.HttpClient;
import reactor.netty.http.server.HttpServer;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.locks.LockSupport;
import java.util.function.BiFunction;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

/**
 * Transport-level Reactor Netty tests for committed SSE abort, uncommitted 504, and HTTP/1.1 vs h2c
 * {@code Connection: close} behavior during gateway draining.
 */
public final class GatewayDrainNettyTransportTest {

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
        GatewayRuntimeMetrics.reset();
        context.close();
    }

    @Test
    public void testCommittedSseExpiryAbortsConnectionInsteadOfCleanCompletion() throws Exception {
        assertCommittedSseExpiryAbortsStream(HttpProtocol.HTTP11);
    }

    @Test
    public void testCommittedH2cSseExpiryAbortsStreamInsteadOfCleanCompletion() throws Exception {
        assertCommittedSseExpiryAbortsStream(HttpProtocol.H2C);
    }

    private void assertCommittedSseExpiryAbortsStream(final HttpProtocol protocol) throws Exception {
        GatewayDrainCoordinator coordinator = new GatewayDrainCoordinator(200L);
        CountDownLatch chunkCommitted = new CountDownLatch(1);
        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> {
                    exchange.getResponse().getHeaders().setContentType(MediaType.TEXT_EVENT_STREAM);
                    DataBuffer firstChunk = exchange.getResponse().bufferFactory()
                            .wrap("data: hello\n\n".getBytes(StandardCharsets.UTF_8));
                    Flux<DataBuffer> stream = Flux.concat(
                            Mono.just(firstChunk).doOnNext(ignored -> chunkCommitted.countDown()),
                            Mono.<DataBuffer>never());
                    return exchange.getResponse().writeAndFlushWith(stream.map(Mono::just));
                })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig(),
                coordinator);

        DisposableServer server = startServer(handler, protocol);
        try {
            Flux<String> bodyStream = HttpClient.create()
                    .protocol(protocol)
                    .baseUrl("http://" + LOOPBACK + ":" + server.port())
                    .get()
                    .uri("/sse-committed")
                    .response((res, bytes) -> bytes.asString(StandardCharsets.UTF_8));

            StepVerifier.create(bodyStream)
                    .assertNext(chunk -> assertTrue(chunk.contains("data: hello")))
                    .then(() -> {
                        try {
                            assertTrue(chunkCommitted.await(2L, TimeUnit.SECONDS));
                        } catch (InterruptedException ex) {
                            Thread.currentThread().interrupt();
                        }
                        coordinator.startShutdownDrain();
                    })
                    .expectError()
                    .verify(Duration.ofSeconds(5));

            awaitDrained(coordinator);
            assertEquals(DrainState.DRAINED, coordinator.snapshot().getState());
            assertEquals(DrainOutcome.EXPIRED, coordinator.snapshot().getOutcome());
        } finally {
            server.disposeNow();
        }
    }

    private static void awaitDrained(final GatewayDrainCoordinator coordinator) {
        long deadlineNanos = System.nanoTime() + TimeUnit.SECONDS.toNanos(5L);
        while (coordinator.snapshot().getState() != DrainState.DRAINED && System.nanoTime() < deadlineNanos) {
            LockSupport.parkNanos(TimeUnit.MILLISECONDS.toNanos(1L));
        }
    }

    @Test
    public void testHeadersOnlyUncommittedSseExpiryReturns504WithConnectionCloseOnHttp1() {
        GatewayDrainCoordinator coordinator = new GatewayDrainCoordinator(200L);
        CountDownLatch headersSet = new CountDownLatch(1);
        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> {
                    exchange.getResponse().getHeaders().setContentType(MediaType.TEXT_EVENT_STREAM);
                    headersSet.countDown();
                    return Mono.never();
                })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig(),
                coordinator);

        DisposableServer server = startServer(handler, HttpProtocol.HTTP11);
        try {
            ResponseView response = executeAfterDrain(server, HttpProtocol.HTTP11, headersSet, coordinator, "/sse-headers");
            assertEquals(HttpStatus.GATEWAY_TIMEOUT.value(), response.statusCode);
            assertEquals("close", response.headers.get(org.springframework.http.HttpHeaders.CONNECTION));
            assertTrue(response.body.contains(String.valueOf(ShenyuResultEnum.GATEWAY_DRAIN_TIMEOUT.getCode())));
        } finally {
            server.disposeNow();
        }
    }

    @Test
    public void testHttp1RejectionHasConnectionCloseAndH2cOmitsIt() {
        GatewayDrainCoordinator http1Coordinator = new GatewayDrainCoordinator(5_000L);
        http1Coordinator.startShutdownDrain();
        DisposableServer http1Server = startServer(simpleHandler(http1Coordinator), HttpProtocol.HTTP11);

        GatewayDrainCoordinator h2cCoordinator = new GatewayDrainCoordinator(5_000L);
        h2cCoordinator.startShutdownDrain();
        DisposableServer h2cServer = startServer(simpleHandler(h2cCoordinator), HttpProtocol.H2C);

        try {
            ResponseView http1Rejection = get(http1Server, HttpProtocol.HTTP11, "/reject");
            assertEquals(HttpStatus.SERVICE_UNAVAILABLE.value(), http1Rejection.statusCode);
            assertEquals("close", http1Rejection.headers.get(org.springframework.http.HttpHeaders.CONNECTION));
            assertNull(http1Rejection.headers.get(org.springframework.http.HttpHeaders.RETRY_AFTER));
            assertTrue(http1Rejection.body.contains(String.valueOf(ShenyuResultEnum.GATEWAY_DRAINING.getCode())));

            ResponseView h2cRejection = get(h2cServer, HttpProtocol.H2C, "/reject");
            assertEquals(HttpStatus.SERVICE_UNAVAILABLE.value(), h2cRejection.statusCode);
            assertNull(h2cRejection.headers.get(org.springframework.http.HttpHeaders.CONNECTION));
            assertNull(h2cRejection.headers.get(org.springframework.http.HttpHeaders.RETRY_AFTER));
            assertTrue(h2cRejection.body.contains(String.valueOf(ShenyuResultEnum.GATEWAY_DRAINING.getCode())));
        } finally {
            http1Server.disposeNow();
            h2cServer.disposeNow();
        }
    }

    @Test
    public void testH2cExpiryOmitsConnectionClose() {
        GatewayDrainCoordinator coordinator = new GatewayDrainCoordinator(200L);
        CountDownLatch started = new CountDownLatch(1);
        ShenyuWebHandler handler = new ShenyuWebHandler(
                List.of(plugin((exchange, chain) -> {
                    started.countDown();
                    return Mono.never();
                })),
                mock(ShenyuLoaderService.class),
                new ShenyuConfig(),
                coordinator);

        DisposableServer server = startServer(handler, HttpProtocol.H2C);
        try {
            ResponseView response = executeAfterDrain(server, HttpProtocol.H2C, started, coordinator, "/expire-h2c");
            assertEquals(HttpStatus.GATEWAY_TIMEOUT.value(), response.statusCode);
            assertNull(response.headers.get(org.springframework.http.HttpHeaders.CONNECTION));
            assertTrue(response.body.contains(String.valueOf(ShenyuResultEnum.GATEWAY_DRAIN_TIMEOUT.getCode())));
        } finally {
            server.disposeNow();
        }
    }

    private static ShenyuWebHandler simpleHandler(final GatewayDrainCoordinator coordinator) {
        return new ShenyuWebHandler(List.of(plugin((exchange, chain) -> Mono.empty())),
                mock(ShenyuLoaderService.class), new ShenyuConfig(), coordinator);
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

    private static DisposableServer startServer(final ShenyuWebHandler handler, final HttpProtocol protocol) {
        return HttpServer.create()
                .host(LOOPBACK)
                .port(0)
                .protocol(protocol)
                .handle(new ReactorHttpHandlerAdapter(WebHttpHandlerBuilder.webHandler(handler)
                        .exceptionHandler(new GlobalErrorHandler())
                        .build()))
                .bindNow();
    }

    private static ResponseView get(final DisposableServer server, final HttpProtocol protocol, final String path) {
        ResponseView view = HttpClient.create()
                .protocol(protocol)
                .baseUrl("http://" + LOOPBACK + ":" + server.port())
                .get()
                .uri(path)
                .responseSingle((res, bytes) -> bytes.asString(StandardCharsets.UTF_8)
                        .defaultIfEmpty("")
                        .map(body -> new ResponseView(res.status().code(), res.responseHeaders(), body)))
                .block(Duration.ofSeconds(15));
        assertNotNull(view);
        return view;
    }

    private static ResponseView executeAfterDrain(final DisposableServer server,
                                                  final HttpProtocol protocol,
                                                  final CountDownLatch started,
                                                  final GatewayDrainCoordinator coordinator,
                                                  final String path) {
        AtomicBoolean drainTriggered = new AtomicBoolean();
        Thread drainThread = new Thread(() -> {
            try {
                if (started.await(10L, TimeUnit.SECONDS)) {
                    drainTriggered.set(true);
                    coordinator.startShutdownDrain();
                }
            } catch (InterruptedException ex) {
                Thread.currentThread().interrupt();
            }
        });
        drainThread.start();
        ResponseView response = get(server, protocol, path);
        try {
            drainThread.join(2_000L);
        } catch (InterruptedException ex) {
            Thread.currentThread().interrupt();
            throw new AssertionError("Interrupted while waiting for drain trigger thread", ex);
        }
        assertTrue(drainTriggered.get(), "Expected request to be admitted before starting drain");
        return response;
    }

    private static final class ResponseView {

        private final int statusCode;

        private final HttpHeaders headers;

        private final String body;

        private ResponseView(final int statusCode, final HttpHeaders headers, final String body) {
            this.statusCode = statusCode;
            this.headers = headers;
            this.body = body;
        }
    }
}

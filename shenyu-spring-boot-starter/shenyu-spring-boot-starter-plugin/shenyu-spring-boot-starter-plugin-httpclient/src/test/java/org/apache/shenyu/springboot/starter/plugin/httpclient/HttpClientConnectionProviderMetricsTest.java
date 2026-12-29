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

package org.apache.shenyu.springboot.starter.plugin.httpclient;

import io.micrometer.core.instrument.Metrics;
import io.micrometer.core.instrument.simple.SimpleMeterRegistry;
import org.apache.shenyu.common.metrics.HttpClientPoolAutoscalingMetrics;
import org.apache.shenyu.common.metrics.HttpClientPoolAutoscalingMetrics.Outcome;
import org.apache.shenyu.plugin.httpclient.config.HttpClientProperties;
import org.junit.jupiter.api.Test;
import org.springframework.boot.web.server.autoconfigure.ServerProperties;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.netty.Connection;
import reactor.netty.DisposableServer;
import reactor.netty.http.HttpProtocol;
import reactor.netty.http.client.HttpClient;
import reactor.netty.http.server.HttpServer;
import reactor.netty.resources.ConnectionPoolMetrics;
import reactor.netty.resources.ConnectionProvider;

import java.lang.reflect.Constructor;
import java.net.InetSocketAddress;
import java.time.Duration;
import java.util.Objects;
import java.util.UUID;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Tests {@link HttpClientConnectionProvider} autoscaling metric tracking with and without Micrometer.
 */
public final class HttpClientConnectionProviderMetricsTest {

    @Test
    public void testTracksRealPoolQueueDepthOutcomesAndDisposeCleanup() throws Exception {
        final String poolName = "autoscaling-pool-" + UUID.randomUUID();
        HttpClientProperties props = new HttpClientProperties();
        HttpClientProperties.Pool pool = props.getPool();
        pool.setName(poolName);
        pool.setType(HttpClientProperties.Pool.PoolType.FIXED);
        pool.setMaxConnections(1);
        pool.setPendingAcquireMaxCount(2);
        pool.setAcquireTimeout(5000L);
        pool.setMetrics(false);

        CountDownLatch holdOpen = new CountDownLatch(1);
        Sinks.Empty<Void> serverRelease = Sinks.empty();
        DisposableServer server = HttpServer.create().host("127.0.0.1").port(0)
                .handle((req, res) -> {
                    holdOpen.countDown();
                    return res.sendString(serverRelease.asMono().thenReturn("ok"));
                })
                .bindNow();
        HttpClientFactory factory = new HttpClientFactory(props, null, new ServerProperties());
        ConnectionProvider provider = factory.buildConnectionProvider(pool);
        try {
            HttpClientPoolAutoscalingMetrics exported = findPool(poolName);
            assertNotNull(exported);
            assertEquals(1, exported.getMaxConnections());
            assertEquals(2, exported.getMaxPendingAcquires());

            HttpClient client = HttpClient.create(provider);
            // First request holds the sole connection: active connection is NOT counted as pending
            final Disposable held = client.get().uri("http://127.0.0.1:" + server.port() + "/hold")
                    .responseContent().aggregate().asString().subscribe();
            assertTrue(holdOpen.await(5, TimeUnit.SECONDS));
            assertEquals(0L, exported.getPendingAcquires());
            assertEquals(1L, exported.getOutcomeCount(Outcome.SUCCESS));

            // Second request genuinely queues inside Reactor Netty's pool waiting for the sole slot
            final Disposable queued = client.get().uri("http://127.0.0.1:" + server.port() + "/queued")
                    .responseContent().aggregate().asString().subscribe();
            awaitPending(exported, 1L);
            assertEquals(1L, exported.getPendingAcquires());

            // Release the held response so the queued borrower drains out of the pool
            serverRelease.tryEmitEmpty();
            awaitPending(exported, 0L);
            assertEquals(0L, exported.getPendingAcquires());

            queued.dispose();
            held.dispose();
        } finally {
            serverRelease.tryEmitEmpty();
            provider.disposeLater().block(Duration.ofSeconds(5));
            server.disposeNow(Duration.ofSeconds(5));
        }
        assertFalse(HttpClientPoolAutoscalingMetrics.registered().stream()
                .anyMatch(p -> poolName.equals(p.getPoolName())));
    }

    @Test
    public void testTracksOutcomesWithoutMicrometer() {
        final String poolName = "autoscaling-outcomes-" + UUID.randomUUID();
        ConnectionProvider delegate = mock(ConnectionProvider.class);
        when(delegate.name()).thenReturn(poolName);
        when(delegate.maxConnections()).thenReturn(16);

        HttpClientPoolAutoscalingMetrics poolMetrics = new HttpClientPoolAutoscalingMetrics(poolName, 16, 32);
        HttpClientConnectionProvider provider = new HttpClientConnectionProvider(delegate, false, poolMetrics);
        try {
            HttpClientPoolAutoscalingMetrics exported = findPool(poolName);
            assertNotNull(exported);
            assertEquals(0L, exported.getPendingAcquires());

            // Pending limit rejection
            doReturn(Mono.error(new RuntimeException(newPoolPendingLimitException(32))))
                    .when(delegate).acquire(any(), any(), any(), any());
            provider.acquire(null, null, null, null).onErrorComplete().block(Duration.ofSeconds(5));
            assertEquals(1L, exported.getOutcomeCount(Outcome.REJECTED));

            // Acquire timeout
            doReturn(Mono.error(new TimeoutException("acquire timeout")))
                    .when(delegate).acquire(any(), any(), any(), any());
            provider.acquire(null, null, null, null).onErrorComplete().block(Duration.ofSeconds(5));
            assertEquals(1L, exported.getOutcomeCount(Outcome.TIMEOUT));

            // In-flight Mono without pool queueing does NOT falsely inflate pendingAcquires
            Sinks.One<Connection> pending = Sinks.one();
            doReturn(pending.asMono()).when(delegate).acquire(any(), any(), any(), any());
            Disposable sub = provider.acquire(null, null, null, null).subscribe();
            assertEquals(0L, exported.getPendingAcquires());
            sub.dispose();
            assertEquals(1L, exported.getOutcomeCount(Outcome.CANCELLED));
        } finally {
            provider.dispose();
        }
    }

    @Test
    public void testTracksPendingAcquiresWithMicrometerEnabled() throws Exception {
        // Also verify pool.metrics=true preserves Micrometer pending gauge bridging
        SimpleMeterRegistry meterRegistry = new SimpleMeterRegistry();
        Metrics.addRegistry(meterRegistry);
        String metricPool = "micrometer-pool-" + UUID.randomUUID();
        HttpClientProperties props = new HttpClientProperties();
        HttpClientProperties.Pool pool = props.getPool();
        pool.setName(metricPool);
        pool.setType(HttpClientProperties.Pool.PoolType.FIXED);
        pool.setMaxConnections(1);
        pool.setPendingAcquireMaxCount(2);
        pool.setAcquireTimeout(5000L);
        pool.setMetrics(true);

        CountDownLatch holdOpen = new CountDownLatch(1);
        Sinks.Empty<Void> serverRelease = Sinks.empty();
        DisposableServer server = HttpServer.create().host("127.0.0.1").port(0)
                .handle((req, res) -> {
                    holdOpen.countDown();
                    return res.sendString(serverRelease.asMono().thenReturn("ok"));
                })
                .bindNow();
        HttpClientFactory factory = new HttpClientFactory(props, null, new ServerProperties());
        ConnectionProvider meteredProvider = factory.buildConnectionProvider(pool);
        try {
            HttpClientPoolAutoscalingMetrics exported = findPool(metricPool);
            assertNotNull(exported);
            HttpClient client = HttpClient.create(meteredProvider);
            final Disposable held = client.get().uri("http://127.0.0.1:" + server.port() + "/hold")
                    .responseContent().aggregate().asString().subscribe();
            assertTrue(holdOpen.await(5, TimeUnit.SECONDS));

            final Disposable queued = client.get().uri("http://127.0.0.1:" + server.port() + "/queued")
                    .responseContent().aggregate().asString().subscribe();
            awaitPending(exported, 1L);
            assertTrue(exported.getPendingAcquires() >= 1L);
            serverRelease.tryEmitEmpty();
            awaitPending(exported, 0L);
            queued.dispose();
            held.dispose();
        } finally {
            serverRelease.tryEmitEmpty();
            meteredProvider.disposeLater().block(Duration.ofSeconds(5));
            server.disposeNow(Duration.ofSeconds(5));
            meterRegistry.getMeters().stream()
                    .filter(m -> metricPool.equals(m.getId().getTag("name")))
                    .forEach(m -> Metrics.globalRegistry.remove(m.getId()));
            Metrics.removeRegistry(meterRegistry);
            meterRegistry.close();
        }
    }

    @Test
    public void testDisposeUnregistersOnlyOnSuccessfulDisposalAndAllowsUnnamedDelegates() {
        ConnectionProvider unnamed = mock(ConnectionProvider.class);
        Connection conn = mock(Connection.class);
        doReturn(Mono.just(conn)).when(unnamed).acquire(any(), any(), any(), any());
        HttpClientConnectionProvider unnamedProvider = new HttpClientConnectionProvider(unnamed, false, null);
        assertEquals(conn, unnamedProvider.acquire(null, null, null, null).block(Duration.ofSeconds(5)));
        unnamedProvider.dispose();

        String poolName = "autoscaling-dispose-" + UUID.randomUUID();
        ConnectionProvider delegate = mock(ConnectionProvider.class);
        when(delegate.name()).thenReturn(poolName);
        when(delegate.maxConnections()).thenReturn(8);
        HttpClientPoolAutoscalingMetrics poolMetrics = new HttpClientPoolAutoscalingMetrics(poolName, 8, 16);
        HttpClientConnectionProvider provider = new HttpClientConnectionProvider(delegate, false, poolMetrics);
        try {
            // Cancelled disposeLater keeps registration
            Sinks.Empty<Void> pendingDispose = Sinks.empty();
            when(delegate.disposeLater()).thenReturn(pendingDispose.asMono());
            Disposable disposeSub = provider.disposeLater().subscribe();
            disposeSub.dispose();
            assertNotNull(findPool(poolName));

            // Failing synchronous dispose keeps registration
            doThrow(new IllegalStateException("dispose failed")).when(delegate).dispose();
            assertThrows(IllegalStateException.class, provider::dispose);
            assertNotNull(findPool(poolName));

            // Completed disposeLater unregisters cleanly
            when(delegate.disposeLater()).thenReturn(Mono.empty());
            provider.disposeLater().block(Duration.ofSeconds(5));
            assertNull(findPool(poolName));
        } finally {
            HttpClientPoolAutoscalingMetrics remaining = findPool(poolName);
            if (Objects.nonNull(remaining)) {
                remaining.unregister();
            }
        }
    }

    @Test
    public void testTracksPendingAcquiresWithPoolMetricsTrueAndNoExternalRegistry() throws Exception {
        String metricPool = "no-ext-registry-" + UUID.randomUUID();
        HttpClientProperties props = new HttpClientProperties();
        HttpClientProperties.Pool pool = props.getPool();
        pool.setName(metricPool);
        pool.setType(HttpClientProperties.Pool.PoolType.FIXED);
        pool.setMaxConnections(1);
        pool.setPendingAcquireMaxCount(2);
        pool.setAcquireTimeout(5000L);
        pool.setMetrics(true);

        CountDownLatch holdOpen = new CountDownLatch(1);
        Sinks.Empty<Void> serverRelease = Sinks.empty();
        DisposableServer server = HttpServer.create().host("127.0.0.1").port(0)
                .handle((req, res) -> {
                    holdOpen.countDown();
                    return res.sendString(serverRelease.asMono().thenReturn("ok"));
                })
                .bindNow();
        ConnectionProvider meteredProvider = new HttpClientFactory(props, null, new ServerProperties())
                .buildConnectionProvider(pool);
        try {
            HttpClientPoolAutoscalingMetrics exported = findPool(metricPool);
            assertNotNull(exported);
            HttpClient client = HttpClient.create(meteredProvider);
            final Disposable held = client.get().uri("http://127.0.0.1:" + server.port() + "/hold")
                    .responseContent().aggregate().asString().subscribe();
            assertTrue(holdOpen.await(5, TimeUnit.SECONDS));

            final Disposable queued = client.get().uri("http://127.0.0.1:" + server.port() + "/queued")
                    .responseContent().aggregate().asString().subscribe();
            awaitPending(exported, 1L);
            assertTrue(exported.getPendingAcquires() >= 1L);
            serverRelease.tryEmitEmpty();
            awaitPending(exported, 0L);
            queued.dispose();
            held.dispose();
        } finally {
            serverRelease.tryEmitEmpty();
            meteredProvider.disposeLater().block(Duration.ofSeconds(5));
            server.disposeNow(Duration.ofSeconds(5));
            Metrics.globalRegistry.getMeters().stream()
                    .filter(m -> metricPool.equals(m.getId().getTag("name")))
                    .forEach(m -> Metrics.globalRegistry.remove(m.getId()));
        }
    }

    @Test
    public void testAutoscalingMeterRegistrarSeparatesHttp1AndHttp2Pools() {
        String poolName = "h2-key-" + UUID.randomUUID();
        HttpClientPoolAutoscalingMetrics exported = new HttpClientPoolAutoscalingMetrics(poolName, 16, 32);
        HttpClientFactory.AutoscalingMeterRegistrar registrar = new HttpClientFactory.AutoscalingMeterRegistrar(exported);
        ConnectionPoolMetrics http1 = mock(ConnectionPoolMetrics.class);
        ConnectionPoolMetrics http2 = mock(ConnectionPoolMetrics.class);
        when(http1.pendingAcquireSize()).thenReturn(2);
        when(http2.pendingAcquireSize()).thenReturn(3);
        InetSocketAddress addr = InetSocketAddress.createUnresolved("127.0.0.1", 8080);

        registrar.registerMetrics(poolName, "same-id", addr, http1);
        registrar.registerMetrics("http2." + poolName, "same-id", addr, http2);
        assertEquals(5L, exported.getPendingAcquires());

        registrar.deRegisterMetrics("http2." + poolName, "same-id", addr);
        assertEquals(2L, exported.getPendingAcquires());
    }

    @Test
    public void testObserveConnectTracksHttp2StreamPoolOutcomesWithoutDoubleCountingHttp1() throws Exception {
        String poolName = "h2-connect-outcomes-" + UUID.randomUUID();
        ConnectionProvider delegate = mock(ConnectionProvider.class);
        when(delegate.name()).thenReturn(poolName);
        when(delegate.maxConnections()).thenReturn(4);
        HttpClientPoolAutoscalingMetrics poolMetrics = new HttpClientPoolAutoscalingMetrics(poolName, 4, 8);
        HttpClientConnectionProvider provider = new HttpClientConnectionProvider(delegate, false, poolMetrics);
        try {
            HttpClientPoolAutoscalingMetrics exported = findPool(poolName);
            assertNotNull(exported);

            // HTTP/2 stream borrow bypassing delegate.acquire: timeout, rejected, pre-acquisition error, success
            provider.observeConnect(Mono.error(newPoolAcquireTimeoutException(50L)))
                    .onErrorComplete().block(Duration.ofSeconds(3));
            provider.observeConnect(Mono.error(newPoolPendingLimitException(8)))
                    .onErrorComplete().block(Duration.ofSeconds(3));
            provider.observeConnect(Mono.error(new IllegalStateException("stream open failure")))
                    .onErrorComplete().block(Duration.ofSeconds(3));
            provider.observeConnect(Mono.just(mock(Connection.class))).block(Duration.ofSeconds(3));
            provider.observeConnect(Mono.error(new TimeoutException("upstream acquire timeout")))
                    .onErrorComplete().block(Duration.ofSeconds(3));

            assertEquals(2L, exported.getOutcomeCount(Outcome.TIMEOUT));
            assertEquals(1L, exported.getOutcomeCount(Outcome.REJECTED));
            assertEquals(1L, exported.getOutcomeCount(Outcome.ERROR));
            assertEquals(1L, exported.getOutcomeCount(Outcome.SUCCESS));

            // Cancelling BEFORE STREAM_CONFIGURED counts CANCELLED once without double-counting
            AtomicBoolean cancelled = new AtomicBoolean();
            provider.observeConnect(Mono.<Connection>never().doOnCancel(() -> cancelled.set(true)))
                    .subscribe().dispose();
            assertTrue(cancelled.get());
            assertEquals(1L, exported.getOutcomeCount(Outcome.CANCELLED));

            // HTTP/1.1 path where acquire() already runs must NOT double-count in observeConnect()
            doReturn(Mono.just(mock(Connection.class))).when(delegate).acquire(any(), any(), any(), any());
            provider.observeConnect(provider.acquire(null, null, null, null)).block(Duration.ofSeconds(3));
            assertEquals(2L, exported.getOutcomeCount(Outcome.SUCCESS));

            // Cancellation arriving at observeConnect BEFORE delayed inner acquire completion must record strictly ONCE
            Sinks.One<Connection> racingAcquire = Sinks.one();
            doReturn(racingAcquire.asMono()).when(delegate).acquire(any(), any(), any(), any());
            Disposable sub = provider.observeConnect(provider.acquire(null, null, null, null)).subscribe();
            sub.dispose();
            racingAcquire.tryEmitValue(mock(Connection.class));
            long outcomesAfterRace = exported.getOutcomeCount(Outcome.SUCCESS)
                    + exported.getOutcomeCount(Outcome.CANCELLED)
                    + exported.getOutcomeCount(Outcome.TIMEOUT)
                    + exported.getOutcomeCount(Outcome.REJECTED)
                    + exported.getOutcomeCount(Outcome.ERROR);
            assertEquals(8L, outcomesAfterRace);
            assertEquals(2L, exported.getOutcomeCount(Outcome.CANCELLED));
            assertEquals(2L, exported.getOutcomeCount(Outcome.SUCCESS));
        } finally {
            provider.dispose();
        }
    }

    @Test
    public void testHttp2ReuseCountsStreamAcquiredBeforeResponseCancellationAndResponseError() throws Exception {
        final String poolName = "h2c-stream-boundary-" + UUID.randomUUID();
        HttpClientProperties props = new HttpClientProperties();
        HttpClientProperties.Pool pool = props.getPool();
        pool.setName(poolName);
        pool.setType(HttpClientProperties.Pool.PoolType.FIXED);
        pool.setMaxConnections(1);
        pool.setPendingAcquireMaxCount(4);
        pool.setAcquireTimeout(5000L);
        pool.setMetrics(false);

        CountDownLatch headersHeld = new CountDownLatch(1);
        Sinks.Empty<Void> holdRelease = Sinks.empty();
        DisposableServer server = HttpServer.create().host("127.0.0.1").port(0)
                .protocol(HttpProtocol.H2C)
                .route(routes -> routes
                        .get("/ok", (req, res) -> res.sendString(Mono.just("ok")))
                        .get("/hold-headers", (req, res) -> Mono.fromRunnable(headersHeld::countDown)
                                .then(holdRelease.asMono())
                                .then(res.sendString(Mono.just("held")).then()))
                        .get("/abort-headers", (req, res) -> Mono.fromRunnable(
                                () -> res.withConnection(Connection::disposeNow))))
                .bindNow();
        ServerProperties serverProps = new ServerProperties();
        serverProps.getHttp2().setEnabled(true);
        HttpClientFactory factory = new HttpClientFactory(props, null, serverProps);
        ConnectionProvider provider = factory.buildConnectionProvider(pool);
        try {
            HttpClientPoolAutoscalingMetrics exported = findPool(poolName);
            assertNotNull(exported);
            HttpClientConnectionProvider managed = (HttpClientConnectionProvider) provider;
            HttpClient client = HttpClient.create(provider)
                    .protocol(HttpProtocol.H2C)
                    .mapConnect(managed::observeConnect)
                    .observe(managed::onConnectionStateChange);

            // Stream 1 succeeds cleanly.
            assertEquals("ok", client.get().uri("http://127.0.0.1:" + server.port() + "/ok")
                    .responseContent().aggregate().asString().block(Duration.ofSeconds(5)));
            assertEquals(1L, exported.getOutcomeCount(Outcome.SUCCESS));

            // Stream 2 reuses the H2C connection and is cancelled BEFORE response headers arrive -> still SUCCESS.
            Disposable cancelledInResponse = client.get()
                    .uri("http://127.0.0.1:" + server.port() + "/hold-headers")
                    .responseContent().aggregate().asString().subscribe();
            assertTrue(headersHeld.await(5, TimeUnit.SECONDS));
            cancelledInResponse.dispose();
            holdRelease.tryEmitEmpty();
            assertEquals(2L, exported.getOutcomeCount(Outcome.SUCCESS));
            assertEquals(0L, exported.getOutcomeCount(Outcome.CANCELLED));

            // Stream 3 fails before response headers after stream configuration -> still SUCCESS, not ERROR.
            client.get().uri("http://127.0.0.1:" + server.port() + "/abort-headers")
                    .responseContent().aggregate().asString()
                    .onErrorComplete().block(Duration.ofSeconds(5));
            assertEquals(3L, exported.getOutcomeCount(Outcome.SUCCESS));
            assertEquals(0L, exported.getOutcomeCount(Outcome.ERROR));
        } finally {
            holdRelease.tryEmitEmpty();
            provider.disposeLater().block(Duration.ofSeconds(5));
            server.disposeNow(Duration.ofSeconds(5));
        }
    }

    @Test
    public void testBuildGroupRegistryRejectsCollisionWithConfiguredDefaultPoolName() {
        HttpClientProperties props = new HttpClientProperties();
        props.getPool().setName("custom-main");
        HttpClientProperties.Pool group = new HttpClientProperties.Pool();
        group.setName("custom-main");
        group.setType(HttpClientProperties.Pool.PoolType.FIXED);
        group.setMaxConnections(4);
        group.setAcquireTimeout(1000L);
        props.setPoolGroups(java.util.List.of(group));

        HttpClientFactory factory = new HttpClientFactory(props, null, new ServerProperties());
        assertThrows(IllegalArgumentException.class, factory::buildGroupRegistry);
    }

    @Test
    public void testInitialHttp2StreamFailureOrCancelAfterPhysicalAcquireIsNotCountedAsSuccess() {
        String poolName = "h2-cold-acquire-" + UUID.randomUUID();
        ConnectionProvider delegate = mock(ConnectionProvider.class);
        when(delegate.name()).thenReturn(poolName);
        when(delegate.maxConnections()).thenReturn(4);
        HttpClientPoolAutoscalingMetrics poolMetrics = new HttpClientPoolAutoscalingMetrics(poolName, 4, 8);
        HttpClientConnectionProvider provider = new HttpClientConnectionProvider(delegate, false, poolMetrics);
        try {
            doReturn(Mono.just(mock(Connection.class))).when(delegate).acquire(any(), any(), any(), any());

            // Physical connection succeeded, but subsequent stream open failed before STREAM_CONFIGURED.
            provider.observeConnect(provider.acquire(null, null, null, null)
                            .flatMap(conn -> Mono.<Connection>error(new IllegalStateException("h2 stream open failed"))))
                    .onErrorComplete()
                    .block(Duration.ofSeconds(3));
            assertEquals(0L, poolMetrics.getOutcomeCount(Outcome.SUCCESS));
            assertEquals(1L, poolMetrics.getOutcomeCount(Outcome.ERROR));

            // Physical connection succeeded, but stream open was cancelled before STREAM_CONFIGURED.
            provider.observeConnect(provider.acquire(null, null, null, null)
                            .flatMap(conn -> Mono.<Connection>never()))
                    .subscribe()
                    .dispose();
            assertEquals(0L, poolMetrics.getOutcomeCount(Outcome.SUCCESS));
            assertEquals(1L, poolMetrics.getOutcomeCount(Outcome.CANCELLED));
        } finally {
            provider.dispose();
        }
    }

    private Throwable newPoolAcquireTimeoutException(final long timeoutMillis) {
        try {
            Class<?> type = Class.forName("reactor.netty.internal.shaded.reactor.pool.PoolAcquireTimeoutException");
            Constructor<?> ctor = type.getDeclaredConstructor(Duration.class);
            ctor.setAccessible(true);
            return (Throwable) ctor.newInstance(Duration.ofMillis(timeoutMillis));
        } catch (ReflectiveOperationException e) {
            throw new AssertionError("Failed to construct PoolAcquireTimeoutException", e);
        }
    }

    private Throwable newPoolPendingLimitException(final int maxPending) {
        try {
            Class<?> type = Class.forName("reactor.netty.internal.shaded.reactor.pool.PoolAcquirePendingLimitException");
            Constructor<?> ctor = type.getDeclaredConstructor(int.class);
            ctor.setAccessible(true);
            return (Throwable) ctor.newInstance(maxPending);
        } catch (ReflectiveOperationException e) {
            throw new AssertionError("Failed to construct PoolAcquirePendingLimitException", e);
        }
    }

    private void awaitPending(final HttpClientPoolAutoscalingMetrics metrics, final long expected)
            throws InterruptedException {
        long deadline = System.nanoTime() + Duration.ofSeconds(3).toNanos();
        while (System.nanoTime() < deadline && metrics.getPendingAcquires() != expected) {
            Thread.sleep(20L);
        }
        assertEquals(expected, metrics.getPendingAcquires());
    }

    private HttpClientPoolAutoscalingMetrics findPool(final String poolName) {
        return HttpClientPoolAutoscalingMetrics.registered().stream()
                .filter(pool -> poolName.equals(pool.getPoolName()))
                .findFirst()
                .orElse(null);
    }
}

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

package org.apache.shenyu.plugin.cache;

import org.apache.shenyu.common.config.ShenyuConfig.RuleMatchCache;
import org.apache.shenyu.common.config.ShenyuConfig.SelectorMatchCache;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.base.lifecycle.SharedResourcePool.LifecycleException;
import org.apache.shenyu.plugin.base.lifecycle.SharedResourcePool.Reason;
import org.apache.shenyu.plugin.cache.handler.CachePluginDataHandler;
import org.apache.shenyu.plugin.cache.redis.RedisCache;
import org.apache.shenyu.plugin.cache.redis.RedisCacheBuilder;
import org.apache.shenyu.plugin.cache.utils.CacheUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.core.scheduler.Schedulers;

import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class CacheResourceLeaseRaceTest {

    private static final String NS = "cache-subscriptions";

    private static final Duration TIMEOUT = Duration.ofSeconds(5);

    private final RedisCacheBuilder builder = mock(RedisCacheBuilder.class);

    private final CacheResourceLeases leases = new CacheResourceLeases(NS, 3, TIMEOUT, () -> builder);

    private final CachePluginDataHandler handler = new CachePluginDataHandler(leases);

    private final CachePlugin plugin = new CachePlugin(leases);

    private final SelectorData selector = SelectorData.builder().id("race-selector").namespaceId(NS).handle("{}").build();

    private final RuleData rule = RuleData.builder().id("race-rule").selectorId("race-selector").namespaceId(NS).handle("{}").build();

    private final RedisCache first = mock(RedisCache.class);

    private final RedisCache second = mock(RedisCache.class);

    @AfterEach
    void cleanup() {
        handler.removeRule(rule);
        handler.removePlugin(data("{}"));
        leases.close();
    }

    @ParameterizedTest
    @ValueSource(strings = {"delete", "snapshot", "legacy"})
    void slowPreparedRedisCannotOverwriteAnAlreadyAppliedRemovalOrLegacyConfiguration(final String replacement) throws Exception {
        CountDownLatch started = new CountDownLatch(1);
        CountDownLatch resume = new CountDownLatch(1);
        when(builder.builderCache(anyString())).thenReturn(first);
        doAnswer(call -> {
            started.countDown();
            assertTrue(resume.await(5, TimeUnit.SECONDS));
            return null;
        }).when(first).validate(any());
        CompletableFuture<Void> preparing = CompletableFuture.runAsync(() -> handler.handlerPlugin(config("a", false)));
        try {
            assertTrue(started.await(5, TimeUnit.SECONDS));
            if ("delete".equals(replacement)) {
                handler.removePlugin(config("a", false));
            } else if ("snapshot".equals(replacement)) {
                handler.onPluginSnapshotAbsent(NS);
            } else {
                handler.handlerPlugin(data("{\"cacheType\":\"memory\"}"));
                assertNotNull(CacheUtils.getCache());
            }
            final ICache committed = CacheUtils.getCache();
            resume.countDown();
            ExecutionException superseded = assertThrows(ExecutionException.class, () -> preparing.get(5, TimeUnit.SECONDS));
            assertEquals(Reason.SUPERSEDED, ((LifecycleException) superseded.getCause()).reason());
            assertFalse(leases.isActive());
            assertSame(committed, CacheUtils.getCache());
            await().atMost(TIMEOUT).untilAsserted(() -> verify(first).closeManaged());
        } finally {
            resume.countDown();
        }
    }

    @Test
    void snapshotAbsenceOnlyRetiresAdoptedBackendInItsOwnNamespace() {
        when(builder.builderCache(anyString())).thenReturn(first);
        handler.handlerPlugin(config("a", false));
        handler.onPluginSnapshotAbsent(null);
        handler.onPluginSnapshotAbsent("another");
        assertTrue(leases.isActive());
        verify(first, never()).closeManaged();
        handler.onPluginSnapshotAbsent(NS);
        assertFalse(leases.isActive());
        await().atMost(TIMEOUT).untilAsserted(() -> verify(first).closeManaged());
        handler.handlerPlugin(data("{\"cacheType\":\"memory\"}"));
        final ICache legacy = CacheUtils.getCache();
        assertNotNull(legacy);
        handler.onPluginSnapshotAbsent(NS);
        assertSame(legacy, CacheUtils.getCache());
    }

    @Test
    void fullRefreshPreservesServingRowAndBindingUntilCandidateValidates() {
        when(builder.builderCache(anyString())).thenReturn(first, second);
        doThrow(new IllegalStateException("validation failed")).when(second).validate(any());
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(handler), event -> { }, new SelectorMatchCache(), new RuleMatchCache());
        PluginData working = config("a", false);
        PluginData candidate = config("b", false);
        try {
            assertTrue(subscriber.trySubscribePlugin(working));
            final String admitted = leases.selectedOwner(null);
            subscriber.preparePluginRefresh(NS, List.of(candidate));
            assertSame(working, BaseDataCache.getInstance().obtainPluginData("cache"));
            assertFalse(subscriber.trySubscribePlugin(candidate));
            assertSame(working, BaseDataCache.getInstance().obtainPluginData("cache"));
            assertEquals(admitted, leases.selectedOwner(null));
            subscriber.preparePluginRefresh(NS, List.of());
            assertFalse(leases.isActive());
            assertNull(BaseDataCache.getInstance().obtainPluginData("cache"));
        } finally {
            subscriber.unSubscribe(working);
        }
    }

    @Test
    void unscopedLegacyFramesCannotDisableDeleteOrReplaceAnAdoptedCache() {
        when(builder.builderCache(anyString())).thenReturn(first);
        List<Object> events = new ArrayList<>();
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(handler), events::add, new SelectorMatchCache(), new RuleMatchCache());
        PluginData working = config("a", false);
        PluginData legacy = data("{\"cacheType\":\"memory\"}");
        legacy.setNamespaceId(null);
        legacy.setEnabled(false);
        BaseDataCache cache = BaseDataCache.getInstance();
        try {
            subscriber.onPluginRefresh(List.of(working, legacy));
            assertSame(working, cache.obtainPluginData("cache"));
            String admitted = leases.selectedOwner(null);
            assertNotNull(admitted);
            events.clear();
            subscriber.onSubscribe(legacy);
            subscriber.unSubscribe(legacy);
            subscriber.preparePluginRefresh(NS, List.of(legacy));
            subscriber.onPluginRefresh(List.of(legacy));
            subscriber.preparePluginRefresh("other", List.of());
            assertSame(working, cache.obtainPluginData("cache"));
            assertEquals(admitted, leases.selectedOwner(null));
            assertTrue(events.isEmpty());
            subscriber.onSubscribe(data("{\"cacheType\":\"memory\"}"));
            subscriber.onSubscribe(legacy);
            assertSame(legacy, cache.obtainPluginData("cache"));
            subscriber.unSubscribe(legacy);
            assertNull(cache.obtainPluginData("cache"));
        } finally {
            cache.removePluginDataByPluginName("cache");
        }
    }

    @Test
    void onlyScopedAdoptionOptsIntoRefreshRetention() {
        assertFalse(handler.retainsPluginDuringRefresh(data("{\"cacheType\":\"memory\"}")));
        PluginData candidate = config("a", false);
        assertTrue(handler.retainsPluginDuringRefresh(candidate));
        candidate.setEnabled(false);
        assertFalse(handler.retainsPluginDuringRefresh(candidate));
        assertTrue(handler.retainsPluginDuringRefresh(data("{\"resourceLease\":null}")));
        candidate.setEnabled(true);
        candidate.setNamespaceId("elsewhere");
        assertFalse(handler.retainsPluginDuringRefresh(candidate));
        candidate.setNamespaceId(null);
        assertFalse(handler.retainsPluginDuringRefresh(candidate));
    }

    @Test
    void aWithdrawnOwnerNeverUsesTheNewLegacyBackend() {
        when(builder.builderCache(anyString())).thenReturn(first);
        handler.handlerPlugin(config("a", false));
        String admitted = leases.selectedOwner(null);
        handler.handlerPlugin(data("{\"cacheType\":\"memory\"}"));
        AtomicBoolean bypassed = new AtomicBoolean();
        leases.use(admitted, NS, lease -> Mono.error(new AssertionError("withdrawn backend")),
                () -> Mono.fromRunnable(() -> bypassed.set(true))).block(TIMEOUT);
        assertTrue(bypassed.get());
        assertNotNull(CacheUtils.getCache());
    }

    @Test
    void replayingAnEquivalentEndpointWithRevocationKeepsItsValidatedGeneration() {
        when(builder.builderCache(anyString())).thenReturn(first);
        handler.handlerPlugin(config("a", false));
        final String owner = leases.selectedOwner(null);
        PluginData replay = config("a", true);
        replay.setConfig(replay.getConfig().replace("localhost:6379", " LOCALHOST "));
        handler.handlerPlugin(replay);
        assertEquals(owner, leases.selectedOwner(null));
        verify(builder, times(1)).builderCache(anyString());
        verify(first, never()).closeManaged();
    }

    @Test
    void aNewReadTimeoutNeitherRevokesNorValidatesTheBackendAgain() {
        when(builder.builderCache(anyString())).thenReturn(first);
        handler.handlerPlugin(withReadTimeout(config("a", false), 250));
        final String owner = leases.selectedOwner(null);
        assertEquals(Duration.ofMillis(250), CacheUtils.getReadTimeout());
        handler.handlerPlugin(withReadTimeout(config("a", true), 750));
        assertEquals(owner, leases.selectedOwner(null));
        assertEquals(Duration.ofMillis(750), CacheUtils.getReadTimeout());
        verify(builder, times(1)).builderCache(anyString());
        verify(first, times(1)).validate(any());
        verify(first, never()).closeManaged();
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    void anInvalidReadTimeoutDoesNotSupersedeAPreparingUpdate(final boolean leased) throws Exception {
        CountDownLatch started = new CountDownLatch(1);
        CountDownLatch resume = new CountDownLatch(1);
        when(builder.builderCache(anyString())).thenReturn(first);
        doAnswer(call -> {
            started.countDown();
            assertTrue(resume.await(5, TimeUnit.SECONDS));
            return null;
        }).when(first).validate(any());
        CompletableFuture<Void> preparing = CompletableFuture.runAsync(() -> handler.handlerPlugin(config("a", false)));
        try {
            assertTrue(started.await(5, TimeUnit.SECONDS));
            PluginData invalid = withReadTimeout(leased ? config("b", false) : data("{\"cacheType\":\"memory\"}"), 0);
            assertThrows(IllegalArgumentException.class, () -> handler.handlerPlugin(invalid));
            resume.countDown();
            preparing.get(5, TimeUnit.SECONDS);
            assertTrue(leases.isActive());
        } finally {
            resume.countDown();
        }
    }

    @Test
    void aRefreshKeepsThePluginOfALegacyCacheWhenItsNewReadTimeoutIsInvalid() {
        assertTrue(handler.retainsPluginDuringRefresh(withReadTimeout(data("{\"cacheType\":\"memory\"}"), 0)));
        assertFalse(handler.retainsPluginDuringRefresh(withReadTimeout(data("{\"cacheType\":\"memory\"}"), 750)));
    }

    @Test
    void gatewayCloseOnANonblockingThreadStartsCleanupWithoutWaitingOnItsWorker() {
        when(builder.builderCache(anyString())).thenReturn(first);
        handler.handlerPlugin(config("a", false));
        Mono.fromRunnable(leases::close).subscribeOn(Schedulers.parallel()).block(TIMEOUT);
        assertFalse(leases.isActive());
        await().atMost(TIMEOUT).untilAsserted(() -> verify(first).closeManaged());
    }

    @Test
    void failedRevocationReplacementStaysUncachedUntilAnAuthorizedNamespaceUpdate() {
        when(builder.builderCache(anyString())).thenReturn(first, second);
        doThrow(new IllegalStateException("invalid candidate")).when(second).validate(any());
        handler.handlerPlugin(config("a", false));
        assertThrows(LifecycleException.class, () -> handler.handlerPlugin(config("b", true)));
        PluginData unscoped = data("{\"cacheType\":\"memory\"}");
        unscoped.setNamespaceId(null);
        handler.handlerPlugin(unscoped);
        assertFalse(leases.isActive());
        String withdrawn = leases.selectedOwner(null);
        assertNotNull(withdrawn);
        AtomicBoolean forwarded = new AtomicBoolean();
        leases.use(withdrawn, NS, lease -> Mono.error(new AssertionError("revoked cache")),
                () -> Mono.fromRunnable(() -> forwarded.set(true))).block(TIMEOUT);
        assertTrue(forwarded.get());
        assertNull(CacheUtils.getCache());
        handler.handlerPlugin(data("{\"cacheType\":\"memory\"}"));
        assertNull(leases.selectedOwner(null));
        assertNotNull(CacheUtils.getCache());
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    void independentlySubscribedFillReleasesOnWriteFailureOrRevocation(final boolean revoke) {
        when(builder.builderCache(anyString())).thenReturn(first, second);
        when(first.getData(anyString())).thenReturn(Mono.empty());
        Sinks.One<Boolean> result = Sinks.one();
        Sinks.One<Void> subscribed = Sinks.one();
        AtomicBoolean cancelled = new AtomicBoolean();
        when(first.cacheData(anyString(), any(), anyLong())).thenReturn(result.asMono()
                .doOnSubscribe(subscription -> subscribed.tryEmitEmpty()).doOnCancel(() -> cancelled.set(true)));
        handler.handlerPlugin(config("a", false));
        handler.handlerRule(rule);
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/store"));
        plugin.doExecute(exchange, upstream -> {
            upstream.getResponse().setStatusCode(HttpStatus.OK);
            return upstream.getResponse().writeWith(Mono.just(upstream.getResponse().bufferFactory().wrap(new byte[]{1})));
        }, selector, rule).block(TIMEOUT);
        subscribed.asMono().block(TIMEOUT);
        handler.handlerPlugin(config("b", revoke));
        if (revoke) {
            assertTrue(cancelled.get());
        } else {
            verify(first, never()).closeManaged();
            result.tryEmitError(new IllegalStateException("write unavailable"));
        }
        await().atMost(TIMEOUT).untilAsserted(() -> verify(first).closeManaged());
        verify(second, never()).cacheData(anyString(), any(), anyLong());
    }

    @Test
    void followerWaitsForTheAdmittedRedisWriteAcrossReplacement() throws Exception {
        when(builder.builderCache(anyString())).thenReturn(first, second);
        when(first.getData(anyString())).thenReturn(Mono.empty());
        Sinks.One<Boolean> stored = Sinks.one();
        Sinks.One<Void> subscribed = Sinks.one();
        when(first.cacheData(anyString(), any(), anyLong())).thenReturn(stored.asMono().doOnSubscribe(ignored -> subscribed.tryEmitEmpty()));
        handler.handlerPlugin(data("""
                {"cacheType":"redis","url":"localhost:6379","singleFlightEnabled":true,"singleFlightWaitTimeoutMillis":5000,
                 "resourceLease":{"securityScope":"unit","credentialVersion":"a"}}
                """));
        handler.handlerRule(rule);
        MockServerWebExchange leader = MockServerWebExchange.from(MockServerHttpRequest.get("/fill"));
        plugin.doExecute(leader, upstream -> {
            upstream.getResponse().setStatusCode(HttpStatus.OK);
            return upstream.getResponse().writeWith(Mono.just(upstream.getResponse().bufferFactory().wrap(new byte[]{'A'})));
        }, selector, rule).block(TIMEOUT);
        subscribed.asMono().block(TIMEOUT);
        MockServerWebExchange follower = MockServerWebExchange.from(MockServerHttpRequest.get("/fill"));
        CompletableFuture<Void> replay = plugin.doExecute(follower, upstream -> Mono.error(new AssertionError("duplicate fill")), selector, rule).toFuture();
        try {
            handler.handlerPlugin(config("b", false));
            assertFalse(replay.isDone());
            verify(first, never()).closeManaged();
            stored.tryEmitValue(true);
            replay.get(5, TimeUnit.SECONDS);
            assertEquals("A", follower.getResponse().getBodyAsString().block(TIMEOUT));
            await().atMost(TIMEOUT).untilAsserted(() -> verify(first).closeManaged());
            verify(second, never()).cacheData(anyString(), any(), anyLong());
        } finally {
            stored.tryEmitEmpty();
            replay.cancel(true);
        }
    }

    @Test
    void cancelledReadStopsBeforeOriginAndCreatesNoFill() {
        when(builder.builderCache(anyString())).thenReturn(first, second);
        AtomicBoolean cancelled = new AtomicBoolean();
        when(first.getData(anyString())).thenReturn(Mono.<byte[]>never().doOnCancel(() -> cancelled.set(true)));
        handler.handlerPlugin(config("a", false));
        handler.handlerRule(rule);
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/read"));
        Disposable request = plugin.doExecute(exchange, upstream -> Mono.error(new AssertionError("origin should not run")), selector, rule).subscribe();
        handler.handlerPlugin(config("b", false));
        verify(first, never()).closeManaged();
        request.dispose();
        assertTrue(cancelled.get());
        await().atMost(TIMEOUT).untilAsserted(() -> verify(first).closeManaged());
        verify(first, never()).cacheData(anyString(), any(), anyLong());
        assertNull(CacheUtils.getCache());
    }

    private PluginData config(final String generation, final boolean revoke) {
        return data("""
                {"cacheType":"redis","url":"localhost:6379","resourceLease":{"securityScope":"unit","credentialVersion":"%s","revokePrevious":%s}}
                """.formatted(generation, revoke));
    }

    private PluginData withReadTimeout(final PluginData plugin, final int readTimeoutMillis) {
        plugin.setConfig(plugin.getConfig().trim().replaceFirst("\\{", "{\"readTimeoutMillis\":" + readTimeoutMillis + ","));
        return plugin;
    }

    private PluginData data(final String config) {
        return PluginData.builder().name("cache").namespaceId(NS).enabled(true).config(config).build();
    }
}

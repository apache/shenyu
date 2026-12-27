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

import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.impl.CacheRuleHandle;
import org.apache.shenyu.common.dto.convert.selector.CacheUpstream;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.Singleton;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.cache.cache.ApplicationConfigCache;
import org.apache.shenyu.plugin.cache.cache.ResponseSingleFlight;
import org.apache.shenyu.plugin.cache.handler.CachePluginDataHandler;
import org.apache.shenyu.plugin.cache.memory.MemoryCache;
import org.apache.shenyu.plugin.cache.utils.CacheUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.context.ApplicationContext;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatusCode;
import org.springframework.http.MediaType;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Verifies that concurrent misses on one key share a single upstream fill.
 */
class CacheSingleFlightTest {

    private static final String SELECTOR = "cache-single-flight-selector";

    private static final String URI = "http://gateway.example/cache-single-flight";

    private final CachePlugin plugin = new CachePlugin();

    private final SelectorData selector = new SelectorData();

    private final RuleData rule = new RuleData();

    private ICache cache;

    private ResponseSingleFlight previousSingleFlight;

    private ApplicationContext previousContext;

    @BeforeEach
    void setUp() {
        previousSingleFlight = Singleton.INST.get(ResponseSingleFlight.class);
        previousContext = SpringBeanUtils.getInstance().getApplicationContext();
        selector.setId(SELECTOR);
        selector.setHandle("{\"cacheType\":\"memory\",\"url\":\"memory://single-flight\"}");
        rule.setSelectorId(SELECTOR);
        rule.setId("cache-single-flight-rule");
        CachePluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(rule), new CacheRuleHandle());
        cache = ApplicationConfigCache.getInstance().init(SELECTOR, GsonUtils.getInstance().fromJson(selector.getHandle(), CacheUpstream.class));
        ApplicationContext context = mock(ApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(context);
    }

    @AfterEach
    void tearDown() {
        ApplicationConfigCache.getInstance().invalidateCache(SELECTOR);
        CachePluginDataHandler.CACHED_HANDLE.get().removeHandle(CacheKeyUtils.INST.getKey(rule));
        if (Objects.isNull(previousSingleFlight)) {
            Singleton.INST.remove(ResponseSingleFlight.class);
        } else {
            Singleton.INST.single(ResponseSingleFlight.class, previousSingleFlight);
        }
        SpringBeanUtils.getInstance().setApplicationContext(previousContext);
    }

    @Test
    void testConcurrentMissesShareOneFill() throws Exception {
        Singleton.INST.single(ResponseSingleFlight.class, new ResponseSingleFlight(64, 64, 5000L, 30000L, 1048576L));
        Sinks.One<Void> gate = Sinks.one();
        CountDownLatch leaderStarted = new CountDownLatch(1);
        AtomicInteger calls = new AtomicInteger();
        ShenyuPluginChain chain = exchange -> {
            calls.incrementAndGet();
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            leaderStarted.countDown();
            return gate.asMono().then(write(exchange, "shared"));
        };
        MockServerWebExchange leader = request();
        Disposable leaderSubscription = execute(leader, chain).subscribe();
        try {
            assertTrue(leaderStarted.await(5, TimeUnit.SECONDS));
            MockServerWebExchange follower = request();

            StepVerifier.create(execute(follower, chain))
                    .then(() -> gate.tryEmitEmpty())
                    .verifyComplete();

            assertEquals(1, calls.get());
            assertEquals("shared", follower.getResponse().getBodyAsString().block());
            assertEquals("shared", leader.getResponse().getBodyAsString().block());
        } finally {
            leaderSubscription.dispose();
        }
    }

    @ParameterizedTest
    @CsvSource({"en, 1", "fr, 2"})
    void testFollowerRespectsVaryAcceptLanguage(final String followerLanguage, final int expectedCalls) {
        Singleton.INST.single(ResponseSingleFlight.class, new ResponseSingleFlight(64, 64, 5000L, 30000L, 1048576L));
        Sinks.One<Void> gate = Sinks.one();
        AtomicInteger calls = new AtomicInteger();
        ShenyuPluginChain chain = exchange -> {
            calls.incrementAndGet();
            String language = exchange.getRequest().getHeaders().getFirst(HttpHeaders.ACCEPT_LANGUAGE);
            exchange.getResponse().getHeaders().setVary(List.of(HttpHeaders.ACCEPT_LANGUAGE));
            exchange.getResponse().getHeaders().set(HttpHeaders.CONTENT_LANGUAGE, language);
            return gate.asMono().then(Mono.defer(() -> write(exchange, language)));
        };
        MockServerWebExchange leader = request("en");
        MockServerWebExchange follower = request(followerLanguage);

        StepVerifier.create(Mono.when(execute(leader, chain), execute(follower, chain)))
                .then(() -> assertEquals(1, calls.get()))
                .then(() -> assertEquals(Sinks.EmitResult.OK, gate.tryEmitEmpty()))
                .expectComplete()
                .verify(Duration.ofSeconds(5));

        assertEquals(expectedCalls, calls.get());
        assertEquals("en", leader.getResponse().getBodyAsString().block());
        assertEquals(followerLanguage, follower.getResponse().getHeaders().getFirst(HttpHeaders.CONTENT_LANGUAGE));
        assertEquals(followerLanguage, follower.getResponse().getBodyAsString().block());
    }

    @Test
    void testDisabledCoalescingForwardsEveryRequest() throws Exception {
        Singleton.INST.single(ResponseSingleFlight.class, ResponseSingleFlight.disabled());
        Sinks.One<Void> gate = Sinks.one();
        CountDownLatch leaderStarted = new CountDownLatch(1);
        AtomicInteger calls = new AtomicInteger();
        ShenyuPluginChain chain = exchange -> {
            calls.incrementAndGet();
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            leaderStarted.countDown();
            return gate.asMono().then(write(exchange, "body-" + calls.get()));
        };
        MockServerWebExchange leader = request();
        Disposable leaderSubscription = execute(leader, chain).subscribe();
        try {
            assertTrue(leaderStarted.await(5, TimeUnit.SECONDS));
            MockServerWebExchange follower = request();

            StepVerifier.create(execute(follower, chain))
                    .then(() -> gate.tryEmitEmpty())
                    .verifyComplete();

            assertEquals(2, calls.get());
            assertEquals("body-2", follower.getResponse().getBodyAsString().block());
        } finally {
            leaderSubscription.dispose();
        }
    }

    @Test
    void testFollowerFillsWhenLeaderResponseCannotBeShared() throws Exception {
        Singleton.INST.single(ResponseSingleFlight.class, new ResponseSingleFlight(64, 64, 5000L, 30000L, 1048576L));
        Sinks.One<Void> gate = Sinks.one();
        CountDownLatch leaderStarted = new CountDownLatch(1);
        AtomicInteger calls = new AtomicInteger();
        ShenyuPluginChain chain = exchange -> {
            int call = calls.incrementAndGet();
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            if (call == 1) {
                exchange.getResponse().getHeaders().add(HttpHeaders.SET_COOKIE, "session=private");
                leaderStarted.countDown();
                return gate.asMono().then(write(exchange, "private"));
            }
            return write(exchange, "shared");
        };
        MockServerWebExchange leader = request();
        Disposable leaderSubscription = execute(leader, chain).subscribe();
        try {
            assertTrue(leaderStarted.await(5, TimeUnit.SECONDS));
            MockServerWebExchange follower = request();

            StepVerifier.create(execute(follower, chain))
                    .then(() -> gate.tryEmitEmpty())
                    .verifyComplete();

            assertEquals(2, calls.get());
            assertEquals("shared", follower.getResponse().getBodyAsString().block());
        } finally {
            leaderSubscription.dispose();
        }
    }

    @Test
    void testFollowerFillsAfterWaitingTooLong() throws Exception {
        Singleton.INST.single(ResponseSingleFlight.class, new ResponseSingleFlight(64, 64, 50L, 30000L, 1048576L));
        Sinks.One<Void> gate = Sinks.one();
        CountDownLatch leaderStarted = new CountDownLatch(1);
        AtomicInteger calls = new AtomicInteger();
        ShenyuPluginChain chain = exchange -> {
            int call = calls.incrementAndGet();
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            if (call == 1) {
                leaderStarted.countDown();
                return gate.asMono().then(write(exchange, "slow"));
            }
            return write(exchange, "fast");
        };
        MockServerWebExchange leader = request();
        Disposable leaderSubscription = execute(leader, chain).subscribe();
        try {
            assertTrue(leaderStarted.await(5, TimeUnit.SECONDS));
            MockServerWebExchange follower = request();

            StepVerifier.create(execute(follower, chain)).verifyComplete();

            assertEquals(2, calls.get());
            assertEquals("fast", follower.getResponse().getBodyAsString().block());
        } finally {
            leaderSubscription.dispose();
        }
    }

    @Test
    void testFollowerFillsWhenResponseExceedsShareLimit() throws Exception {
        Singleton.INST.single(ResponseSingleFlight.class, new ResponseSingleFlight(64, 64, 5000L, 30000L, 4L));
        Sinks.One<Void> gate = Sinks.one();
        CountDownLatch leaderStarted = new CountDownLatch(1);
        AtomicInteger calls = new AtomicInteger();
        ShenyuPluginChain chain = exchange -> {
            int call = calls.incrementAndGet();
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            if (call == 1) {
                leaderStarted.countDown();
                return gate.asMono().then(write(exchange, "larger-than-limit"));
            }
            return write(exchange, "fast");
        };
        MockServerWebExchange leader = request();
        Disposable leaderSubscription = execute(leader, chain).subscribe();
        try {
            assertTrue(leaderStarted.await(5, TimeUnit.SECONDS));
            MockServerWebExchange follower = request();

            StepVerifier.create(execute(follower, chain))
                    .then(() -> gate.tryEmitEmpty())
                    .verifyComplete();

            assertEquals(2, calls.get());
            assertEquals("fast", follower.getResponse().getBodyAsString().block());

            // The follower's entry must survive the leader finishing within its timeout: the leader
            // starts its cache write before notifying followers, so it cannot overwrite the fresher
            // entry the follower cached while handling the unshareable packet.
            MockServerWebExchange hit = request();
            StepVerifier.create(execute(hit, chain)).verifyComplete();
            assertEquals(2, calls.get());
            assertEquals("fast", hit.getResponse().getBodyAsString().block());
        } finally {
            leaderSubscription.dispose();
        }
    }

    @Test
    void testFollowerIsNotifiedOnlyAfterAsyncStoreCompletes() throws Exception {
        Singleton.INST.single(ResponseSingleFlight.class, new ResponseSingleFlight(64, 64, 5000L, 30000L, 4L));
        // Route both reads and writes to a backend whose first store only lands when released, like a
        // Redis SET that has been scheduled but not yet completed.
        ApplicationConfigCache.getInstance().invalidateCache(SELECTOR);
        selector.setHandle("{\"cacheType\":\"memory\"}");
        List<String> events = new CopyOnWriteArrayList<>();
        Sinks.One<Void> storeGate = Sinks.one();
        CountDownLatch storeStarted = new CountDownLatch(1);
        CountDownLatch storeCompleted = new CountDownLatch(1);
        Singleton.INST.single(ICache.class, new AsyncFirstStoreCache(events, storeGate, storeStarted, storeCompleted));
        Sinks.One<Void> gate = Sinks.one();
        CountDownLatch leaderStarted = new CountDownLatch(1);
        CountDownLatch followerFinished = new CountDownLatch(1);
        AtomicInteger calls = new AtomicInteger();
        ShenyuPluginChain chain = exchange -> {
            int call = calls.incrementAndGet();
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            if (call == 1) {
                leaderStarted.countDown();
                return gate.asMono().then(write(exchange, "larger-than-limit"));
            }
            events.add("follower-fill");
            return write(exchange, "fast");
        };
        MockServerWebExchange leader = request();
        Disposable leaderSubscription = execute(leader, chain).subscribe();
        Disposable followerSubscription = null;
        try {
            assertTrue(leaderStarted.await(5, TimeUnit.SECONDS));
            MockServerWebExchange follower = request();
            followerSubscription = execute(follower, chain)
                    .subscribe(ignored -> { }, error -> followerFinished.countDown(), followerFinished::countDown);
            gate.tryEmitEmpty();
            assertTrue(storeStarted.await(5, TimeUnit.SECONDS));
            // Give a follower that was notified early the chance to fill and cache its own entry before
            // the leader's store lands; with the fix it is still waiting at this point.
            boolean followerFinishedEarly = followerFinished.await(500, TimeUnit.MILLISECONDS);
            assertFalse(followerFinishedEarly, "follower was notified before the leader store completed");
            assertEquals(1, calls.get());
            storeGate.tryEmitEmpty();
            assertTrue(storeCompleted.await(5, TimeUnit.SECONDS));
            assertTrue(followerFinished.await(5, TimeUnit.SECONDS));
            assertEquals(2, calls.get());
            assertEquals("fast", follower.getResponse().getBodyAsString().block());
            assertTrue(events.indexOf("leader-store") < events.indexOf("follower-fill"),
                    "leader store must complete before the follower fills: " + events);
            MockServerWebExchange hit = request();
            StepVerifier.create(execute(hit, chain)).verifyComplete();
            assertEquals(2, calls.get());
            assertEquals("fast", hit.getResponse().getBodyAsString().block());
        } finally {
            storeGate.tryEmitEmpty();
            leaderSubscription.dispose();
            if (Objects.nonNull(followerSubscription)) {
                followerSubscription.dispose();
            }
            Singleton.INST.remove(ICache.class);
        }
    }

    @Test
    void testCompleteWithEmptyPacketReturnsFalse() {
        ResponseSingleFlight singleFlight = new ResponseSingleFlight(64, 64, 5000L, 30000L, 1048576L);
        ResponseSingleFlight.Fill released = singleFlight.lead("empty-packet").orElseThrow();
        assertFalse(released.complete(Optional.empty()));
        ResponseSingleFlight.Fill published = singleFlight.lead("packet").orElseThrow();
        assertTrue(published.complete(Optional.of(new byte[] {1})));
        assertFalse(published.complete(Optional.of(new byte[] {2})));
    }

    @Test
    void testCompleteReturnsFalseWhenStoreSupplierThrows() {
        ResponseSingleFlight singleFlight = new ResponseSingleFlight(64, 64, 5000L, 30000L, 1048576L);
        ResponseSingleFlight.Fill fill = singleFlight.lead("store-throws").orElseThrow();
        // The store never started, so complete must report false, and the key must be released so a
        // later request can lead a fresh fill instead of waiting on this one.
        assertFalse(fill.complete(Optional.of(new byte[] {1}), () -> {
            throw new IllegalStateException("store unavailable");
        }));
        assertTrue(singleFlight.lead("store-throws").isPresent());
    }

    @Test
    void testFollowerFillsWhenNoWaiterSlotIsAvailable() throws Exception {
        Singleton.INST.single(ResponseSingleFlight.class, new ResponseSingleFlight(64, 0, 5000L, 30000L, 1048576L));
        Sinks.One<Void> gate = Sinks.one();
        CountDownLatch leaderStarted = new CountDownLatch(1);
        AtomicInteger calls = new AtomicInteger();
        ShenyuPluginChain chain = exchange -> {
            int call = calls.incrementAndGet();
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            if (call == 1) {
                leaderStarted.countDown();
                return gate.asMono().then(write(exchange, "slow"));
            }
            return write(exchange, "fast");
        };
        MockServerWebExchange leader = request();
        Disposable leaderSubscription = execute(leader, chain).subscribe();
        try {
            assertTrue(leaderStarted.await(5, TimeUnit.SECONDS));
            MockServerWebExchange follower = request();

            StepVerifier.create(execute(follower, chain)).verifyComplete();

            assertEquals(2, calls.get());
            assertEquals("fast", follower.getResponse().getBodyAsString().block());
        } finally {
            leaderSubscription.dispose();
        }
    }

    @Test
    void testDistinctKeysFillIndependently() throws Exception {
        Singleton.INST.single(ResponseSingleFlight.class, new ResponseSingleFlight(64, 64, 5000L, 30000L, 1048576L));
        Sinks.One<Void> gate = Sinks.one();
        CountDownLatch leaderStarted = new CountDownLatch(1);
        AtomicInteger calls = new AtomicInteger();
        ShenyuPluginChain chain = exchange -> {
            calls.incrementAndGet();
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            leaderStarted.countDown();
            return gate.asMono().then(write(exchange, "body"));
        };
        MockServerWebExchange leader = request();
        Disposable leaderSubscription = execute(leader, chain).subscribe();
        try {
            assertTrue(leaderStarted.await(5, TimeUnit.SECONDS));
            MockServerWebExchange other = MockServerWebExchange.from(
                    MockServerHttpRequest.get(URI + "/other").build());

            StepVerifier.create(execute(other, chain))
                    .then(() -> gate.tryEmitEmpty())
                    .verifyComplete();

            assertEquals(2, calls.get());
            assertEquals("body", other.getResponse().getBodyAsString().block());
        } finally {
            leaderSubscription.dispose();
        }
    }

    @Test
    void testCancelledFollowerReleasesItsSlot() {
        Singleton.INST.single(ResponseSingleFlight.class, new ResponseSingleFlight(64, 2, 5000L, 30000L, 1048576L));
        Sinks.One<Void> gate = Sinks.one();
        Sinks.One<Void> cancel = Sinks.one();
        AtomicInteger calls = new AtomicInteger();
        ShenyuPluginChain chain = exchange -> {
            calls.incrementAndGet();
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            return gate.asMono().then(Mono.defer(() -> write(exchange, "shared")));
        };
        MockServerWebExchange leader = request();
        MockServerWebExchange follower = request();
        MockServerWebExchange cancelled = request();
        MockServerWebExchange replacement = request();

        // Both waiter slots are occupied until the cancelled follower makes room for its replacement.
        Mono<Void> replaceWaiter = execute(cancelled, chain).takeUntilOther(cancel.asMono())
                .then(Mono.defer(() -> execute(replacement, chain)));
        StepVerifier.create(Mono.when(execute(leader, chain), execute(follower, chain), replaceWaiter))
                .then(() -> assertEquals(Sinks.EmitResult.OK, cancel.tryEmitEmpty()))
                .then(() -> assertEquals(Sinks.EmitResult.OK, gate.tryEmitEmpty()))
                .expectComplete()
                .verify(Duration.ofSeconds(5));

        assertEquals(1, calls.get());
        assertFalse(cancelled.getResponse().isCommitted());
        assertEquals("shared", follower.getResponse().getBodyAsString().block());
        assertEquals("shared", replacement.getResponse().getBodyAsString().block());
    }

    @Test
    void testFillsWhenNoKeySlotIsAvailable() throws Exception {
        Singleton.INST.single(ResponseSingleFlight.class, new ResponseSingleFlight(1, 64, 50L, 30000L, 1048576L));
        Sinks.One<Void> gate = Sinks.one();
        CountDownLatch leaderStarted = new CountDownLatch(1);
        AtomicInteger calls = new AtomicInteger();
        ShenyuPluginChain chain = exchange -> {
            int call = calls.incrementAndGet();
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            if (call == 1) {
                leaderStarted.countDown();
                return gate.asMono().then(write(exchange, "slow"));
            }
            return write(exchange, "fast-" + call);
        };
        MockServerWebExchange leader = request();
        Disposable leaderSubscription = execute(leader, chain).subscribe();
        try {
            assertTrue(leaderStarted.await(5, TimeUnit.SECONDS));
            MockServerWebExchange otherKey = MockServerWebExchange.from(
                    MockServerHttpRequest.get(URI + "/capacity").build());

            StepVerifier.create(execute(otherKey, chain)).verifyComplete();

            assertEquals(2, calls.get());
            assertEquals("fast-2", otherKey.getResponse().getBodyAsString().block());
        } finally {
            leaderSubscription.dispose();
        }
    }

    @Test
    void testFollowerFillsWhenLeaderChainFails() throws Exception {
        Singleton.INST.single(ResponseSingleFlight.class, new ResponseSingleFlight(64, 64, 5000L, 30000L, 1048576L));
        Sinks.One<Void> gate = Sinks.one();
        CountDownLatch leaderStarted = new CountDownLatch(1);
        AtomicInteger calls = new AtomicInteger();
        IllegalStateException failure = new IllegalStateException("upstream failed");
        ShenyuPluginChain chain = exchange -> {
            int call = calls.incrementAndGet();
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            if (call == 1) {
                leaderStarted.countDown();
                return gate.asMono().then(Mono.error(failure));
            }
            return write(exchange, "recovered");
        };
        MockServerWebExchange leader = request();
        Disposable leaderSubscription = execute(leader, chain).subscribe();
        try {
            assertTrue(leaderStarted.await(5, TimeUnit.SECONDS));
            MockServerWebExchange follower = request();

            StepVerifier.create(execute(follower, chain))
                    .then(() -> gate.tryEmitEmpty())
                    .verifyComplete();

            assertEquals(2, calls.get());
            assertEquals("recovered", follower.getResponse().getBodyAsString().block());
        } finally {
            leaderSubscription.dispose();
        }
    }

    @ParameterizedTest
    @ValueSource(ints = {201, 404})
    void testFollowerReplaysLeaderStatus(final int status) throws Exception {
        Singleton.INST.single(ResponseSingleFlight.class, new ResponseSingleFlight(64, 64, 5000L, 30000L, 1048576L));
        Sinks.One<Void> gate = Sinks.one();
        CountDownLatch leaderStarted = new CountDownLatch(1);
        AtomicInteger calls = new AtomicInteger();
        ShenyuPluginChain chain = exchange -> {
            calls.incrementAndGet();
            exchange.getResponse().setStatusCode(HttpStatusCode.valueOf(status));
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            exchange.getResponse().getHeaders().set("X-Upstream", "leader");
            leaderStarted.countDown();
            return gate.asMono().then(write(exchange, "body"));
        };
        MockServerWebExchange leader = request();
        Disposable leaderSubscription = execute(leader, chain).subscribe();
        try {
            assertTrue(leaderStarted.await(5, TimeUnit.SECONDS));
            MockServerWebExchange follower = request();

            StepVerifier.create(execute(follower, chain))
                    .then(() -> gate.tryEmitEmpty())
                    .verifyComplete();

            assertEquals(1, calls.get());
            assertEquals(status, follower.getResponse().getStatusCode().value());
            assertEquals("leader", follower.getResponse().getHeaders().getFirst("X-Upstream"));
            assertEquals("body", follower.getResponse().getBodyAsString().block());
        } finally {
            leaderSubscription.dispose();
        }
    }

    @Test
    void testExpiredLeaderDoesNotOverwriteNewerCacheEntry() throws Exception {
        Singleton.INST.single(ResponseSingleFlight.class, new ResponseSingleFlight(64, 64, 1000L, 100L, 1048576L));
        Sinks.One<Void> gate = Sinks.one();
        CountDownLatch leaderStarted = new CountDownLatch(1);
        CountDownLatch leaderFinished = new CountDownLatch(1);
        AtomicInteger calls = new AtomicInteger();
        ShenyuPluginChain chain = exchange -> {
            int call = calls.incrementAndGet();
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            if (call == 1) {
                leaderStarted.countDown();
                return gate.asMono().then(write(exchange, "v1"));
            }
            return write(exchange, "v2");
        };
        MockServerWebExchange leader = request();
        Disposable leaderSubscription = execute(leader, chain)
                .subscribe(ignored -> { }, error -> leaderFinished.countDown(), leaderFinished::countDown);
        try {
            assertTrue(leaderStarted.await(5, TimeUnit.SECONDS));
            // Let the leader outlive the fill timeout, so the next request sweeps its fill and caches v2.
            Thread.sleep(250L);
            MockServerWebExchange second = request();
            StepVerifier.create(execute(second, chain)).verifyComplete();
            assertEquals("v2", second.getResponse().getBodyAsString().block());

            MockServerWebExchange hitBefore = request();
            StepVerifier.create(execute(hitBefore, chain)).verifyComplete();
            assertEquals("v2", hitBefore.getResponse().getBodyAsString().block());
            assertEquals(2, calls.get());

            gate.tryEmitEmpty();
            assertTrue(leaderFinished.await(5, TimeUnit.SECONDS));
            assertEquals("v1", leader.getResponse().getBodyAsString().block());

            MockServerWebExchange hitAfter = request();
            StepVerifier.create(execute(hitAfter, chain)).verifyComplete();
            assertEquals("v2", hitAfter.getResponse().getBodyAsString().block());
            assertEquals(2, calls.get());
        } finally {
            leaderSubscription.dispose();
        }
    }

    @ParameterizedTest(name = "Late response after cache replacement, selector backend = {0}")
    @ValueSource(booleans = {true, false})
    void testLateResponseCannotRepopulateAReplacement(final boolean selectorBackend) throws Exception {
        Singleton.INST.single(ResponseSingleFlight.class, ResponseSingleFlight.disabled());
        ICache previous = Singleton.INST.get(ICache.class);
        if (!selectorBackend) {
            ApplicationConfigCache.getInstance().invalidateCache(SELECTOR);
            selector.setHandle("{\"cacheType\":\"memory\"}");
            cache = new MemoryCache();
            Singleton.INST.single(ICache.class, cache);
        }
        Sinks.One<Void> gate = Sinks.one();
        AtomicInteger calls = new AtomicInteger();
        ShenyuPluginChain chain = exchange -> {
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            return calls.incrementAndGet() == 1 ? gate.asMono().then(write(exchange, "old")) : write(exchange, "new");
        };
        MockServerWebExchange original = request();
        CompletableFuture<Void> inFlight = execute(original, chain).toFuture();
        try {
            assertEquals(1, calls.get());
            if (selectorBackend) {
                replaceSelectorCache();
            } else {
                Singleton.INST.single(ICache.class, new MemoryCache());
                cache.close();
            }
            MockServerWebExchange replacement = request();
            StepVerifier.create(execute(replacement, chain)).expectComplete().verify(Duration.ofSeconds(5));
            assertEquals("new", replacement.getResponse().getBodyAsString().block());
            assertEquals(2, calls.get());
            assertReplacementHit();
            gate.tryEmitEmpty();
            inFlight.get(5, TimeUnit.SECONDS);
            assertEquals("old", original.getResponse().getBodyAsString().block());
            assertReplacementHit();
            assertFalse(cache.isExist(CacheUtils.responseKey(original, SELECTOR, rule.getId())).block());
        } finally {
            inFlight.cancel(true);
            if (!selectorBackend) {
                CacheUtils.getCache().close();
                if (Objects.isNull(previous)) {
                    Singleton.INST.remove(ICache.class);
                } else {
                    Singleton.INST.single(ICache.class, previous);
                }
            }
        }
    }

    @Test
    void testConcurrentFillsStayWithTheirSelectorBackend() throws Exception {
        Singleton.INST.single(ResponseSingleFlight.class, new ResponseSingleFlight(64, 64, 5000L, 30000L, 1048576L));
        Sinks.One<Void> first = Sinks.one();
        Sinks.One<Void> second = Sinks.one();
        AtomicInteger calls = new AtomicInteger();
        ShenyuPluginChain chain = exchange -> {
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
            return calls.incrementAndGet() == 1 ? first.asMono().then(write(exchange, "old")) : second.asMono().then(write(exchange, "new"));
        };
        MockServerWebExchange oldFollower = request();
        MockServerWebExchange newFollower = request();
        CompletableFuture<Void> oldFill = Mono.when(execute(request(), chain), execute(oldFollower, chain)).toFuture();
        try {
            assertEquals(1, calls.get());
            replaceSelectorCache();
            CompletableFuture<Void> newFill = Mono.when(execute(request(), chain), execute(newFollower, chain)).toFuture();
            try {
                assertEquals(2, calls.get(), "the replacement needs its own leader and must coalesce its own followers");
                first.tryEmitEmpty();
                oldFill.get(5, TimeUnit.SECONDS);
                assertEquals("old", oldFollower.getResponse().getBodyAsString().block());
                assertFalse(newFill.isDone());
                ICache replacement = ApplicationConfigCache.getInstance().get(SELECTOR);
                assertFalse(replacement.isExist(CacheUtils.responseKey(newFollower, SELECTOR, rule.getId())).block());
                second.tryEmitEmpty();
                newFill.get(5, TimeUnit.SECONDS);
                assertEquals("new", newFollower.getResponse().getBodyAsString().block());
                assertEquals(2, calls.get());
                assertReplacementHit();
            } finally {
                newFill.cancel(true);
            }
        } finally {
            oldFill.cancel(true);
        }
    }

    private void replaceSelectorCache() {
        selector.setContinued(true);
        selector.setHandle("{\"cacheType\":\"memory\",\"url\":\"memory://replacement\"}");
        new CachePluginDataHandler().handlerSelector(selector);
    }

    private void assertReplacementHit() {
        MockServerWebExchange hit = request();
        ShenyuPluginChain unexpected = exchange -> Mono.error(new AssertionError("expected a cache hit on the replacement"));
        StepVerifier.create(execute(hit, unexpected)).expectComplete().verify(Duration.ofSeconds(5));
        assertEquals("new", hit.getResponse().getBodyAsString().block());
    }

    private Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
        return plugin.doExecute(exchange, chain, selector, rule);
    }

    private static Mono<Void> write(final ServerWebExchange exchange, final String body) {
        return exchange.getResponse().writeWith(Mono.just(exchange.getResponse().bufferFactory().wrap(body.getBytes(StandardCharsets.UTF_8))));
    }

    private static MockServerWebExchange request() {
        return MockServerWebExchange.from(MockServerHttpRequest.get(URI).build());
    }

    private static MockServerWebExchange request(final String language) {
        return MockServerWebExchange.from(MockServerHttpRequest.get(URI).header(HttpHeaders.ACCEPT_LANGUAGE, language).build());
    }

    /**
     * A cache whose first store lands only when its gate is released, modelling an asynchronous backend.
     */
    private static final class AsyncFirstStoreCache implements ICache {

        private final ConcurrentMap<String, byte[]> store = new ConcurrentHashMap<>();

        private final AtomicInteger stores = new AtomicInteger();

        private final List<String> events;

        private final Sinks.One<Void> storeGate;

        private final CountDownLatch storeStarted;

        private final CountDownLatch storeCompleted;

        private AsyncFirstStoreCache(final List<String> events, final Sinks.One<Void> storeGate,
                                     final CountDownLatch storeStarted, final CountDownLatch storeCompleted) {
            this.events = events;
            this.storeGate = storeGate;
            this.storeStarted = storeStarted;
            this.storeCompleted = storeCompleted;
        }

        @Override
        public Mono<Boolean> cacheData(final String key, final byte[] bytes, final long timeoutSeconds) {
            if (stores.incrementAndGet() == 1) {
                storeStarted.countDown();
                return storeGate.asMono().then(Mono.fromCallable(() -> {
                    store.put(key, bytes);
                    events.add("leader-store");
                    storeCompleted.countDown();
                    return Boolean.TRUE;
                }));
            }
            store.put(key, bytes);
            return Mono.just(Boolean.TRUE);
        }

        @Override
        public Mono<Boolean> isExist(final String key) {
            return Mono.fromCallable(() -> store.containsKey(key));
        }

        @Override
        public Mono<byte[]> getData(final String key) {
            return Mono.fromCallable(() -> store.get(key));
        }
    }
}

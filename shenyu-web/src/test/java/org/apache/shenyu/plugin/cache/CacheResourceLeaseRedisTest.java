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

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.config.ShenyuConfig.RuleMatchCache;
import org.apache.shenyu.common.config.ShenyuConfig.SelectorMatchCache;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.infra.redis.RedisConfigProperties;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.base.lifecycle.SharedResourcePool.LifecycleException;
import org.apache.shenyu.plugin.base.lifecycle.SharedResourcePool.Reason;
import org.apache.shenyu.plugin.cache.handler.CachePluginDataHandler;
import org.apache.shenyu.plugin.cache.redis.RedisCache;
import org.apache.shenyu.plugin.cache.utils.CacheUtils;
import org.apache.shenyu.web.controller.LocalPluginController;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.test.web.reactive.server.WebTestClient;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import redis.embedded.RedisExecProvider;
import redis.embedded.RedisServer;
import redis.embedded.exceptions.OsDetectionException;
import redis.embedded.util.OS;

import java.io.IOException;
import java.net.ServerSocket;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.TimeUnit;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assumptions.abort;
import static org.junit.jupiter.api.Assumptions.assumeTrue;

class CacheResourceLeaseRedisTest {

    private static final Duration TIMEOUT = Duration.ofSeconds(12);

    private static final String NAMESPACE = "redis-lease-test";

    private static final String REDIS_BINARY_HINT = "Set -Dshenyu.test.redis-server to a compatible Redis 2.8.19 executable";

    private final RedisExecProvider binaries = RedisExecProvider.defaultProvider();

    private final SelectorData selector = SelectorData.builder().id("lease-selector").namespaceId(NAMESPACE).handle("{}").build();

    private final RuleData rule = RuleData.builder().id("lease-rule").selectorId(selector.getId()).namespaceId(NAMESPACE).handle("{}").build();

    @BeforeEach
    void selectRedisExecutable() throws InterruptedException {
        String executable = System.getProperty("shenyu.test.redis-server");
        if (Objects.isNull(executable)) {
            executable = availableBundledExecutable();
        }
        for (OS os : OS.values()) {
            binaries.override(os, executable);
        }
    }

    private String availableBundledExecutable() throws InterruptedException {
        try {
            String executable = binaries.get().getAbsolutePath();
            Process version = new ProcessBuilder(executable, "--version")
                    .redirectErrorStream(true).redirectOutput(ProcessBuilder.Redirect.DISCARD).start();
            try {
                assumeTrue(version.waitFor(5, TimeUnit.SECONDS) && version.exitValue() == 0, REDIS_BINARY_HINT);
                return executable;
            } finally {
                if (version.isAlive()) {
                    version.destroyForcibly();
                }
            }
        } catch (IOException | OsDetectionException ex) {
            return abort(REDIS_BINARY_HINT + " (" + ex.getMessage() + ")");
        }
    }

    @Test
    void pinsMissesAndDetachedWritesThroughRedisReplacement() throws Exception {
        try (Endpoint first = new Endpoint(binaries); Endpoint second = new Endpoint(binaries); Endpoint third = new Endpoint(binaries);
             CacheResourceLeases leases = new CacheResourceLeases(NAMESPACE, 2, TIMEOUT)) {
            CachePlugin plugin = new CachePlugin(leases);
            CachePluginDataHandler handler = new CachePluginDataHandler(leases);
            handler.handlerRule(rule);
            try {
                verifyReplacement(plugin, handler, first, second, third);
            } finally {
                handler.removeRule(rule);
                handler.removePlugin(first.config());
            }
        }
    }

    private void verifyReplacement(final CachePlugin plugin, final CachePluginDataHandler handler,
                                   final Endpoint first, final Endpoint second, final Endpoint third) throws Exception {
        handler.handlerPlugin(first.config());
        Sinks.One<Void> admitted = Sinks.one();
        Sinks.One<Void> resume = Sinks.one();
        MockServerWebExchange old = exchange();
        CompletableFuture<Void> active = plugin.doExecute(old, request -> {
            admitted.tryEmitEmpty();
            return resume.asMono().then(Mono.defer(() -> write(request, "first")));
        }, selector, rule).toFuture();
        try {
            admitted.asMono().block(TIMEOUT);
            handler.handlerPlugin(second.config());
            // A new request for the same key must not join the pending first-generation fill.
            assertEquals("second", execute(plugin, request -> write(request, "second")));
            assertEquals(Reason.CAPACITY, assertThrows(LifecycleException.class, () -> handler.handlerPlugin(third.config())).reason());
            String key = CacheUtils.responseKey(old, selector.getId(), rule.getId());
            await().atMost(TIMEOUT).untilAsserted(() -> assertEquals("second", second.body(key)));
            assertFalse(Boolean.TRUE.equals(first.probe.isExist(key).block(TIMEOUT)));

            resume.tryEmitEmpty();
            active.get(TIMEOUT.toSeconds(), TimeUnit.SECONDS);
            await().atMost(TIMEOUT).untilAsserted(() -> assertEquals("first", first.body(key)));
            assertEquals("second", execute(plugin, request -> Mono.error(new AssertionError("expected second-generation cache hit"))));
            resubmit(handler, third.config());
            assertEquals("third", execute(plugin, request -> write(request, "third")));
            await().atMost(TIMEOUT).untilAsserted(() -> assertEquals("third", third.body(key)));
            resubmit(handler, second.config());
            assertEquals("second", execute(plugin, request -> Mono.error(new AssertionError("expected cache hit after rollback"))));
        } finally {
            resume.tryEmitEmpty();
            active.cancel(true);
        }
    }

    @Test
    void validatesCredentialsBeforePublishingAndCanReenableAfterRetirement() throws Exception {
        try (Endpoint endpoint = new Endpoint(binaries); CacheResourceLeases leases = new CacheResourceLeases(NAMESPACE, 2, TIMEOUT)) {
            CachePluginDataHandler handler = new CachePluginDataHandler(leases);
            CachePlugin plugin = new CachePlugin(leases);
            CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(handler), event -> { }, new SelectorMatchCache(), new RuleMatchCache());
            handler.handlerRule(rule);
            try {
                PluginData good = endpoint.config();
                assertTrue(subscriber.trySubscribePlugin(good));
                assertEquals("stored", execute(plugin, request -> write(request, "stored")));
                String key = CacheUtils.responseKey(exchange(), selector.getId(), rule.getId());
                await().atMost(TIMEOUT).untilAsserted(() -> assertEquals("stored", endpoint.body(key)));

                PluginData bad = endpoint.config();
                bad.setConfig(bad.getConfig().replace("test-password", "incorrect-password"));
                assertFalse(subscriber.trySubscribePlugin(bad));
                assertSame(good, BaseDataCache.getInstance().obtainPluginData("cache"));
                assertEquals("stored", execute(plugin, request -> Mono.error(new AssertionError("working client displaced"))));

                PluginData disabled = endpoint.config();
                disabled.setEnabled(false);
                subscriber.onSubscribe(disabled);
                assertFalse(leases.isActive());
                await().atMost(TIMEOUT).until(() -> subscriber.trySubscribePlugin(good));
                assertEquals("stored", execute(plugin, request -> Mono.error(new AssertionError("expected Redis cache hit"))));
                subscriber.unSubscribe(good);
                assertFalse(leases.isActive());
                assertNull(BaseDataCache.getInstance().obtainPluginData("cache"));
            } finally {
                handler.removeRule(rule);
                subscriber.unSubscribe(endpoint.config());
            }
        }
    }

    @Test
    void localManagementPublishesValidatedRedisAndRejectsBadCredentials() throws Exception {
        try (Endpoint endpoint = new Endpoint(binaries); CacheResourceLeases leases = new CacheResourceLeases(NAMESPACE, 2, TIMEOUT)) {
            CachePluginDataHandler handler = new CachePluginDataHandler(leases);
            CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(handler), event -> { }, new SelectorMatchCache(), new RuleMatchCache());
            ShenyuConfig config = new ShenyuConfig();
            config.setNamespace(NAMESPACE);
            WebTestClient client = WebTestClient.bindToController(new LocalPluginController(subscriber, null, config))
                    .configureClient().responseTimeout(TIMEOUT).build();
            String savePath = "/shenyu/plugin/saveOrUpdate";
            PluginData good = endpoint.config();
            CachePlugin plugin = new CachePlugin(leases);
            handler.handlerRule(rule);
            try {
                client.post().uri(savePath).bodyValue(good).exchange().expectStatus().isOk().expectBody(String.class).isEqualTo(Constants.SUCCESS);
                assertTrue(leases.isActive(), "a successful local update must publish the Redis lease");
                assertEquals("local", execute(plugin, request -> write(request, "local")));
                String key = CacheUtils.responseKey(exchange(), selector.getId(), rule.getId());
                await().atMost(TIMEOUT).untilAsserted(() -> assertEquals("local", endpoint.body(key)));

                PluginData bad = endpoint.config();
                bad.setConfig(bad.getConfig().replace("test-password", "incorrect-password"));
                client.post().uri(savePath).bodyValue(bad).exchange().expectStatus().is5xxServerError();
                assertEquals(good.getConfig(), BaseDataCache.getInstance().obtainPluginData("cache").getConfig());
                assertEquals("local", execute(plugin, request -> Mono.error(new AssertionError("expected the previous Redis cache hit"))));
            } finally {
                handler.removeRule(rule);
                subscriber.unSubscribe(good);
            }
        }
    }

    private void resubmit(final CachePluginDataHandler handler, final PluginData data) {
        await().atMost(TIMEOUT).ignoreExceptionsMatching(failure -> failure instanceof LifecycleException lifecycle
                && (lifecycle.reason() == Reason.CAPACITY || lifecycle.reason() == Reason.BUSY)).until(() -> {
                    handler.handlerPlugin(data);
                    return true;
                });
    }

    private String execute(final CachePlugin plugin, final ShenyuPluginChain chain) {
        MockServerWebExchange exchange = exchange();
        plugin.doExecute(exchange, chain, selector, rule).block(TIMEOUT);
        return exchange.getResponse().getBodyAsString().block(TIMEOUT);
    }

    private MockServerWebExchange exchange() {
        return MockServerWebExchange.from(MockServerHttpRequest.get("/lease-test"));
    }

    private Mono<Void> write(final ServerWebExchange exchange, final String value) {
        exchange.getResponse().setStatusCode(HttpStatus.OK);
        return exchange.getResponse().writeWith(Mono.just(exchange.getResponse().bufferFactory().wrap(value.getBytes(StandardCharsets.UTF_8))));
    }

    private static final class Endpoint implements AutoCloseable {

        private final int port;

        private final RedisServer server;

        private final RedisCache probe;

        private Endpoint(final RedisExecProvider binaries) throws IOException {
            try (ServerSocket socket = new ServerSocket(0)) {
                port = socket.getLocalPort();
            }
            server = RedisServer.builder().redisExecProvider(binaries).port(port).setting("bind 127.0.0.1").setting("save \"\"")
                    .setting("requirepass test-password").setting("maxmemory 32m").build();
            server.start();
            RedisConfigProperties redis = new RedisConfigProperties();
            redis.setUrl("127.0.0.1:" + port);
            redis.setPassword("test-password");
            probe = new RedisCache(redis);
        }

        private PluginData config() {
            String json = """
                    {"cacheType":"redis","url":"127.0.0.1:%d","password":"test-password","singleFlightEnabled":true,
                     "resourceLease":{"securityScope":"team","credentialVersion":"v1"}}
                    """.formatted(port);
            return PluginData.builder().id("lease-cache").name("cache").enabled(true).namespaceId(NAMESPACE).config(json).build();
        }

        private String body(final String key) {
            byte[] packet = probe.getData(key).block(TIMEOUT);
            if (Objects.isNull(packet)) {
                return null;
            }
            return new String(CachedResponse.decode(packet).orElseThrow().getBody(), StandardCharsets.UTF_8);
        }

        @Override
        public void close() {
            try {
                probe.closeManaged();
            } finally {
                server.stop();
            }
        }
    }
}

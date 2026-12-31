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

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import io.netty.buffer.PooledByteBufAllocator;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.impl.CacheRuleHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.Singleton;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.cache.config.CacheConfig;
import org.apache.shenyu.plugin.cache.handler.CachePluginDataHandler;
import org.apache.shenyu.plugin.cache.memory.MemoryCache;
import org.apache.shenyu.plugin.cache.utils.CacheUtils;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.slf4j.LoggerFactory;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.core.io.buffer.NettyDataBuffer;
import org.springframework.core.io.buffer.NettyDataBufferFactory;
import org.springframework.http.MediaType;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.CoreSubscriber;
import reactor.core.Scannable;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Operators;
import reactor.core.scheduler.Schedulers;
import reactor.test.StepVerifier;
import reactor.util.context.Context;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.atomic.AtomicReference;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * CachePluginTest.
 */
public class CachePluginTest {

    @Test
    public void cacheUtilsTest() {
        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost").build());
        Assertions.assertDoesNotThrow(() -> CacheUtils.dataKey(exchange));
        Assertions.assertDoesNotThrow(() -> CacheUtils.contentTypeKey(exchange));
    }

    @Test
    public void getOrderTest() {
        final CachePlugin cachePlugin = new CachePlugin();
        Assertions.assertEquals(cachePlugin.getOrder(), PluginEnum.CACHE.getCode());
    }

    @Test
    public void namedTest() {
        final CachePlugin cachePlugin = new CachePlugin();
        Assertions.assertEquals(cachePlugin.named(), PluginEnum.CACHE.getName());
    }

    @ParameterizedTest
    @CsvSource({"1, false", "2, false", "1, true"})
    public void testCacheMissReleasesJoinedBufferOnce(final int chunks, final boolean retainExtraReference) {
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(context);
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/buffer-release").build());
        exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
        MemoryCache memoryCache = new MemoryCache();
        NettyDataBufferFactory factory = new NettyDataBufferFactory(PooledByteBufAllocator.DEFAULT);
        NettyDataBuffer[] buffers = new NettyDataBuffer[chunks];
        for (int i = 0; i < chunks; i++) {
            String content = chunks == 1 ? "body" : (i == 0 ? "bo" : "dy");
            buffers[i] = factory.allocateBuffer();
            buffers[i].write(content.getBytes(StandardCharsets.UTF_8));
            if (retainExtraReference) {
                buffers[i].retain();
            }
        }
        try (MockedStatic<CacheUtils> cacheUtils = Mockito.mockStatic(CacheUtils.class, Mockito.CALLS_REAL_METHODS)) {
            cacheUtils.when(CacheUtils::getCache).thenReturn(memoryCache);
            CachePlugin.CacheHttpResponse response = new CachePlugin.CacheHttpResponse(exchange, new CacheRuleHandle(), "buffer-release", CacheUtils.responseKey(exchange, "buffer-release", null));
            StepVerifier.create(response.writeWith(chunks == 1 ? Mono.just(buffers[0]) : Flux.fromArray(buffers))).verifyComplete();

            for (NettyDataBuffer buffer : buffers) {
                Assertions.assertEquals(retainExtraReference ? 1 : 0, buffer.getNativeBuffer().refCnt());
            }
            Assertions.assertEquals("body", exchange.getResponse().getBodyAsString().block());
            Assertions.assertEquals(4L, exchange.getResponse().getHeaders().getContentLength());
            Assertions.assertArrayEquals("body".getBytes(StandardCharsets.UTF_8),
                    CachedResponse.decode(memoryCache.getData(CacheUtils.responseKey(exchange, "buffer-release", null)).block()).orElseThrow().getBody());
        } finally {
            for (NettyDataBuffer buffer : buffers) {
                if (buffer.getNativeBuffer().refCnt() > 0) {
                    buffer.getNativeBuffer().release(buffer.getNativeBuffer().refCnt());
                }
            }
            memoryCache.close();
        }
    }

    @Test
    public void pluginTest() {
        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost").build());
        final CachePlugin cachePlugin = new CachePlugin();
        final ShenyuPluginChain shenyuPluginChain = mock(ShenyuPluginChain.class);
        final RuleData ruleData = new RuleData();
        CachePluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(ruleData), new CacheRuleHandle());
        Mockito.when(shenyuPluginChain.execute(any())).thenReturn(Mono.empty());
        SelectorData selectorData = mock(SelectorData.class);
        final Mono<Void> result = cachePlugin.doExecute(exchange, shenyuPluginChain, selectorData, ruleData);
        StepVerifier.create(result).expectSubscription().verifyComplete();
        final MemoryCache memoryCache = new MemoryCache();
        Singleton.INST.single(ICache.class, memoryCache);
        final Mono<Void> result2 = cachePlugin.doExecute(exchange, shenyuPluginChain, selectorData, ruleData);
        StepVerifier.create(result2).expectSubscription().verifyComplete();

        memoryCache.cacheData(CacheUtils.responseKey(exchange, ruleData.getSelectorId(), ruleData.getId()),
                CachedResponse.capture(exchange.getRequest(), exchange.getResponse(), MediaType.APPLICATION_JSON_VALUE.getBytes(StandardCharsets.UTF_8)).orElseThrow().encode(),
                60L).subscribeOn(Schedulers.boundedElastic()).subscribe();
        final Mono<Void> result3 = cachePlugin.doExecute(exchange, shenyuPluginChain, selectorData, ruleData);
        StepVerifier.create(result3).expectSubscription().verifyComplete();
    }

    @ParameterizedTest
    @ValueSource(strings = {"throws", "fails", "hangs", "late"})
    public void testUnavailableCacheBackendDoesNotFailTheRequest(final String behavior) {
        final ICache unavailable = mock(ICache.class);
        when(unavailable.getData(any())).thenAnswer(invocation -> switch (behavior) {
            case "throws" -> throw new IllegalStateException("backend is down");
            case "fails" -> Mono.error(new IllegalStateException("backend is down"));
            case "late" -> Mono.delay(Duration.ofSeconds(4)).thenReturn(cachedPacket());
            default -> Mono.never();
        });
        Assertions.assertEquals("fresh", servedBody(new CachePlugin(), unavailable, null));
        // the client may keep what it cannot write, a missing entry is stored by the next request that can read
        verify(unavailable, never()).cacheData(any(), any(), anyLong());
    }

    @Test
    public void testAnAbandonedReadDoesNotKeepTheExchange() {
        final AtomicReference<CoreSubscriber<? super byte[]>> queued = new AtomicReference<>();
        final ICache disconnected = mock(ICache.class);
        when(disconnected.getData(any())).thenReturn(new Mono<>() {
            @Override
            public void subscribe(final CoreSubscriber<? super byte[]> actual) {
                queued.set(actual);
                actual.onSubscribe(Operators.emptySubscription());
            }
        });
        Assertions.assertEquals("fresh", servedBody(new CachePlugin(), disconnected, null));
        Assertions.assertTrue(queued.get().currentContext().isEmpty());
        // only the operator that let go of the request is left
        Assertions.assertEquals(1, Scannable.from(queued.get()).actuals().count());
    }

    @Test
    public void testAMissIsStored() {
        final ICache reachable = mock(ICache.class);
        when(reachable.getData(any())).thenReturn(Mono.empty());
        Assertions.assertEquals("fresh", servedBody(new CachePlugin(), reachable, null));
        verify(reachable).cacheData(any(), any(), anyLong());
    }

    @ParameterizedTest
    @CsvSource({"3000, 2000, cached", "5000, 4000, cached", "500, 1000, fresh"})
    public void testReadTimeoutDecidesHowLongTheRequestWaits(final int readTimeoutMillis, final long answerMillis, final String expected) {
        final CacheConfig config = new CacheConfig();
        config.setReadTimeoutMillis(readTimeoutMillis);
        final ICache slow = mock(ICache.class);
        when(slow.getData(any())).thenAnswer(invocation -> Mono.delay(Duration.ofMillis(answerMillis)).thenReturn(cachedPacket()));
        Assertions.assertEquals(expected, servedBody(new CachePlugin(), slow, config));
    }

    @Test
    public void testRepeatedReadFailuresWarnOncePerSelector() {
        final CacheConfig config = new CacheConfig();
        config.setReadTimeoutMillis(1500);
        final ICache unavailable = mock(ICache.class);
        when(unavailable.getData(any())).thenReturn(Mono.never());
        final CachePlugin plugin = new CachePlugin();
        final Logger logger = (Logger) LoggerFactory.getLogger(CachePlugin.class);
        final ListAppender<ILoggingEvent> appender = new ListAppender<>();
        appender.start();
        logger.addAppender(appender);
        try {
            for (int i = 0; i < 3; i++) {
                Assertions.assertEquals("fresh", servedBody(plugin, unavailable, config, "first-selector"));
                Assertions.assertEquals("fresh", servedBody(plugin, unavailable, config, "second-selector"));
            }
        } finally {
            logger.detachAppender(appender);
        }
        final List<String> warnings = appender.list.stream().filter(event -> event.getLevel() == Level.WARN).map(ILoggingEvent::getFormattedMessage).toList();
        Assertions.assertEquals(2, warnings.size());
        Assertions.assertTrue(warnings.get(0).contains("first-selector (readTimeoutMillis=1500)"), warnings.get(0));
        Assertions.assertTrue(warnings.get(1).contains("second-selector (readTimeoutMillis=1500)"), warnings.get(1));
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testAnOldReadWarningIsNotKept() {
        final ICache unavailable = mock(ICache.class);
        when(unavailable.getData(any())).thenReturn(Mono.error(new IllegalStateException("cache is down")));
        final CachePlugin plugin = new CachePlugin();
        final Map<String, Long> warnings = (Map<String, Long>) ReflectionTestUtils.getField(plugin, "lastReadWarnings");
        servedBody(plugin, unavailable, new CacheConfig(), "deleted-selector");
        servedBody(plugin, unavailable, new CacheConfig(), "first-selector");
        Assertions.assertEquals(Set.of("deleted-selector", "first-selector"), warnings.keySet());

        warnings.computeIfPresent("deleted-selector", (id, last) -> last - Duration.ofMinutes(1).toNanos());
        servedBody(plugin, unavailable, new CacheConfig(), "second-selector");

        Assertions.assertEquals(Set.of("first-selector", "second-selector"), warnings.keySet());
    }

    private static byte[] cachedPacket() {
        final MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/cache-backend").build());
        return CachedResponse.capture(exchange.getRequest(), exchange.getResponse(), "cached".getBytes(StandardCharsets.UTF_8)).orElseThrow().encode();
    }

    private static String servedBody(final CachePlugin plugin, final ICache cache, final CacheConfig config) {
        return servedBody(plugin, cache, config, "cache-backend-selector");
    }

    private static String servedBody(final CachePlugin plugin, final ICache cache, final CacheConfig config, final String selectorId) {
        when(cache.cacheData(any(), any(), anyLong())).thenReturn(Mono.just(true));
        final MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/cache-backend").build());
        final RuleData ruleData = new RuleData();
        ruleData.setSelectorId(selectorId);
        ruleData.setId("cache-backend-rule");
        final String key = CacheKeyUtils.INST.getKey(ruleData);
        final SelectorData selectorData = new SelectorData();
        selectorData.setId(selectorId);
        final ShenyuPluginChain chain = downstream -> downstream.getResponse().writeWith(Mono.just(
                downstream.getResponse().bufferFactory().wrap("fresh".getBytes(StandardCharsets.UTF_8))));
        final CacheConfig previous = Singleton.INST.get(CacheConfig.class);
        CachePluginDataHandler.CACHED_HANDLE.get().cachedHandle(key, new CacheRuleHandle());
        try (MockedStatic<CacheUtils> cacheUtils = Mockito.mockStatic(CacheUtils.class, Mockito.CALLS_REAL_METHODS)) {
            cacheUtils.when(CacheUtils::getCache).thenReturn(cache);
            publish(config);
            StepVerifier.withVirtualTime(() -> plugin.doExecute(exchange, chain, selectorData, ruleData).contextWrite(Context.of(ServerWebExchange.class, exchange)))
                    .thenAwait(Duration.ofSeconds(10))
                    .expectComplete()
                    .verify(Duration.ofSeconds(10));
        } finally {
            publish(previous);
            CachePluginDataHandler.CACHED_HANDLE.get().removeHandle(key);
        }
        return exchange.getResponse().getBodyAsString().block();
    }

    private static void publish(final CacheConfig config) {
        if (Objects.isNull(config)) {
            Singleton.INST.remove(CacheConfig.class);
        } else {
            Singleton.INST.single(CacheConfig.class, config);
        }
    }

    @Test
    public void testDoExecuteSkipsCacheWhenRuleHandleIsNull() {
        final ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(context);
        final MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/cache-null-handle-path").build());
        final MemoryCache memoryCache = new MemoryCache();
        Singleton.INST.single(ICache.class, memoryCache);
        final RuleData ruleData = new RuleData();
        ruleData.setSelectorId("cache-null-handle-selector");
        ruleData.setId("cache-null-handle-rule");
        final String key = CacheKeyUtils.INST.getKey(ruleData);
        try {
            CachePluginDataHandler.CACHED_HANDLE.get().removeHandle(key);
            final SelectorData selectorData = new SelectorData();
            selectorData.setId("cache-null-handle-selector");
            final ShenyuPluginChain chain = mock(ShenyuPluginChain.class);
            when(chain.execute(any())).thenAnswer(invocation -> {
                final ServerWebExchange downstream = invocation.getArgument(0);
                downstream.getResponse().getHeaders().setContentType(MediaType.TEXT_PLAIN);
                return downstream.getResponse().writeWith(Mono.just(
                        downstream.getResponse().bufferFactory().wrap("body".getBytes(StandardCharsets.UTF_8))));
            });
            final Mono<Void> result = new CachePlugin().doExecute(exchange, chain, selectorData, ruleData);
            StepVerifier.create(result).verifyComplete();
            Assertions.assertEquals("body", exchange.getResponse().getBodyAsString().block());
            Assertions.assertNull(memoryCache.getData(CacheUtils.responseKey(exchange, ruleData.getSelectorId(), ruleData.getId())).block());
        } finally {
            CachePluginDataHandler.CACHED_HANDLE.get().removeHandle(key);
            memoryCache.close();
        }
    }

    @Test
    public void testDoExecuteCachesResponseWhenRuleHandleIsPresent() {
        final ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(context);
        final MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/cache-with-handle-path").build());
        final MemoryCache memoryCache = new MemoryCache();
        Singleton.INST.single(ICache.class, memoryCache);
        final RuleData ruleData = new RuleData();
        ruleData.setSelectorId("cache-with-handle-selector");
        ruleData.setId("cache-with-handle-rule");
        final String key = CacheKeyUtils.INST.getKey(ruleData);
        try {
            CachePluginDataHandler.CACHED_HANDLE.get().cachedHandle(key, new CacheRuleHandle());
            final SelectorData selectorData = new SelectorData();
            selectorData.setId("cache-with-handle-selector");
            final ShenyuPluginChain chain = mock(ShenyuPluginChain.class);
            when(chain.execute(any())).thenAnswer(invocation -> {
                final ServerWebExchange downstream = invocation.getArgument(0);
                downstream.getResponse().getHeaders().setContentType(MediaType.TEXT_PLAIN);
                return downstream.getResponse().writeWith(Mono.just(
                        downstream.getResponse().bufferFactory().wrap("body".getBytes(StandardCharsets.UTF_8))));
            });
            final Mono<Void> result = new CachePlugin().doExecute(exchange, chain, selectorData, ruleData);
            StepVerifier.create(result).verifyComplete();
            Assertions.assertEquals("body", exchange.getResponse().getBodyAsString().block());
            Assertions.assertArrayEquals("body".getBytes(StandardCharsets.UTF_8),
                    CachedResponse.decode(memoryCache.getData(CacheUtils.responseKey(exchange, ruleData.getSelectorId(), ruleData.getId())).block()).orElseThrow().getBody());
        } finally {
            CachePluginDataHandler.CACHED_HANDLE.get().removeHandle(key);
            memoryCache.close();
        }
    }

}

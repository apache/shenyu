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

import io.netty.buffer.PooledByteBufAllocator;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.impl.DivideRuleHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.HttpRetryBackoffSpecEnum;
import org.apache.shenyu.common.enums.RetryEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.UpstreamCheckUtils;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.LoadBalanceData;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.loadbalancer.factory.LoadBalancerFactory;
import org.apache.shenyu.loadbalancer.spi.AdaptiveLoadBalancer;
import org.apache.shenyu.loadbalancer.spi.AdaptiveOutcome;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.DefaultShenyuEntity;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.cache.DivideEligibilityEvidence;
import org.apache.shenyu.plugin.base.circuitbreaker.LocalPoolRejectionException;
import org.apache.shenyu.plugin.base.circuitbreaker.ShenyuLocalRejectException;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.base.utils.LoadbalancerUtils;
import org.apache.shenyu.plugin.divide.canary.DefaultCanaryDecisionService;
import org.apache.shenyu.plugin.divide.handler.DividePluginDataHandler;
import org.apache.shenyu.plugin.divide.handler.DivideUpstreamDataHandler;
import org.apache.shenyu.plugin.httpclient.DefaultRetryStrategy;
import org.apache.shenyu.plugin.httpclient.NettyHttpClientPlugin;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.Answers;
import org.mockito.MockedStatic;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.core.io.buffer.NettyDataBuffer;
import org.springframework.core.io.buffer.NettyDataBufferFactory;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ResponseStatusException;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Flux;
import reactor.core.publisher.FluxSink;
import reactor.core.publisher.Mono;
import reactor.netty.http.client.HttpClient;
import reactor.netty.http.client.HttpClientResponse;
import reactor.test.StepVerifier;

import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.net.InetSocketAddress;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * The type divide plugin test.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class DividePluginTest {

    private RuleData ruleData;

    private ShenyuPluginChain chain;

    private DividePlugin dividePlugin;

    private SelectorData selectorData;

    private DiscoverySyncData discoverySyncData;

    private DivideUpstreamDataHandler divideUpstreamDataHandler;

    private ServerWebExchange exchange;

    private ServerWebExchange postExchange;

    private List<DiscoveryUpstreamData> divideUpstreamList;

    private MockedStatic<UpstreamCheckUtils> mockCheckUtils;

    @BeforeEach
    public void setup() {
        this.ruleData = mock(RuleData.class);
        this.chain = mock(ShenyuPluginChain.class);
        this.selectorData = mock(SelectorData.class);
        this.divideUpstreamList = Stream.of(3)
                .map(weight -> DiscoveryUpstreamData.builder()
                        .url("mock-" + weight)
                        .build())
                .collect(Collectors.toList());
        this.discoverySyncData = mock(DiscoverySyncData.class);

        this.exchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost")
                .remoteAddress(new InetSocketAddress(8090))
                .header("test", "test")
                .header("Content-Length", "50")
                .build());
        this.postExchange = MockServerWebExchange.from(MockServerHttpRequest.post("localhost?param=1")
                .remoteAddress(new InetSocketAddress(8090))
                .build());
        this.dividePlugin = new DividePlugin();

        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        SpringBeanUtils.getInstance().setApplicationContext(context);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());

        // mock static
        mockCheckUtils = mockStatic(UpstreamCheckUtils.class);
        mockCheckUtils.when(() -> UpstreamCheckUtils.checkUrl(anyString(), anyInt())).thenReturn(true);
        initMockInfo();
    }

    @AfterEach
    public void tearDown() {
        mockCheckUtils.close();
    }

    @Test
    void returnsRuleNotFoundWhenRuleIsRemovedBeforeSubscription() {
        RuleData rule = RuleData.builder().pluginName(dividePlugin.named()).selectorId(selectorData.getId()).id("removed").handle("{}").build();
        DividePluginDataHandler handler = new DividePluginDataHandler();
        handler.handlerRule(rule);
        assertNotNull(DividePluginDataHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(rule)));
        MockServerWebExchange request = MockServerWebExchange.from(MockServerHttpRequest.get("/removed"));
        Mono<Void> result = dividePlugin.doExecute(request, chain, selectorData, rule);
        handler.removeRule(rule);

        StepVerifier.create(result).verifyComplete();
        DefaultShenyuEntity response = GsonUtils.getGson().fromJson(request.getResponse().getBodyAsString().block(), DefaultShenyuEntity.class);
        assertEquals(ShenyuResultEnum.RULE_NOT_FOUND.getCode(), response.getCode());
        verify(chain, never()).execute(any());
    }

    /**
     * Divide plugin doExecute.
     */
    @Test
    public void doExecuteTest() {
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        Mono<Void> result = dividePlugin.doExecute(exchange, chain, selectorData, ruleData);
        StepVerifier.create(result).expectSubscription().verifyComplete();
        DivideRuleHandle divideRuleHandle = DividePluginDataHandler.CACHED_HANDLE.get()
                .obtainHandle(CacheKeyUtils.INST.getKey(ruleData));
        divideRuleHandle.setHeaderMaxSize(1);
        // hit `ruleHandle.getHeaderMaxSize() > 0`
        dividePlugin.doExecute(freshExchange(), chain, selectorData, ruleData).block();
        divideRuleHandle.setHeaderMaxSize(1);
        // hit `ruleHandle.getRequestMaxSize() > 0`
        divideRuleHandle.setHeaderMaxSize(0);
        divideRuleHandle.setRequestMaxSize(1);
        dividePlugin.doExecute(freshExchange(), chain, selectorData, ruleData).block();
        // hit `CollectionUtils.isEmpty(upstreamList)`
        divideRuleHandle.setRequestMaxSize(0);
        UpstreamCacheManager.getInstance().removeByKey(selectorData.getId());
        when(selectorData.getHandle()).thenReturn(null);
        dividePlugin.doExecute(freshExchange(), chain, selectorData, ruleData).block();
        // hit `Objects.isNull(upstream)`
        MockedStatic<LoadBalancerFactory> loadBalancerFactoryMockedStatic = mockStatic(LoadBalancerFactory.class);
        loadBalancerFactoryMockedStatic.when(() -> LoadBalancerFactory.selector(any(), any(), any()))
                .thenReturn(null);
        dividePlugin.doExecute(freshExchange(), chain, selectorData, ruleData).block();
        loadBalancerFactoryMockedStatic.close();
        // hit `Objects.requireNonNull(shenyuContext)`
        exchange.getAttributes().remove(Constants.CONTEXT);
        assertThrows(NullPointerException.class, () -> dividePlugin.doExecute(exchange, chain, selectorData, ruleData).block());
    }

    @Test
    public void testStreamIdleTimeoutSnapshotSurvivesRuleUpdateAndRemoval() {
        DividePluginDataHandler handler = new DividePluginDataHandler();
        when(ruleData.getHandle()).thenReturn("{\"streamIdleTimeout\":10000}");
        handler.handlerRule(ruleData);
        UpstreamCacheManager.getInstance().submit(selectorData.getId(), List.of(Upstream.builder().url("127.0.0.1:18080").healthCheckEnabled(false).build()));
        Disposable active = dividePlugin.doExecute(exchange, current -> Mono.never(), selectorData, ruleData).subscribe();
        try {
            assertFalse(active.isDisposed());
            assertEquals(10000L, exchange.<Long>getAttribute(Constants.STREAM_IDLE_TIMEOUT));
            when(ruleData.getHandle()).thenReturn("{\"streamIdleTimeout\":1}");
            handler.handlerRule(ruleData);
            dividePlugin.doExecute(postExchange, chain, selectorData, ruleData).block();
            assertEquals(1L, postExchange.<Long>getAttribute(Constants.STREAM_IDLE_TIMEOUT));
            when(ruleData.getHandle()).thenReturn("{}");
            handler.handlerRule(ruleData);
            dividePlugin.doExecute(postExchange, chain, selectorData, ruleData).block();
            assertNull(postExchange.getAttribute(Constants.STREAM_IDLE_TIMEOUT));
            assertEquals(10000L, exchange.<Long>getAttribute(Constants.STREAM_IDLE_TIMEOUT));
            assertFalse(active.isDisposed());
        } finally {
            active.dispose();
            UpstreamCacheManager.getInstance().removeByKey(selectorData.getId());
        }
    }

    /**
     * Divide plugin post doExecute.
     */
    @Test
    public void doPostExecuteTest() {
        when(chain.execute(postExchange)).thenReturn(Mono.empty());
        Mono<Void> result = dividePlugin.doExecute(postExchange, chain, selectorData, ruleData);
        StepVerifier.create(result).expectSubscription().verifyComplete();
    }

    @Test
    void forwardsAndRecordsAnUpstreamFailureWithTheConfiguredBreaker() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, UpstreamCircuitBreaker.DEFAULT_HALF_OPEN_WAIT_MILLIS);
        DividePlugin configured = new DividePlugin(new DefaultCanaryDecisionService(), breaker);
        Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId(selectorData.getId()).get(0);
        IllegalStateException failure = new IllegalStateException("upstream failed");
        when(chain.execute(exchange)).thenAnswer(invocation -> {
            assertSame(breaker, exchange.getAttribute(UpstreamCircuitBreaker.ATTRIBUTE));
            return Mono.error(failure);
        });

        StepVerifier.create(configured.doExecute(exchange, chain, selectorData, ruleData)).expectErrorMatches(error -> error == failure).verify();

        assertTrue(breaker.isBlocking(UpstreamCircuitBreaker.buildKey(selectorData.getId(), upstream)));
    }

    @Test
    public void removedSelectorsShouldReleaseTheirBreakerStates() throws Exception {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, 60_000);
        DivideEligibilityEvidence evidence = new DivideEligibilityEvidence("test", breaker);
        DividePluginDataHandler dataHandler = new DividePluginDataHandler(evidence);
        DividePlugin configured = new DividePlugin(new DefaultCanaryDecisionService(), breaker);
        List<String> breakerKeys = new ArrayList<>();
        Field stateField = UpstreamCircuitBreaker.class.getDeclaredField("breakers");
        stateField.setAccessible(true);
        Map<?, ?> states = (Map<?, ?>) stateField.get(breaker);
        try {
            for (int index = 0; index < 32; index++) {
                String selectorId = "breaker-scan-" + index;
                Upstream upstream = Upstream.builder()
                        .protocol("http://").url("127.0.0.1:8700").status(true).weight(50).healthCheckEnabled(false).build();
                UpstreamCacheManager.getInstance().submit(selectorId, List.of(upstream));
                assertFalse(UpstreamCacheManager.getInstance().findUpstreamListBySelectorId(selectorId).isEmpty());
                String breakerKey = UpstreamCircuitBreaker.buildKey(selectorId, upstream);
                breakerKeys.add(breakerKey);
                when(selectorData.getId()).thenReturn(selectorId);
                IllegalStateException failure = new IllegalStateException("simulated upstream failure");
                StepVerifier.create(configured.doExecute(freshExchange(), current -> Mono.error(failure), selectorData, ruleData))
                        .expectErrorMatches(error -> error == failure).verify();
                assertTrue(breaker.isBlocking(breakerKey));

                dataHandler.removeSelector(selectorData);

                assertNull(UpstreamCacheManager.getInstance().findUpstreamListBySelectorId(selectorId));
            }
            long retainedOpen = breakerKeys.stream().filter(breaker::isBlocking).count();
            assertEquals(0, states.size());
            assertEquals(0, retainedOpen);
        } finally {
            breakerKeys.forEach(breaker::reset);
            when(selectorData.getId()).thenReturn("mock");
        }
    }


    /**
     * requestMaxSize must also be enforced for chunked / unknown-length bodies.
     */
    @Test
    public void doExecuteRejectsChunkedBodyExceedingRequestMaxSize() {
        final DivideRuleHandle handle = new DivideRuleHandle();
        handle.setRequestMaxSize(1);
        when(ruleData.getHandle()).thenReturn(GsonUtils.getGson().toJson(handle));
        DividePluginDataHandler dividePluginDataHandler = new DividePluginDataHandler();
        dividePluginDataHandler.handlerRule(ruleData);
        divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);

        final MockServerWebExchange chunked = MockServerWebExchange.from(MockServerHttpRequest.post("localhost")
                .header("Transfer-Encoding", "chunked")
                .body("ab"));
        chunked.getAttributes().put(Constants.CONTEXT, exchange.getAttribute(Constants.CONTEXT));
        when(chain.execute(any())).thenAnswer(invocation -> {
            final ServerWebExchange downstream = invocation.getArgument(0);
            return downstream.getRequest().getBody().then();
        });

        Mono<Void> result = dividePlugin.doExecute(chunked, chain, selectorData, ruleData);
        StepVerifier.create(result)
                .expectSubscription()
                .verifyErrorSatisfies(error -> {
                    assertInstanceOf(ResponseStatusException.class, error);
                    assertEquals(HttpStatus.PAYLOAD_TOO_LARGE, ((ResponseStatusException) error).getStatusCode());
                });
    }

    @Test
    public void doExecuteReleasesPooledOverflowBufferOnFirstChunk() {
        configureChunkedLimit(1);
        final NettyDataBuffer overflow = pooled("ab");
        final MockServerWebExchange chunked = chunkedExchange(Flux.just(overflow));
        when(chain.execute(any())).thenAnswer(invocation -> {
            final ServerWebExchange downstream = invocation.getArgument(0);
            return downstream.getRequest().getBody().doOnNext(DataBufferUtils::release).then();
        });

        StepVerifier.create(dividePlugin.doExecute(chunked, chain, selectorData, ruleData))
                .expectSubscription()
                .verifyErrorSatisfies(error -> {
                    assertInstanceOf(ResponseStatusException.class, error);
                    assertEquals(HttpStatus.PAYLOAD_TOO_LARGE, ((ResponseStatusException) error).getStatusCode());
                });
        assertEquals(0, overflow.getNativeBuffer().refCnt());
    }

    @Test
    public void doExecuteReleasesPooledOverflowBufferOnLaterChunk() {
        configureChunkedLimit(3);
        final NettyDataBuffer accepted = pooled("ab");
        final NettyDataBuffer overflow = pooled("cd");
        final NettyDataBuffer queued = pooled("ef");
        final MockServerWebExchange chunked = chunkedExchange(Flux.create(sink -> {
            sink.next(accepted);
            sink.next(overflow);
            sink.next(queued);
            sink.complete();
        }, FluxSink.OverflowStrategy.BUFFER));
        when(chain.execute(any())).thenAnswer(invocation -> {
            final ServerWebExchange downstream = invocation.getArgument(0);
            return downstream.getRequest().getBody().doOnNext(DataBufferUtils::release).then();
        });

        StepVerifier.create(dividePlugin.doExecute(chunked, chain, selectorData, ruleData))
                .expectSubscription()
                .verifyErrorSatisfies(error -> {
                    assertInstanceOf(ResponseStatusException.class, error);
                    assertEquals(HttpStatus.PAYLOAD_TOO_LARGE, ((ResponseStatusException) error).getStatusCode());
                });
        assertEquals(0, accepted.getNativeBuffer().refCnt());
        assertEquals(0, overflow.getNativeBuffer().refCnt());
        assertEquals(0, queued.getNativeBuffer().refCnt());
    }

    @Test
    public void doExecuteReleasesQueuedPooledBuffersOnCancellation() {
        configureChunkedLimit(10);
        final NettyDataBuffer first = pooled("a");
        final NettyDataBuffer second = pooled("b");
        final NettyDataBuffer third = pooled("c");
        final MockServerWebExchange chunked = chunkedExchange(Flux.create(sink -> {
            sink.next(first);
            sink.next(second);
            sink.next(third);
            sink.complete();
        }, FluxSink.OverflowStrategy.BUFFER));
        when(chain.execute(any())).thenAnswer(invocation -> {
            final ServerWebExchange downstream = invocation.getArgument(0);
            return downstream.getRequest().getBody().doOnNext(DataBufferUtils::release).take(1).then();
        });

        StepVerifier.create(dividePlugin.doExecute(chunked, chain, selectorData, ruleData))
                .expectSubscription()
                .verifyComplete();
        final String refs = "refs=" + first.getNativeBuffer().refCnt() + "/"
                + second.getNativeBuffer().refCnt() + "/" + third.getNativeBuffer().refCnt();
        assertEquals(0, first.getNativeBuffer().refCnt(), refs);
        assertEquals(0, second.getNativeBuffer().refCnt(), refs);
        assertEquals(0, third.getNativeBuffer().refCnt(), refs);
    }

    @Test
    public void doExecuteForwardsPooledChunksWithoutReleasingThemTwice() {
        configureChunkedLimit(10);
        final NettyDataBuffer first = pooled("ab");
        final NettyDataBuffer second = pooled("cd");
        final MockServerWebExchange chunked = chunkedExchange(Flux.just(first, second));
        when(chain.execute(any())).thenAnswer(invocation -> {
            final ServerWebExchange downstream = invocation.getArgument(0);
            return downstream.getRequest().getBody().doOnNext(DataBufferUtils::release).then();
        });

        StepVerifier.create(dividePlugin.doExecute(chunked, chain, selectorData, ruleData))
                .expectSubscription()
                .verifyComplete();
        assertEquals(0, first.getNativeBuffer().refCnt());
        assertEquals(0, second.getNativeBuffer().refCnt());
    }

    private void configureChunkedLimit(final int maxSize) {
        final DivideRuleHandle handle = new DivideRuleHandle();
        handle.setRequestMaxSize(maxSize);
        when(ruleData.getHandle()).thenReturn(GsonUtils.getGson().toJson(handle));
        new DividePluginDataHandler().handlerRule(ruleData);
        divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
    }

    private MockServerWebExchange chunkedExchange(final Flux<NettyDataBuffer> body) {
        final MockServerWebExchange chunked = MockServerWebExchange.from(MockServerHttpRequest.post("localhost")
                .header("Transfer-Encoding", "chunked")
                .body(body));
        chunked.getAttributes().put(Constants.CONTEXT, exchange.getAttribute(Constants.CONTEXT));
        return chunked;
    }

    private static NettyDataBuffer pooled(final String text) {
        final NettyDataBuffer buffer = new NettyDataBufferFactory(PooledByteBufAllocator.DEFAULT).allocateBuffer();
        buffer.write(text.getBytes(StandardCharsets.UTF_8));
        return buffer;
    }

    @Test
    public void testRetryBackOffSpecAttributeSet() {
        DivideRuleHandle handle = new DivideRuleHandle();
        handle.setRetryBackOffSpec(HttpRetryBackoffSpecEnum.FIXED_BACKOFF.getName());
        when(ruleData.getHandle()).thenReturn(GsonUtils.getGson().toJson(handle));
        DividePluginDataHandler dividePluginDataHandler = new DividePluginDataHandler();
        dividePluginDataHandler.handlerRule(ruleData);
        dividePluginDataHandler.handlerSelector(selectorData);
        divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        dividePlugin.doExecute(exchange, chain, selectorData, ruleData).block();
        assertEquals(HttpRetryBackoffSpecEnum.FIXED_BACKOFF.getName(), exchange.getAttribute(Constants.HTTP_RETRY_BACK_OFF_SPEC));
    }

    @Test
    void testSelectedRuleControlsRawQueryPreservation() {
        final DividePluginDataHandler handler = new DividePluginDataHandler();
        handler.handlerSelector(selectorData);
        divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        when(ruleData.getHandle()).thenReturn("{\"preserveRawQuery\":true}");
        handler.handlerRule(ruleData);
        StepVerifier.create(dividePlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
        assertEquals(Boolean.TRUE, exchange.getAttribute(Constants.PRESERVE_RAW_QUERY));

        when(ruleData.getHandle()).thenReturn("{}");
        handler.handlerRule(ruleData);
        StepVerifier.create(dividePlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
        assertEquals(Boolean.FALSE, exchange.getAttribute(Constants.PRESERVE_RAW_QUERY));
    }

    @Test
    public void testRetryBackOffSpecDefaultAttribute() {
        DivideRuleHandle handle = new DivideRuleHandle();
        when(ruleData.getHandle()).thenReturn(GsonUtils.getGson().toJson(handle));
        DividePluginDataHandler dividePluginDataHandler = new DividePluginDataHandler();
        dividePluginDataHandler.handlerRule(ruleData);
        dividePluginDataHandler.handlerSelector(selectorData);
        divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        dividePlugin.doExecute(exchange, chain, selectorData, ruleData).block();
        assertEquals(HttpRetryBackoffSpecEnum.getDefault(), exchange.getAttribute(Constants.HTTP_RETRY_BACK_OFF_SPEC));
    }

    /**
     * Skip.
     */
    @Test
    public void skip() {
        assertTrue(dividePlugin.skip(exchange));
    }

    /**
     * handleSelectorIfNull.
     */
    @Test
    public void handleSelectorIfNullTest() {
        assertNotNull(dividePlugin.handleSelectorIfNull(PluginEnum.DIVIDE.getName(), exchange, chain));
    }

    /**
     * handleRuleIfNull.
     */
    @Test
    public void handleRuleIfNullTest() {
        assertNotNull(dividePlugin.handleRuleIfNull(PluginEnum.DIVIDE.getName(), exchange, chain));
    }

    /**
     * Named default value test case.
     */
    @Test
    public void namedTest() {
        assertEquals(PluginEnum.DIVIDE.getName(), dividePlugin.named());
    }

    /**
     * GetOrder default value test case.
     */
    @Test
    public void getOrderTest() {
        assertEquals(PluginEnum.DIVIDE.getCode(), dividePlugin.getOrder());
    }

    @Test
    public void responseTriggerTest() throws NoSuchMethodException, InstantiationException, IllegalAccessException, InvocationTargetException {
        Upstream upstream = Upstream.builder()
                .url("upstream")
                .build();
        assertEquals(0, upstream.getLag());
        Method method = DividePlugin.class.getDeclaredMethod("responseTrigger", Upstream.class);
        method.setAccessible(true);
        method.invoke(DividePlugin.class.newInstance(), upstream);
        assertNotEquals(0, upstream.getLag());
    }

    @Test
    public void p2cInflightShouldBeReleasedOnCancellation() {
        DivideRuleHandle ruleHandle = DividePluginDataHandler.CACHED_HANDLE.get()
                .obtainHandle(CacheKeyUtils.INST.getKey(ruleData));
        ruleHandle.setLoadBalance("p2c");
        Upstream upstream = Upstream.builder().url("http://upstream").build();
        upstream.getInflight().set(2);
        when(chain.execute(exchange)).thenReturn(Mono.never());

        try (MockedStatic<LoadbalancerUtils> loadbalancerUtils = mockStatic(LoadbalancerUtils.class)) {
            loadbalancerUtils.when(() -> LoadbalancerUtils.getForExchange(any(), anyString(), any()))
                    .thenReturn(upstream);
            Disposable subscription = dividePlugin.doExecute(exchange, chain, selectorData, ruleData).subscribe();

            subscription.dispose();

            assertEquals(1, upstream.getInflight().get());
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"p2c", "leastActive", "shortestResponse", "adaptive"})
    void inflightReservationsStayWithTheSelectedUpstreamAcrossDiscoveryUpdates(final String algorithm) {
        final UpstreamCacheManager cache = UpstreamCacheManager.getInstance();
        final String selectorId = selectorData.getId();
        final Upstream original = cache.findUpstreamListBySelectorId(selectorId).get(0);
        final long baseline = original.getInflight().get();
        final DivideRuleHandle handle = DividePluginDataHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(ruleData));
        final String previousAlgorithm = handle.getLoadBalance();
        handle.setLoadBalance(algorithm);
        final Disposable firstRequest = dividePlugin.doExecute(exchange, current -> Mono.never(), selectorData, ruleData).subscribe();
        try {
            assertEquals(baseline + 1, original.getInflight().get());
            divideUpstreamList.get(0).setWeight(50);
            divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
            assertSame(original, cache.findUpstreamListBySelectorId(selectorId).get(0));
            assertEquals(50, original.getWeight());
            assertEquals(baseline + 1, original.getInflight().get());

            when(discoverySyncData.getUpstreamDataList()).thenReturn(List.of());
            divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
            assertNull(cache.findUpstreamListBySelectorId(selectorId));
            when(discoverySyncData.getUpstreamDataList()).thenReturn(divideUpstreamList);
            divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
            final Upstream replacement = cache.findUpstreamListBySelectorId(selectorId).get(0);
            assertEquals(original.identity(), replacement.identity());
            assertNotSame(original, replacement);
            assertEquals(baseline, replacement.getInflight().get());

            // A late cancellation belongs to the old request even though both targets have the same address.
            StepVerifier.create(dividePlugin.doExecute(postExchange, current -> Mono.never(), selectorData, ruleData))
                    .then(() -> {
                        assertEquals(baseline + 1, original.getInflight().get());
                        assertEquals(baseline + 1, replacement.getInflight().get());
                        firstRequest.dispose();
                        assertEquals(baseline, original.getInflight().get());
                        assertEquals(baseline + 1, replacement.getInflight().get());
                    })
                    .thenCancel().verify();
            assertEquals(baseline, replacement.getInflight().get());
        } finally {
            firstRequest.dispose();
            handle.setLoadBalance(previousAlgorithm);
            cache.removeByKey(selectorId);
        }
    }

    @Test
    public void failoverWithAdaptiveLoadBalanceAttributesFailureToPrimaryAndSuccessToStandby() {
        final String selectorId = "adaptive-failover-selector";
        final Upstream primary = Upstream.builder().url("adaptive-failover-primary:8080").protocol("http://").weight(50).status(true).build();
        final Upstream standby = Upstream.builder().url("adaptive-failover-standby:8081").protocol("http://").weight(50).status(true).build();
        final AtomicLong primaryInflightDuringRetry = new AtomicLong(-1L);
        final AtomicLong standbyInflightDuringRetry = new AtomicLong(-1L);
        final long primaryBaseline = primary.getInflight().get();
        final long standbyBaseline = standby.getInflight().get();
        try (MockedStatic<AdaptiveLoadBalancer> adaptive = mockStatic(AdaptiveLoadBalancer.class, Answers.CALLS_REAL_METHODS)) {
            runAdaptiveFailover(selectorId, primary, standby, request -> {
                primaryInflightDuringRetry.set(primary.getInflight().get());
                standbyInflightDuringRetry.set(standby.getInflight().get());
                request.getResponse().setStatusCode(HttpStatus.OK);
                return Mono.just(mock(HttpClientResponse.class));
            }, mono -> StepVerifier.create(mono).verifyComplete());
            assertEquals(primaryBaseline, primaryInflightDuringRetry.get(),
                    "primary inflight should be released before standby retry runs");
            assertEquals(standbyBaseline + 1, standbyInflightDuringRetry.get(),
                    "standby inflight should be reserved while standby executes");
            assertEquals(primaryBaseline, primary.getInflight().get());
            assertEquals(standbyBaseline, standby.getInflight().get());
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(eq(primary), anyLong(), eq(AdaptiveOutcome.TRANSPORT_ERROR)));
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(eq(standby), anyLong(), eq(AdaptiveOutcome.SUCCESS)));
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(eq(primary), anyLong(), eq(AdaptiveOutcome.SUCCESS)), never());
        }
    }

    @Test
    public void failoverWithAdaptiveLoadBalancePenalizesStandbyWhenBothAttemptsFail() {
        final String selectorId = "adaptive-failover-both-fail";
        final Upstream primary = Upstream.builder().url("adaptive-both-fail-primary:8080").protocol("http://").weight(50).status(true).build();
        final Upstream standby = Upstream.builder().url("adaptive-both-fail-standby:8081").protocol("http://").weight(50).status(true).build();
        final long primaryBaseline = primary.getInflight().get();
        final long standbyBaseline = standby.getInflight().get();
        try (MockedStatic<AdaptiveLoadBalancer> adaptive = mockStatic(AdaptiveLoadBalancer.class, Answers.CALLS_REAL_METHODS)) {
            runAdaptiveFailover(selectorId, primary, standby,
                    request -> Mono.error(new TimeoutException("standby timed out")),
                    mono -> StepVerifier.create(mono).expectError(ResponseStatusException.class).verify());
            assertEquals(primaryBaseline, primary.getInflight().get());
            assertEquals(standbyBaseline, standby.getInflight().get());
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(eq(primary), anyLong(), eq(AdaptiveOutcome.TRANSPORT_ERROR)));
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(eq(standby), anyLong(), eq(AdaptiveOutcome.TRANSPORT_ERROR)));
        }
    }

    @Test
    public void failoverWithAdaptiveLoadBalanceSkipsStandbyFeedbackOnCancellation() {
        final String selectorId = "adaptive-failover-cancel-standby";
        final Upstream primary = Upstream.builder().url("adaptive-cancel-primary:8080").protocol("http://").weight(50).status(true).build();
        final Upstream standby = Upstream.builder().url("adaptive-cancel-standby:8081").protocol("http://").weight(50).status(true).build();
        final long primaryBaseline = primary.getInflight().get();
        final long standbyBaseline = standby.getInflight().get();
        final AtomicBoolean standbyStarted = new AtomicBoolean(false);
        final AtomicLong standbyInflightWhileActive = new AtomicLong(-1L);
        try (MockedStatic<AdaptiveLoadBalancer> adaptive = mockStatic(AdaptiveLoadBalancer.class, Answers.CALLS_REAL_METHODS)) {
            runAdaptiveFailover(selectorId, primary, standby, request -> Mono.defer(() -> {
                standbyStarted.set(true);
                standbyInflightWhileActive.set(standby.getInflight().get());
                return Mono.never();
            }), mono -> {
                final Disposable subscription = mono.subscribe();
                assertTrue(standbyStarted.get());
                assertEquals(standbyBaseline + 1, standbyInflightWhileActive.get());
                subscription.dispose();
            });
            assertEquals(primaryBaseline, primary.getInflight().get());
            assertEquals(standbyBaseline, standby.getInflight().get());
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(eq(primary), anyLong(), eq(AdaptiveOutcome.TRANSPORT_ERROR)));
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(eq(standby), anyLong(), any()), never());
        }
    }

    @Test
    public void failoverWithAdaptiveLoadBalanceShiftsRealSelectionAwayFromFailingPrimary() {
        final String selectorId = "adaptive-failover-real-selection";
        final Upstream primary = Upstream.builder().url("adaptive-real-primary:8080").protocol("http://").weight(50).status(true).build();
        final Upstream standby = Upstream.builder().url("adaptive-real-standby:8081").protocol("http://").weight(50).status(true).build();
        for (int i = 0; i < 5; i++) {
            runAdaptiveFailover(selectorId, primary, standby, request -> {
                request.getResponse().setStatusCode(HttpStatus.OK);
                return Mono.just(mock(HttpClientResponse.class));
            }, mono -> StepVerifier.create(mono).verifyComplete());
        }
        for (int i = 0; i < 10; i++) {
            // Keep primary inside FORCE_GAP so slow test runs do not trigger forced exploration.
            primary.setLastPicked(System.currentTimeMillis());
            final Upstream picked = LoadBalancerFactory.selector(List.of(primary, standby), "adaptive", new LoadBalanceData());
            assertSame(standby, picked);
            standby.getInflight().decrementAndGet();
        }
    }

    @Test
    public void currentRetryStrategyWithAdaptiveReleasesAndSkipsLocalRejectionFeedback() {
        final String selectorId = "adaptive-current-selector";
        final Upstream target = Upstream.builder().url("adaptive-current:8080").protocol("http://").weight(50).status(true).build();
        when(selectorData.getId()).thenReturn(selectorId);
        final DivideRuleHandle ruleHandle = DividePluginDataHandler.CACHED_HANDLE.get()
                .obtainHandle(CacheKeyUtils.INST.getKey(ruleData));
        ruleHandle.setLoadBalance("adaptive");
        ruleHandle.setRetryStrategy(RetryEnum.CURRENT.getName());
        ruleHandle.setRetry(0);
        final UpstreamCacheManager cache = UpstreamCacheManager.getInstance();
        cache.submit(selectorId, List.of(target));
        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        final String breakerKey = UpstreamCircuitBreaker.buildKey(selectorId, target);
        final long baseline = target.getInflight().get();
        try (MockedStatic<AdaptiveLoadBalancer> adaptive = mockStatic(AdaptiveLoadBalancer.class, Answers.CALLS_REAL_METHODS)) {
            StepVerifier.create(dividePlugin.doExecute(freshExchange(), current -> {
                current.getResponse().setStatusCode(HttpStatus.OK);
                return Mono.empty();
            }, selectorData, ruleData)).verifyComplete();
            assertEquals(baseline, target.getInflight().get());
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(eq(target), anyLong(), eq(AdaptiveOutcome.SUCCESS)));

            StepVerifier.create(dividePlugin.doExecute(freshExchange(),
                    current -> Mono.error(new ShenyuLocalRejectException(HttpStatus.PAYLOAD_TOO_LARGE, "too large")),
                    selectorData, ruleData))
                    .expectError(ShenyuLocalRejectException.class)
                    .verify();
            assertEquals(baseline, target.getInflight().get());
            adaptive.verify(() -> AdaptiveLoadBalancer.feedback(eq(target), anyLong(), eq(AdaptiveOutcome.TRANSPORT_ERROR)), never());
        } finally {
            breaker.reset(breakerKey);
            cache.removeByKey(selectorId);
        }
    }

    @Test
    public void failoverWithAdaptiveLoadBalanceSkipsFeedbackOnLocalRejections() {
        final String selectorId = "adaptive-failover-local-reject";
        final Upstream primary = Upstream.builder().url("adaptive-local-primary:8080").protocol("http://").weight(50).status(true).build();
        final Upstream standby = Upstream.builder().url("adaptive-local-standby:8081").protocol("http://").weight(50).status(true).build();
        when(selectorData.getId()).thenReturn(selectorId);
        final DivideRuleHandle ruleHandle = DividePluginDataHandler.CACHED_HANDLE.get()
                .obtainHandle(CacheKeyUtils.INST.getKey(ruleData));
        ruleHandle.setLoadBalance("adaptive");
        ruleHandle.setRetryStrategy(RetryEnum.FAILOVER.getName());
        ruleHandle.setRetry(1);
        final UpstreamCacheManager cache = UpstreamCacheManager.getInstance();
        cache.submit(selectorId, List.of(primary, standby));
        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        final String primaryKey = UpstreamCircuitBreaker.buildKey(selectorId, primary);
        final String standbyKey = UpstreamCircuitBreaker.buildKey(selectorId, standby);
        final long primaryBaseline = primary.getInflight().get();
        final long standbyBaseline = standby.getInflight().get();
        final LocalPoolRejectionException poolRejection = new LocalPoolRejectionException(new IllegalStateException("pool full"));
        final DefaultRetryStrategy<HttpClientResponse> strategy = new DefaultRetryStrategy<>(new NettyHttpClientPlugin(HttpClient.create(), 1024) {
            @Override
            protected Mono<HttpClientResponse> doRequest(final ServerWebExchange request, final String method,
                                                          final URI uri, final Flux<DataBuffer> body) {
                return Mono.error(poolRejection);
            }
        });
        final ShenyuPluginChain failover = current -> {
            current.getAttributes().put(Constants.HTTP_URI, URI.create(primary.buildDomain() + "/test"));
            return strategy.execute(Mono.error(poolRejection), current, Duration.ofSeconds(1), 1).then();
        };
        try (MockedStatic<LoadbalancerUtils> loadbalancer = mockStatic(LoadbalancerUtils.class, Answers.CALLS_REAL_METHODS);
             MockedStatic<AdaptiveLoadBalancer> adaptive = mockStatic(AdaptiveLoadBalancer.class, Answers.CALLS_REAL_METHODS)) {
            loadbalancer.when(() -> LoadbalancerUtils.getForExchange(any(), eq("adaptive"), any()))
                    .thenAnswer(invocation -> {
                        List<Upstream> candidates = invocation.getArgument(0);
                        if (candidates.size() == 2) {
                            primary.getInflight().incrementAndGet();
                            primary.setLastPicked(System.currentTimeMillis());
                            return primary;
                        }
                        return invocation.callRealMethod();
                    });
            StepVerifier.create(dividePlugin.doExecute(freshExchange(), failover, selectorData, ruleData))
                    .expectError(LocalPoolRejectionException.class)
                    .verify();
            assertEquals(primaryBaseline, primary.getInflight().get());
            assertEquals(standbyBaseline, standby.getInflight().get());
            adaptive.verifyNoInteractions();
        } finally {
            breaker.reset(primaryKey);
            breaker.reset(standbyKey);
            cache.removeByKey(selectorId);
        }
    }

    private void runAdaptiveFailover(final String selectorId, final Upstream primary, final Upstream standby,
                                     final Function<ServerWebExchange, Mono<HttpClientResponse>> standbyAction,
                                     final Consumer<Mono<Void>> verifier) {
        when(selectorData.getId()).thenReturn(selectorId);
        final DivideRuleHandle ruleHandle = DividePluginDataHandler.CACHED_HANDLE.get()
                .obtainHandle(CacheKeyUtils.INST.getKey(ruleData));
        ruleHandle.setLoadBalance("adaptive");
        ruleHandle.setRetryStrategy(RetryEnum.FAILOVER.getName());
        ruleHandle.setRetry(1);
        final UpstreamCacheManager cache = UpstreamCacheManager.getInstance();
        cache.submit(selectorId, List.of(primary, standby));
        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        final String primaryKey = UpstreamCircuitBreaker.buildKey(selectorId, primary);
        final String standbyKey = UpstreamCircuitBreaker.buildKey(selectorId, standby);
        final DefaultRetryStrategy<HttpClientResponse> strategy = new DefaultRetryStrategy<>(new NettyHttpClientPlugin(HttpClient.create(), 1024) {
            @Override
            protected Mono<HttpClientResponse> doRequest(final ServerWebExchange request, final String method,
                                                          final URI uri, final Flux<DataBuffer> body) {
                assertEquals(standby.getUrl().split(":")[0], uri.getHost());
                return standbyAction.apply(request);
            }
        });
        final ShenyuPluginChain failover = current -> {
            current.getAttributes().put(Constants.HTTP_URI, URI.create(primary.buildDomain() + "/test"));
            return strategy.execute(Mono.error(new TimeoutException("primary timed out")),
                    current, Duration.ofSeconds(1), 1).then();
        };
        try (MockedStatic<LoadbalancerUtils> loadbalancer = mockStatic(LoadbalancerUtils.class, Answers.CALLS_REAL_METHODS)) {
            loadbalancer.when(() -> LoadbalancerUtils.getForExchange(any(), eq("adaptive"), any()))
                    .thenAnswer(invocation -> {
                        List<Upstream> candidates = invocation.getArgument(0);
                        if (candidates.size() == 2) {
                            primary.getInflight().incrementAndGet();
                            primary.setLastPicked(System.currentTimeMillis());
                            return primary;
                        }
                        return invocation.callRealMethod();
                    });
            verifier.accept(dividePlugin.doExecute(freshExchange(), failover, selectorData, ruleData));
        } finally {
            breaker.reset(primaryKey);
            breaker.reset(standbyKey);
            cache.removeByKey(selectorId);
        }
    }

    @Test
    public void poolRejectionBeforeFailoverDoesNotChargeStandbyFailureToPrimary() {
        String selectorId = "pool-rejection-failover";
        Upstream primary = Upstream.builder().url("primary:8080").protocol("http://").status(true).build();
        Upstream standby = Upstream.builder().url("standby:8080").protocol("http://").status(true).build();
        when(selectorData.getId()).thenReturn(selectorId);
        DivideRuleHandle ruleHandle = DividePluginDataHandler.CACHED_HANDLE.get()
                .obtainHandle(CacheKeyUtils.INST.getKey(ruleData));
        ruleHandle.setRetryStrategy(RetryEnum.FAILOVER.getName());
        UpstreamCacheManager cache = UpstreamCacheManager.getInstance();
        cache.submit(selectorId, List.of(primary, standby));
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        String primaryKey = UpstreamCircuitBreaker.buildKey(selectorId, primary);
        String standbyKey = UpstreamCircuitBreaker.buildKey(selectorId, standby);
        AtomicInteger standbyCalls = new AtomicInteger();
        DefaultRetryStrategy<HttpClientResponse> strategy = new DefaultRetryStrategy<>(new NettyHttpClientPlugin(HttpClient.create(), 1024) {
            @Override
            protected Mono<HttpClientResponse> doRequest(final ServerWebExchange request, final String method,
                                                          final URI uri, final Flux<DataBuffer> body) {
                standbyCalls.incrementAndGet();
                assertEquals("standby", uri.getHost());
                return Mono.error(new IllegalStateException("standby disconnected"));
            }
        });
        ShenyuPluginChain failover = current -> {
            current.getAttributes().put(Constants.HTTP_URI, URI.create(primary.buildDomain() + "/test"));
            LocalPoolRejectionException rejection = new LocalPoolRejectionException(new IllegalStateException("pool full"));
            return strategy.execute(Mono.error(new ResponseStatusException(HttpStatus.SERVICE_UNAVAILABLE, "overloaded", rejection)),
                    current, Duration.ofSeconds(1), 1).then();
        };
        try (MockedStatic<LoadbalancerUtils> loadbalancer = mockStatic(LoadbalancerUtils.class)) {
            loadbalancer.when(() -> LoadbalancerUtils.getForExchange(any(), anyString(), any()))
                    .thenAnswer(invocation -> invocation.<List<Upstream>>getArgument(0).get(0));
            for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD; i++) {
                StepVerifier.create(dividePlugin.doExecute(freshExchange(), failover, selectorData, ruleData))
                        .verifyErrorMessage("standby disconnected");
            }
            assertEquals(UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD, standbyCalls.get());
            assertTrue(breaker.isBlocking(standbyKey));
            assertFalse(breaker.isBlocking(primaryKey));
        } finally {
            breaker.reset(primaryKey);
            breaker.reset(standbyKey);
            cache.removeByKey(selectorId);
        }
    }

    @Test
    public void leastActiveInflightShouldBeReservedAndReleased() {
        DivideRuleHandle ruleHandle = DividePluginDataHandler.CACHED_HANDLE.get()
                .obtainHandle(CacheKeyUtils.INST.getKey(ruleData));
        ruleHandle.setLoadBalance("leastActive");
        Upstream upstream = Upstream.builder().url("http://upstream").build();
        when(chain.execute(exchange)).thenReturn(Mono.empty());

        try (MockedStatic<LoadbalancerUtils> loadbalancerUtils = mockStatic(LoadbalancerUtils.class)) {
            loadbalancerUtils.when(() -> LoadbalancerUtils.getForExchange(any(), anyString(), any()))
                    .thenReturn(upstream);
            StepVerifier.create(dividePlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
            assertEquals(1, upstream.getInflight().get());
        }
    }

    @Test
    public void leastActiveInflightShouldBeReleasedOnCancellation() {
        DivideRuleHandle ruleHandle = DividePluginDataHandler.CACHED_HANDLE.get()
                .obtainHandle(CacheKeyUtils.INST.getKey(ruleData));
        ruleHandle.setLoadBalance("leastActive");
        Upstream upstream = Upstream.builder().url("http://upstream").build();
        upstream.getInflight().set(2);
        when(chain.execute(exchange)).thenReturn(Mono.never());

        try (MockedStatic<LoadbalancerUtils> loadbalancerUtils = mockStatic(LoadbalancerUtils.class)) {
            loadbalancerUtils.when(() -> LoadbalancerUtils.getForExchange(any(), anyString(), any()))
                    .thenReturn(upstream);
            Disposable subscription = dividePlugin.doExecute(exchange, chain, selectorData, ruleData).subscribe();
            assertEquals(3, upstream.getInflight().get());

            subscription.dispose();

            assertEquals(2, upstream.getInflight().get());
        }
    }

    @Test
    public void shortestResponseInflightReturnsToBaselineOnTerminalSignals() {
        DivideRuleHandle ruleHandle = DividePluginDataHandler.CACHED_HANDLE.get()
                .obtainHandle(CacheKeyUtils.INST.getKey(ruleData));
        ruleHandle.setLoadBalance("shortestResponse");
        Upstream upstream = Upstream.builder().url("http://upstream").build();
        try (MockedStatic<LoadbalancerUtils> loadbalancerUtils = mockStatic(LoadbalancerUtils.class)) {
            loadbalancerUtils.when(() -> LoadbalancerUtils.getForExchange(any(), anyString(), any()))
                    .thenReturn(upstream);

            upstream.getInflight().set(2);
            when(chain.execute(exchange)).thenReturn(Mono.empty());
            StepVerifier.create(dividePlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
            assertEquals(1, upstream.getInflight().get());
            assertEquals(1, upstream.getSucceeded().get());

            upstream.getInflight().set(2);
            when(chain.execute(exchange)).thenReturn(Mono.error(new IllegalStateException("boom")));
            StepVerifier.create(dividePlugin.doExecute(exchange, chain, selectorData, ruleData))
                    .verifyError(IllegalStateException.class);
            assertEquals(1, upstream.getInflight().get());
            assertEquals(1, upstream.getSucceeded().get());

            upstream.getInflight().set(2);
            when(chain.execute(exchange)).thenReturn(Mono.never());
            Disposable subscription = dividePlugin.doExecute(exchange, chain, selectorData, ruleData).subscribe();
            subscription.dispose();
            assertEquals(1, upstream.getInflight().get());
            assertEquals(1, upstream.getSucceeded().get());

            upstream.getInflight().set(0);
            when(chain.execute(exchange)).thenReturn(Mono.empty());
            StepVerifier.create(dividePlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
            assertEquals(0, upstream.getInflight().get());
        }
    }

    @Test
    public void successResponseTriggerTest() throws Exception {
        dividePlugin = DividePlugin.class.newInstance();
        Method method = DividePlugin.class.getDeclaredMethod("successResponseTrigger", Upstream.class, long.class);
        method.setAccessible(true);
        Upstream upstream = Upstream.builder()
                .url("upstream")
                .build();
        method.invoke(dividePlugin, upstream, 0L);
        assertEquals(1, upstream.getSucceeded().get());
    }

    @Test
    public void testCalculateHeaderSizeWithEmptyHeaders() {
        assertEquals(0L, dividePlugin.calculateHeaderSize(new HttpHeaders()));
        assertEquals(0L, dividePlugin.calculateHeaderSize(null));
    }

    @Test
    public void testCalculateHeaderSizeWithEmptyValuedLongHeaderName() {
        HttpHeaders headers = new HttpHeaders();
        headers.add("Host", "127.0.0.1");
        String longHeaderName = "X-" + "N".repeat(200);
        headers.add(longHeaderName, "");
        // "Host: 127.0.0.1\r\n" -> 4 + 2 + 9 + 2 = 17 bytes
        // "X-NNN...: \r\n" -> 202 + 2 + 0 + 2 = 206 bytes
        // terminating CRLF: 2 bytes
        // total = 17 + 206 + 2 = 225 bytes
        assertEquals(225L, dividePlugin.calculateHeaderSize(headers));
    }

    @Test
    public void testCalculateHeaderSizeWithSeveralLongNamesShortValues() {
        HttpHeaders headers = new HttpHeaders();
        String headerName1 = "X-" + "A".repeat(50);
        String headerName2 = "X-" + "B".repeat(50);
        headers.add(headerName1, "1");
        headers.add(headerName2, "2");
        // line 1: 52 + 2 + 1 + 2 = 57 bytes
        // line 2: 52 + 2 + 1 + 2 = 57 bytes
        // terminating CRLF: 2 bytes
        // total = 57 + 57 + 2 = 116 bytes
        assertEquals(116L, dividePlugin.calculateHeaderSize(headers));
    }

    @Test
    public void testCalculateHeaderSizeWithMultiValuedHeaders() {
        HttpHeaders headers = new HttpHeaders();
        headers.add("Accept", "text/html");
        headers.add("Accept", "application/json");
        // line 1: 6 ("Accept") + 2 (": ") + 9 ("text/html") + 2 ("\r\n") = 19 bytes
        // line 2: 6 ("Accept") + 2 (": ") + 16 ("application/json") + 2 ("\r\n") = 26 bytes
        // terminating CRLF: 2 bytes
        // total = 19 + 26 + 2 = 47 bytes
        assertEquals(47L, dividePlugin.calculateHeaderSize(headers));
    }

    @Test
    public void testCalculateHeaderSizeWithEmptyValuesListAndNullValue() {
        HttpHeaders headers = new HttpHeaders();
        headers.put("X-Empty", Collections.emptyList());
        headers.put("X-Null", Collections.singletonList(null));
        // line 1: 7 ("X-Empty") + 2 (": ") + 0 + 2 ("\r\n") = 11 bytes
        // line 2: 6 ("X-Null") + 2 (": ") + 0 + 2 ("\r\n") = 10 bytes
        // terminating CRLF: 2 bytes
        // total = 11 + 10 + 2 = 23 bytes
        assertEquals(23L, dividePlugin.calculateHeaderSize(headers));
    }

    @Test
    public void testDoExecuteHeaderMaxSizeRejectsLongHeaderNameWithEmptyValue() {
        DivideRuleHandle divideRuleHandle = DividePluginDataHandler.CACHED_HANDLE.get()
                .obtainHandle(CacheKeyUtils.INST.getKey(ruleData));
        divideRuleHandle.setHeaderMaxSize(128);

        ShenyuContext context = mock(ShenyuContext.class);
        context.setRpcType(RpcTypeEnum.HTTP.getName());

        String longHeaderName = "X-" + "N".repeat(200);
        ServerWebExchange customExchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost")
                .remoteAddress(new InetSocketAddress(8090))
                .header("Host", "127.0.0.1")
                .header(longHeaderName, "")
                .build());
        customExchange.getAttributes().put(Constants.CONTEXT, context);

        ShenyuPluginChain testChain = mock(ShenyuPluginChain.class);
        when(testChain.execute(customExchange)).thenReturn(Mono.empty());

        Mono<Void> result = dividePlugin.doExecute(customExchange, testChain, selectorData, ruleData);
        StepVerifier.create(result).expectSubscription().verifyComplete();

        // Total header bytes = 225 > 128, must be rejected and not forwarded to chain
        verify(testChain, never()).execute(customExchange);
    }

    @Test
    public void testDoExecuteHeaderMaxSizeBoundaries() {
        DivideRuleHandle divideRuleHandle = DividePluginDataHandler.CACHED_HANDLE.get()
                .obtainHandle(CacheKeyUtils.INST.getKey(ruleData));

        ShenyuContext context = mock(ShenyuContext.class);
        context.setRpcType(RpcTypeEnum.HTTP.getName());

        // Header: "Host: 127.0.0.1" -> 4 + 2 + 9 + 2 = 17 bytes + 2 terminating CRLF = 19 bytes
        ServerWebExchange boundaryExchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost")
                .remoteAddress(new InetSocketAddress(8090))
                .header("Host", "127.0.0.1")
                .build());
        boundaryExchange.getAttributes().put(Constants.CONTEXT, context);

        // Case 1: Over-limit (18 bytes < 19 bytes) -> rejected
        divideRuleHandle.setHeaderMaxSize(18);
        ShenyuPluginChain chainOver = mock(ShenyuPluginChain.class);
        when(chainOver.execute(boundaryExchange)).thenReturn(Mono.empty());
        StepVerifier.create(dividePlugin.doExecute(boundaryExchange, chainOver, selectorData, ruleData))
                .expectSubscription().verifyComplete();
        verify(chainOver, never()).execute(boundaryExchange);

        // Case 2: Exact-limit (19 bytes == 19 bytes) -> allowed
        divideRuleHandle.setHeaderMaxSize(19);
        ShenyuPluginChain chainExact = mock(ShenyuPluginChain.class);
        when(chainExact.execute(boundaryExchange)).thenReturn(Mono.empty());
        StepVerifier.create(dividePlugin.doExecute(boundaryExchange, chainExact, selectorData, ruleData))
                .expectSubscription().verifyComplete();
        verify(chainExact, times(1)).execute(boundaryExchange);

        // Case 3: Under-limit (20 bytes > 19 bytes) -> allowed
        divideRuleHandle.setHeaderMaxSize(20);
        ShenyuPluginChain chainUnder = mock(ShenyuPluginChain.class);
        when(chainUnder.execute(boundaryExchange)).thenReturn(Mono.empty());
        StepVerifier.create(dividePlugin.doExecute(boundaryExchange, chainUnder, selectorData, ruleData))
                .expectSubscription().verifyComplete();
        verify(chainUnder, times(1)).execute(boundaryExchange);
    }

    /**
     * Init mock info.
     */
    private void initMockInfo() {
        ShenyuContext context = mock(ShenyuContext.class);
        context.setRpcType(RpcTypeEnum.HTTP.getName());
        DivideRuleHandle handle = new DivideRuleHandle();
        when(selectorData.getId()).thenReturn("mock");
        when(selectorData.getHandle()).thenReturn(GsonUtils.getGson().toJson(divideUpstreamList));
        when(ruleData.getHandle()).thenReturn(GsonUtils.getGson().toJson(handle));
        when(discoverySyncData.getUpstreamDataList()).thenReturn(divideUpstreamList);
        when(discoverySyncData.getSelectorId()).thenReturn("mock");
        DividePluginDataHandler dividePluginDataHandler = new DividePluginDataHandler();
        divideUpstreamDataHandler = new DivideUpstreamDataHandler();
        dividePluginDataHandler.handlerRule(ruleData);
        dividePluginDataHandler.handlerSelector(selectorData);
        divideUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
        exchange.getAttributes().put(Constants.CONTEXT, context);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        postExchange.getAttributes().put(Constants.CONTEXT, context);
        when(chain.execute(postExchange)).thenReturn(Mono.empty());
    }

    private ServerWebExchange freshExchange() {
        ServerWebExchange fresh = MockServerWebExchange.from((MockServerHttpRequest) exchange.getRequest());
        fresh.getAttributes().putAll(exchange.getAttributes());
        return fresh;
    }
}

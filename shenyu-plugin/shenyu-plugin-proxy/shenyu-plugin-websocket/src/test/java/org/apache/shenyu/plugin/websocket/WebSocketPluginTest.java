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

package org.apache.shenyu.plugin.websocket;

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamKey;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.impl.WebSocketRuleHandle;
import org.apache.shenyu.common.enums.LoadBalanceEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.UpstreamCheckUtils;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.DefaultShenyuEntity;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.websocket.handler.WebSocketPluginDataHandler;
import org.apache.shenyu.plugin.websocket.handler.WebSocketUpstreamDataHandler;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;
import org.mockito.MockedStatic;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.reactive.socket.CloseStatus;
import org.springframework.web.reactive.socket.HandshakeInfo;
import org.springframework.web.reactive.socket.WebSocketHandler;
import org.springframework.web.reactive.socket.WebSocketSession;
import org.springframework.web.reactive.socket.client.WebSocketClient;
import org.springframework.web.reactive.socket.server.WebSocketService;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.test.StepVerifier;
import reactor.test.publisher.PublisherProbe;

import java.net.InetSocketAddress;
import java.net.URI;
import java.time.Duration;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;
import static org.springframework.http.HttpHeaders.CONNECTION;
import static org.springframework.http.HttpHeaders.UPGRADE;

/**
 * The type websocket plugin test.
 */
public class WebSocketPluginTest {

    private RuleData ruleData;

    private ShenyuPluginChain chain;

    private SelectorData selectorData;

    private DiscoverySyncData discoverySyncData;

    private ServerWebExchange exchange;

    private List<DiscoveryUpstreamData> webSocketUpstreamList;

    private WebSocketPlugin webSocketPlugin;

    private WebSocketService webSocketService;

    private WebSocketClient webSocketClient;

    private MockedStatic<UpstreamCheckUtils> mockCheckUtils;

    @BeforeEach
    public void setup() {
        this.ruleData = mock(RuleData.class);
        this.chain = mock(ShenyuPluginChain.class);
        this.selectorData = mock(SelectorData.class);
        this.discoverySyncData = mock(DiscoverySyncData.class);
        this.webSocketUpstreamList = Stream.of(3)
                .map(weight -> DiscoveryUpstreamData.builder()
                        .url("mock-" + weight)
                        .build())
                .collect(Collectors.toList());
        this.exchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost")
                .remoteAddress(new InetSocketAddress(8090))
                .header(UPGRADE, "WebSocket")
                .header(CONNECTION, "upgrade")
                .header(com.google.common.net.HttpHeaders.SEC_WEBSOCKET_KEY, "websocket")
                .build());
        this.webSocketClient = mock(WebSocketClient.class);
        this.webSocketService = mock(WebSocketService.class);
        this.webSocketPlugin = new WebSocketPlugin(webSocketClient, webSocketService);

        // mock static
        mockCheckUtils = mockStatic(UpstreamCheckUtils.class);
        mockCheckUtils.when(() -> UpstreamCheckUtils.checkUrl(anyString(), anyInt())).thenReturn(true);
    }

    @AfterEach
    public void tearDown() {
        mockCheckUtils.close();
    }

    /**
     * Websocket plugin doExecute.
     */
    @Test
    public void doExecuteTest() {
        initMockInfo();
        when(webSocketClient.execute(any(), any(), any())).thenReturn(Mono.empty());
        StepVerifier.create(Mono.defer(() -> webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData))).expectSubscription().verifyComplete();
        SelectorData selectorData1 = new SelectorData();
        selectorData1.setId("1");
        assertEquals(webSocketPlugin.doExecute(exchange, chain, selectorData1, new RuleData()), chain.execute(exchange));
    }

    @Test
    public void shouldReturnRuleNotFoundWhenRuleHandleIsNotCached() {
        initMockInfo();
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        ConfigurableApplicationContext previous = (ConfigurableApplicationContext) SpringBeanUtils.getInstance().getApplicationContext();
        SpringBeanUtils.getInstance().setApplicationContext(context);
        try {
            RuleData uncachedRule = RuleData.builder()
                    .pluginName(PluginEnum.WEB_SOCKET.getName())
                    .selectorId("mock")
                    .id("uncached-rule")
                    .name("uncached-rule")
                    .build();
            MockServerWebExchange request = MockServerWebExchange.from(MockServerHttpRequest.get("/ws/uncached").build());
            request.getAttributes().put(Constants.CONTEXT, exchange.getAttribute(Constants.CONTEXT));

            StepVerifier.create(webSocketPlugin.doExecute(request, chain, selectorData, uncachedRule)).verifyComplete();

            DefaultShenyuEntity response = GsonUtils.getGson().fromJson(request.getResponse().getBodyAsString().block(), DefaultShenyuEntity.class);
            assertNotNull(response);
            assertEquals(ShenyuResultEnum.RULE_NOT_FOUND.getCode(), response.getCode());
            verifyNoInteractions(webSocketClient, webSocketService);
        } finally {
            SpringBeanUtils.getInstance().setApplicationContext(previous);
        }
    }

    @Test
    public void shouldReturnRuleNotFoundWhenRuleHandleRemovedBeforeExecution() {
        initMockInfo();
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        ConfigurableApplicationContext previous = (ConfigurableApplicationContext) SpringBeanUtils.getInstance().getApplicationContext();
        SpringBeanUtils.getInstance().setApplicationContext(context);
        try {
            WebSocketPluginDataHandler handler = new WebSocketPluginDataHandler();
            RuleData removedRule = RuleData.builder()
                    .pluginName(PluginEnum.WEB_SOCKET.getName())
                    .selectorId("mock")
                    .id("removed-rule")
                    .name("removed-rule")
                    .handle("{\"loadBalance\":\"random\"}")
                    .build();
            handler.handlerRule(removedRule);
            handler.removeRule(removedRule);
            MockServerWebExchange request = MockServerWebExchange.from(MockServerHttpRequest.get("/ws/removed").build());
            request.getAttributes().put(Constants.CONTEXT, exchange.getAttribute(Constants.CONTEXT));

            StepVerifier.create(webSocketPlugin.doExecute(request, chain, selectorData, removedRule)).verifyComplete();

            DefaultShenyuEntity response = GsonUtils.getGson().fromJson(request.getResponse().getBodyAsString().block(), DefaultShenyuEntity.class);
            assertNotNull(response);
            assertEquals(ShenyuResultEnum.RULE_NOT_FOUND.getCode(), response.getCode());
            verifyNoInteractions(webSocketClient, webSocketService);
        } finally {
            SpringBeanUtils.getInstance().setApplicationContext(previous);
        }
    }

    /**
     * The count follows the session, not the handshake: the Mono the plugin returns completes as soon as the
     * upgrade is done, so a count attached to it would be released while the session is still running.
     */
    @Test
    public void leastActiveShouldCountTheSessionAndNotTheHandshake() {
        initMockInfo(LoadBalanceEnum.LEAST_ACTIVITY.getName());
        Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("mock").get(0);
        AtomicReference<WebSocketHandler> handler = new AtomicReference<>();
        when(webSocketClient.execute(any(), any(), any())).thenAnswer(call -> {
            handler.set(call.getArgument(2));
            // Simulate a handshake that returns before the session has finished.
            return Mono.empty();
        });
        when(webSocketService.handleRequest(any(), any())).thenReturn(Mono.never());
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();

        long initial = upstream.getInflight().get();
        Disposable session = handler.get().handle(sessionWithoutProtocol()).subscribe();
        assertEquals(initial + 1, upstream.getInflight().get());

        session.dispose();
        assertEquals(initial, upstream.getInflight().get());
    }

    /**
     * A session that completes normally is released as well.
     */
    @Test
    public void leastActiveShouldReleaseOnSessionCompletion() {
        initMockInfo(LoadBalanceEnum.LEAST_ACTIVITY.getName());
        Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("mock").get(0);
        AtomicReference<WebSocketHandler> handler = new AtomicReference<>();
        when(webSocketClient.execute(any(), any(), any())).thenAnswer(call -> {
            handler.set(call.getArgument(2));
            return Mono.empty();
        });
        when(webSocketService.handleRequest(any(), any())).thenReturn(Mono.empty());
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();

        long initial = upstream.getInflight().get();
        StepVerifier.create(handler.get().handle(sessionWithoutProtocol())).verifyComplete();

        assertEquals(initial, upstream.getInflight().get());
    }

    /**
     * Every load balancer that reserves inflight on selection must give the reservation back when a
     * handshake never starts a session, whether it completes or fails.
     */
    @ParameterizedTest
    @EnumSource(value = LoadBalanceEnum.class, names = {"ADAPTIVE", "P2C", "SHORTEST_RESPONSE"})
    public void reservingAlgorithmShouldReleaseOnCompletedAndFailedHandshakes(final LoadBalanceEnum loadBalance) {
        initMockInfo(loadBalance.getName());
        final Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("mock").get(0);
        final long baseline = upstream.getInflight().get();
        when(webSocketClient.execute(any(), any(), any())).thenReturn(Mono.empty());

        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
        assertEquals(baseline, upstream.getInflight().get());

        when(webSocketClient.execute(any(), any(), any())).thenReturn(Mono.error(new IllegalStateException("upgrade failed")));
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData))
                .verifyError(IllegalStateException.class);
        assertEquals(baseline, upstream.getInflight().get());
    }

    /**
     * A session that outlives the upgrade keeps the selection reservation until the session itself ends,
     * including when the session fails or is cancelled.
     */
    @ParameterizedTest
    @EnumSource(value = LoadBalanceEnum.class, names = {"ADAPTIVE", "P2C", "SHORTEST_RESPONSE"})
    public void reservingAlgorithmShouldReleaseOnSessionTermination(final LoadBalanceEnum loadBalance) {
        initMockInfo(loadBalance.getName());
        final Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("mock").get(0);
        final long baseline = upstream.getInflight().get();
        when(webSocketClient.execute(any(), any(), any())).thenAnswer(call -> {
            WebSocketHandler handler = call.getArgument(2);
            return handler.handle(sessionWithoutProtocol());
        });
        when(webSocketService.handleRequest(any(), any())).thenReturn(Mono.never());

        Disposable session = webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData).subscribe();
        assertEquals(baseline + 1, upstream.getInflight().get());
        session.dispose();
        assertEquals(baseline, upstream.getInflight().get());

        when(webSocketService.handleRequest(any(), any())).thenReturn(Mono.empty());
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
        assertEquals(baseline, upstream.getInflight().get());

        when(webSocketService.handleRequest(any(), any())).thenReturn(Mono.error(new IllegalStateException("session failed")));
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData))
                .verifyError(IllegalStateException.class);
        assertEquals(baseline, upstream.getInflight().get());
    }

    /**
     * The other algorithms do not read the count, so they must not touch it.
     */
    @Test
    public void otherAlgorithmsShouldNotCountTheProxiedSession() {
        initMockInfo(LoadBalanceEnum.RANDOM.getName());
        Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("mock").get(0);
        AtomicReference<WebSocketHandler> handler = new AtomicReference<>();
        when(webSocketClient.execute(any(), any(), any())).thenAnswer(call -> {
            handler.set(call.getArgument(2));
            return Mono.empty();
        });
        when(webSocketService.handleRequest(any(), any())).thenReturn(Mono.never());
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();

        long initial = upstream.getInflight().get();
        Disposable session = handler.get().handle(sessionWithoutProtocol()).subscribe();
        assertEquals(initial, upstream.getInflight().get());

        session.dispose();
        assertEquals(initial, upstream.getInflight().get());
    }

    /**
     * The query may carry credentials, so the logged url drops it while the proxied url keeps it.
     */
    @Test
    public void logUrlShouldDropQueryButProxiedUrlShouldKeepIt() {
        exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/ws/echo?token=secret&access_token=secret").build());
        initMockInfo();
        AtomicReference<URI> url = new AtomicReference<>();
        when(webSocketClient.execute(any(), any(), any())).thenAnswer(call -> {
            url.set(call.getArgument(0));
            return Mono.empty();
        });
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();

        URI proxied = url.get();
        assertEquals("token=secret&access_token=secret", proxied.getQuery());
        assertFalse(WebSocketPlugin.toLogUrl(proxied).contains("secret"));
    }

    @Test
    public void toLogUrlShouldKeepOnlySchemeHostPortAndPath() {
        assertEquals("ws://127.0.0.1:8001/echo",
                WebSocketPlugin.toLogUrl(URI.create("ws://user:pass@127.0.0.1:8001/echo?token=abc#frag")));
        assertEquals("wss://example.com/a%20b",
                WebSocketPlugin.toLogUrl(URI.create("wss://example.com/a%20b?access_token=abc")));
        assertEquals("ws://[::1]:8001", WebSocketPlugin.toLogUrl(URI.create("ws://[::1]:8001?token=abc")));
    }

    /**
     * Skip.
     */
    @Test
    public void skip() {
        initMockInfo();
        assertTrue(webSocketPlugin.skip(exchange));
    }

    /**
     * Named default value test case.
     */
    @Test
    public void namedTest() {
        assertEquals(PluginEnum.WEB_SOCKET.getName(), webSocketPlugin.named());
    }

    @Test
    public void removeDiscoveryUpstreamDataTest() {
        initMockInfo();
        assertNotNull(UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("mock"));

        new WebSocketUpstreamDataHandler().removeDiscoveryUpstreamData(DiscoveryUpstreamKey.from(discoverySyncData));

        assertNull(UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("mock"));
    }

    /**
     * GetOrder default value test case.
     */
    @Test
    public void getOrderTest() {
        assertEquals(PluginEnum.WEB_SOCKET.getCode(), webSocketPlugin.getOrder());
    }

    private WebSocketSession sessionWithoutProtocol() {
        WebSocketSession session = mock(WebSocketSession.class);
        when(session.getHandshakeInfo()).thenReturn(mock(HandshakeInfo.class));
        when(session.close()).thenReturn(Mono.empty());
        return session;
    }

    @Test
    public void shouldWaitForCloseInProgressAndPropagateItsFailure() {
        WebSocketSession proxy = sessionWithoutProtocol();
        WebSocketSession client = sessionWithoutProtocol();
        Sinks.Empty<Void> close = Sinks.empty();
        IllegalStateException failure = new IllegalStateException("close failed");
        when(proxy.closeStatus()).thenReturn(Mono.just(CloseStatus.NORMAL));
        when(client.isOpen()).thenReturn(true);
        when(client.close(CloseStatus.NORMAL)).thenReturn(close.asMono());
        when(client.closeStatus()).thenReturn(Mono.never());
        when(proxy.send(any())).thenReturn(Mono.never());
        when(client.send(any())).thenReturn(Mono.empty());

        StepVerifier.create(startRelay(proxy, client))
                .then(() -> {
                    assertEquals(1, close.currentSubscriberCount());
                    close.tryEmitError(failure);
                })
                .expectErrorMatches(error -> error == failure)
                .verify(Duration.ofSeconds(5));
        verify(client).close(CloseStatus.NORMAL);
    }

    @Test
    public void relayShouldFinishWithoutWaitingForMissingCloseSignals() {
        WebSocketSession proxy = sessionWithoutProtocol();
        WebSocketSession client = sessionWithoutProtocol();
        PublisherProbe<Void> pending = PublisherProbe.of(Mono.never());
        PublisherProbe<Void> completed = PublisherProbe.empty();
        when(proxy.send(any())).thenReturn(pending.mono());
        when(client.send(any())).thenReturn(completed.mono());
        when(proxy.closeStatus()).thenReturn(Mono.never());
        when(client.closeStatus()).thenReturn(Mono.never());

        StepVerifier.create(startRelay(proxy, client)).expectComplete().verify(Duration.ofSeconds(5));
        assertEquals(1, pending.subscribeCount());
        assertEquals(1, completed.subscribeCount());
        pending.assertWasCancelled();
    }

    @Test
    public void cancellingRelayShouldCancelBothCloseListeners() {
        WebSocketSession proxy = sessionWithoutProtocol();
        WebSocketSession client = sessionWithoutProtocol();
        Sinks.One<CloseStatus> proxyClose = Sinks.one();
        Sinks.One<CloseStatus> clientClose = Sinks.one();
        when(proxy.closeStatus()).thenReturn(proxyClose.asMono());
        when(client.closeStatus()).thenReturn(clientClose.asMono());
        when(proxy.send(any())).thenReturn(Mono.never());
        when(client.send(any())).thenReturn(Mono.never());

        Disposable relay = startRelay(proxy, client).subscribe();
        assertEquals(1, proxyClose.currentSubscriberCount());
        assertEquals(1, clientClose.currentSubscriberCount());
        relay.dispose();
        assertEquals(0, proxyClose.currentSubscriberCount());
        assertEquals(0, clientClose.currentSubscriberCount());
    }

    private Mono<Void> startRelay(final WebSocketSession proxy, final WebSocketSession client) {
        initMockInfo();
        when(proxy.receive()).thenReturn(Flux.never());
        when(client.receive()).thenReturn(Flux.never());
        when(webSocketClient.execute(any(), any(), any())).thenAnswer(call -> call.<WebSocketHandler>getArgument(2).handle(proxy));
        when(webSocketService.handleRequest(any(), any())).thenAnswer(call -> call.<WebSocketHandler>getArgument(1).handle(client));
        return webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData);
    }

    @Test
    public void shouldNotAdvertiseProtocolsWhenNoneAreOffered() {
        initMockInfo();
        WebSocketSession proxy = sessionWithoutProtocol();
        when(webSocketClient.execute(any(), any(), any())).thenAnswer(call -> {
            WebSocketHandler handler = call.getArgument(2);
            assertTrue(handler.getSubProtocols().isEmpty());
            return handler.handle(proxy);
        });
        when(webSocketService.handleRequest(any(), any())).thenAnswer(call -> {
            WebSocketHandler handler = call.getArgument(1);
            assertTrue(handler.getSubProtocols().isEmpty());
            return Mono.empty();
        });
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
        verify(webSocketService).handleRequest(any(), any());
        verify(proxy).close();
    }

    @ParameterizedTest
    @EnumSource(value = LoadBalanceEnum.class, names = {"ADAPTIVE", "P2C", "SHORTEST_RESPONSE"})
    public void shouldCancelPendingNegotiationAndReleaseSelection(final LoadBalanceEnum loadBalance) {
        exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/socket")
                .header(com.google.common.net.HttpHeaders.SEC_WEBSOCKET_PROTOCOL, "alpha,beta").build());
        initMockInfo(loadBalance.getName());
        Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("mock").get(0);
        long baseline = upstream.getInflight().get();
        AtomicBoolean cancelled = new AtomicBoolean();
        when(webSocketClient.execute(any(), any(), any())).thenReturn(Mono.<Void>never().doOnCancel(() -> cancelled.set(true)));

        Disposable pending = webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData).subscribe();
        assertEquals(baseline + 1, upstream.getInflight().get());
        pending.dispose();
        assertTrue(cancelled.get());
        assertEquals(baseline, upstream.getInflight().get());
        verifyNoInteractions(webSocketService);
    }

    @ParameterizedTest
    @EnumSource(value = LoadBalanceEnum.class, names = {"RANDOM", "ADAPTIVE", "P2C", "SHORTEST_RESPONSE"})
    public void shouldRejectUpstreamSelectionWhenClientOfferedNothing(final LoadBalanceEnum loadBalance) {
        initMockInfo(loadBalance.getName());
        Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("mock").get(0);
        long baseline = upstream.getInflight().get();
        assertUnofferedProtocolRejected(List.of(), "beta");
        assertEquals(baseline, upstream.getInflight().get());
    }

    @Test
    public void shouldCloseUpstreamWithoutUpgradingWhenItSelectsAnUnofferedProtocol() {
        exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/socket")
                .header(com.google.common.net.HttpHeaders.SEC_WEBSOCKET_PROTOCOL, "alpha,beta").build());
        initMockInfo();
        assertUnofferedProtocolRejected(List.of("alpha", "beta"), "gamma");
    }

    private void assertUnofferedProtocolRejected(final List<String> offered, final String selected) {
        WebSocketSession proxy = mock(WebSocketSession.class);
        HandshakeInfo info = mock(HandshakeInfo.class);
        when(info.getSubProtocol()).thenReturn(selected);
        when(proxy.getHandshakeInfo()).thenReturn(info);
        when(proxy.close(CloseStatus.PROTOCOL_ERROR)).thenReturn(Mono.empty());
        when(webSocketClient.execute(any(), any(), any())).thenAnswer(call -> {
            WebSocketHandler handler = call.getArgument(2);
            assertEquals(offered, handler.getSubProtocols());
            return handler.handle(proxy);
        });

        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
        verify(proxy).close(CloseStatus.PROTOCOL_ERROR);
        verifyNoInteractions(webSocketService);
        assertEquals(HttpStatus.BAD_GATEWAY, exchange.getResponse().getStatusCode());
    }

    /**
     * Init mock info.
     */
    private void initMockInfo() {
        initMockInfo(LoadBalanceEnum.RANDOM.getName());
    }

    /**
     * Init mock info with the given load balance algorithm.
     *
     * @param loadBalance the load balance algorithm
     */
    private void initMockInfo(final String loadBalance) {
        ShenyuContext context = mock(ShenyuContext.class);
        context.setRpcType(RpcTypeEnum.WEB_SOCKET.getName());
        WebSocketRuleHandle handle = new WebSocketRuleHandle();
        handle.setLoadBalance(loadBalance);
        when(selectorData.getId()).thenReturn("mock");
        when(ruleData.getHandle()).thenReturn(GsonUtils.getGson().toJson(handle));
        when(discoverySyncData.getSelectorId()).thenReturn("mock");
        when(discoverySyncData.getUpstreamDataList()).thenReturn(webSocketUpstreamList);
        WebSocketPluginDataHandler webSocketPluginDataHandler = new WebSocketPluginDataHandler();
        WebSocketUpstreamDataHandler webSocketUpstreamDataHandler = new WebSocketUpstreamDataHandler();
        webSocketUpstreamDataHandler.handlerDiscoveryUpstreamData(discoverySyncData);
        webSocketPluginDataHandler.handlerSelector(selectorData);
        webSocketPluginDataHandler.handlerRule(ruleData);
        exchange.getAttributes().put(Constants.CONTEXT, context);
    }
}

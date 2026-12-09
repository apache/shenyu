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
import org.apache.shenyu.plugin.websocket.handler.WebSocketPluginDataHandler;
import org.apache.shenyu.plugin.websocket.handler.WebSocketUpstreamDataHandler;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.springframework.http.HttpHeaders;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.reactive.socket.WebSocketHandler;
import org.springframework.web.reactive.socket.WebSocketSession;
import org.springframework.web.reactive.socket.client.WebSocketClient;
import org.springframework.web.reactive.socket.server.WebSocketService;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.net.InetSocketAddress;
import java.net.URI;
import java.util.List;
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
        when(webSocketService.handleRequest(any(), any())).thenReturn(Mono.empty());
        StepVerifier.create(Mono.defer(() -> webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData))).expectSubscription().verifyComplete();
        SelectorData selectorData1 = new SelectorData();
        selectorData1.setId("1");
        assertEquals(webSocketPlugin.doExecute(exchange, chain, selectorData1, new RuleData()), chain.execute(exchange));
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
        when(webSocketService.handleRequest(any(), any())).thenAnswer(call -> {
            handler.set(call.getArgument(1));
            // The real service completes here, when the upgrade handshake is done.
            return Mono.empty();
        });
        when(webSocketClient.execute(any(), any(), any())).thenReturn(Mono.never());
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();

        long initial = upstream.getInflight().get();
        // The handshake is over, but the session it started is still running.
        assertEquals(initial, upstream.getInflight().get());

        Disposable session = handler.get().handle(mock(WebSocketSession.class)).subscribe();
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
        when(webSocketService.handleRequest(any(), any())).thenAnswer(call -> {
            handler.set(call.getArgument(1));
            return Mono.empty();
        });
        when(webSocketClient.execute(any(), any(), any())).thenReturn(Mono.empty());
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();

        long initial = upstream.getInflight().get();
        StepVerifier.create(handler.get().handle(mock(WebSocketSession.class))).verifyComplete();

        assertEquals(initial, upstream.getInflight().get());
    }

    /**
     * Shortest response reserves inflight when the upstream is selected. A handshake that never starts a
     * session, whether it completes or fails, has to give that reservation back.
     */
    @Test
    public void shortestResponseShouldReleaseOnCompletedAndFailedHandshakes() {
        initMockInfo(LoadBalanceEnum.SHORTEST_RESPONSE.getName());
        final Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("mock").get(0);
        final long baseline = upstream.getInflight().get();
        when(webSocketService.handleRequest(any(), any())).thenReturn(Mono.empty());

        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
        assertEquals(baseline, upstream.getInflight().get());

        when(webSocketService.handleRequest(any(), any())).thenReturn(Mono.error(new IllegalStateException("upgrade failed")));
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData))
                .verifyError(IllegalStateException.class);
        assertEquals(baseline, upstream.getInflight().get());
    }

    /**
     * A session that outlives the upgrade keeps the selection reservation until the session itself ends,
     * including when the session fails or is cancelled.
     */
    @Test
    public void shortestResponseShouldReleaseOnSessionTermination() {
        initMockInfo(LoadBalanceEnum.SHORTEST_RESPONSE.getName());
        final Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("mock").get(0);
        final long baseline = upstream.getInflight().get();
        when(webSocketService.handleRequest(any(), any())).thenAnswer(call -> {
            WebSocketHandler handler = call.getArgument(1);
            return handler.handle(mock(WebSocketSession.class));
        });
        when(webSocketClient.execute(any(), any(), any())).thenReturn(Mono.never());

        Disposable session = webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData).subscribe();
        assertEquals(baseline + 1, upstream.getInflight().get());
        session.dispose();
        assertEquals(baseline, upstream.getInflight().get());

        when(webSocketClient.execute(any(), any(), any())).thenReturn(Mono.empty());
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
        assertEquals(baseline, upstream.getInflight().get());

        when(webSocketClient.execute(any(), any(), any())).thenReturn(Mono.error(new IllegalStateException("session failed")));
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData))
                .verifyError(IllegalStateException.class);
        assertEquals(baseline, upstream.getInflight().get());
    }

    /**
     * P2C also reserves inflight when the upstream is selected, so a handshake that never starts a session
     * has to give that reservation back.
     */
    @Test
    public void p2cShouldReleaseOnFailedHandshake() {
        initMockInfo(LoadBalanceEnum.P2C.getName());
        final Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("mock").get(0);
        final long baseline = upstream.getInflight().get();
        when(webSocketService.handleRequest(any(), any())).thenReturn(Mono.error(new IllegalStateException("upgrade failed")));
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData))
                .verifyError(IllegalStateException.class);
        assertEquals(baseline, upstream.getInflight().get());
    }

    /**
     * The P2C selection reservation follows the session and is released when the session is cancelled.
     */
    @Test
    public void p2cShouldReleaseOnSessionCancellation() {
        initMockInfo(LoadBalanceEnum.P2C.getName());
        final Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("mock").get(0);
        final long baseline = upstream.getInflight().get();
        when(webSocketService.handleRequest(any(), any())).thenAnswer(call -> {
            WebSocketHandler handler = call.getArgument(1);
            return handler.handle(mock(WebSocketSession.class));
        });
        when(webSocketClient.execute(any(), any(), any())).thenReturn(Mono.never());

        Disposable session = webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData).subscribe();
        assertEquals(baseline + 1, upstream.getInflight().get());
        session.dispose();
        assertEquals(baseline, upstream.getInflight().get());
    }

    /**
     * A P2C session that completes normally releases its selection reservation.
     */
    @Test
    public void p2cShouldReleaseOnSessionCompletion() {
        initMockInfo(LoadBalanceEnum.P2C.getName());
        final Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("mock").get(0);
        final long baseline = upstream.getInflight().get();
        when(webSocketService.handleRequest(any(), any())).thenAnswer(call -> {
            WebSocketHandler handler = call.getArgument(1);
            return handler.handle(mock(WebSocketSession.class));
        });
        when(webSocketClient.execute(any(), any(), any())).thenReturn(Mono.empty());

        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();
        assertEquals(baseline, upstream.getInflight().get());
    }

    /**
     * A P2C session that fails releases its selection reservation.
     */
    @Test
    public void p2cShouldReleaseOnSessionFailure() {
        initMockInfo(LoadBalanceEnum.P2C.getName());
        final Upstream upstream = UpstreamCacheManager.getInstance().findUpstreamListBySelectorId("mock").get(0);
        final long baseline = upstream.getInflight().get();
        when(webSocketService.handleRequest(any(), any())).thenAnswer(call -> {
            WebSocketHandler handler = call.getArgument(1);
            return handler.handle(mock(WebSocketSession.class));
        });
        when(webSocketClient.execute(any(), any(), any())).thenReturn(Mono.error(new IllegalStateException("session failed")));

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
        when(webSocketService.handleRequest(any(), any())).thenAnswer(call -> {
            handler.set(call.getArgument(1));
            return Mono.empty();
        });
        when(webSocketClient.execute(any(), any(), any())).thenReturn(Mono.never());
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();

        long initial = upstream.getInflight().get();
        Disposable session = handler.get().handle(mock(WebSocketSession.class)).subscribe();
        assertEquals(initial, upstream.getInflight().get());

        session.dispose();
        assertEquals(initial, upstream.getInflight().get());
    }

    /**
     * The query may carry credentials, so the logged url drops it while the proxied url keeps it.
     */
    @Test
    public void logUrlShouldDropQueryButProxiedUrlShouldKeepIt() throws NoSuchFieldException, IllegalAccessException {
        exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/ws/echo?token=secret&access_token=secret").build());
        initMockInfo();
        AtomicReference<WebSocketHandler> handler = new AtomicReference<>();
        when(webSocketService.handleRequest(any(), any())).thenAnswer(call -> {
            handler.set(call.getArgument(1));
            return Mono.empty();
        });
        StepVerifier.create(webSocketPlugin.doExecute(exchange, chain, selectorData, ruleData)).verifyComplete();

        Field urlField = handler.get().getClass().getDeclaredField("url");
        urlField.setAccessible(true);
        URI proxied = (URI) urlField.get(handler.get());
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

    @Test
    public void getSubProtocolsTest() throws NoSuchMethodException, InvocationTargetException, IllegalAccessException, InstantiationException {
        Class<?>[] clazz = webSocketPlugin.getClass().getDeclaredClasses();
        Class<?> cla = clazz[0];
        Method method = cla.getDeclaredMethod("getSubProtocols");
        method.setAccessible(true);
        Constructor declaredConstructor = cla.getDeclaredConstructor(URI.class, WebSocketClient.class, HttpHeaders.class, List.class);
        declaredConstructor.setAccessible(true);
        Object obj = declaredConstructor.newInstance(null, null, null, null);
        List<String> list = (List<String>) method.invoke(obj);
        assertTrue(list.isEmpty());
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

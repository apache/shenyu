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
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.websocket.handler.WebSocketPluginDataHandler;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.reactive.socket.CloseStatus;
import org.springframework.web.reactive.socket.WebSocketHandler;
import org.springframework.web.reactive.socket.WebSocketSession;
import org.springframework.web.reactive.socket.client.WebSocketClient;
import org.springframework.web.reactive.socket.server.WebSocketService;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;

import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Tests active WebSocket stream gauge tracking across session lifecycle signals.
 */
public final class WebSocketPluginStreamMetricsTest {

    private static final String SELECTOR_ID = "ws-metrics-selector";

    @BeforeEach
    public void setUp() {
        GatewayRuntimeMetrics.reset();
        Upstream upstream = Upstream.builder().url("127.0.0.1:8080").protocol("ws://").build();
        UpstreamCacheManager.getInstance().submit(SELECTOR_ID, List.of(upstream));
    }

    @AfterEach
    public void tearDown() {
        UpstreamCacheManager.getInstance().removeByKey(SELECTOR_ID);
        GatewayRuntimeMetrics.reset();
    }

    @Test
    public void testWebSocketSessionTrackedIndependentlyOfHandshakeAndReleasedOnCancelAndError() {
        AtomicReference<WebSocketHandler> captured = new AtomicReference<>();
        WebSocketService wsService = (exchange, handler) -> {
            captured.set(handler);
            return Mono.empty();
        };
        Sinks.Empty<Void> sessionGate = Sinks.empty();
        WebSocketClient wsClient = mock(WebSocketClient.class);
        when(wsClient.execute(any(), any(), any())).thenReturn(sessionGate.asMono());

        final WebSocketPlugin plugin = new WebSocketPlugin(wsClient, wsService);
        RuleData rule = RuleData.builder().id("ws-metrics-rule").selectorId(SELECTOR_ID)
                .handle("{\"loadBalance\":\"random\"}").build();
        new WebSocketPluginDataHandler().handlerRule(rule);

        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/ws/chat"));
        ShenyuContext context = new ShenyuContext();
        context.setRealUrl("/ws/chat");
        exchange.getAttributes().put(Constants.CONTEXT, context);

        plugin.doExecute(exchange, mock(ShenyuPluginChain.class),
                SelectorData.builder().id(SELECTOR_ID).build(), rule).block();
        assertNotNull(captured.get());
        // Handshake completed; session has not started yet.
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());

        Disposable sessionSub = captured.get().handle(mock(WebSocketSession.class)).subscribe();
        assertEquals(1L, GatewayRuntimeMetrics.getActiveWebSocketStreams());

        sessionSub.dispose();
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());

        when(wsClient.execute(any(), any(), any())).thenReturn(Mono.error(new IllegalStateException("upstream closed")));
        captured.get().handle(mock(WebSocketSession.class)).onErrorComplete().block();
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
    }

    @Test
    public void testDownstreamDisconnectDuringStalledUpstreamHandshakeCancelsUpstreamAndReleasesCountOnce() {
        AtomicReference<WebSocketHandler> captured = new AtomicReference<>();
        WebSocketService wsService = (exchange, handler) -> {
            captured.set(handler);
            return Mono.empty();
        };
        Sinks.Empty<Void> siblingGate = Sinks.empty();
        Sinks.Empty<Void> stalledHandshake = Sinks.empty();
        AtomicBoolean upstreamCancelled = new AtomicBoolean(false);
        WebSocketClient wsClient = mock(WebSocketClient.class);
        when(wsClient.execute(any(), any(), any()))
                .thenReturn(siblingGate.asMono())
                .thenReturn(stalledHandshake.asMono().doOnCancel(() -> upstreamCancelled.set(true)));

        final WebSocketPlugin plugin = new WebSocketPlugin(wsClient, wsService);
        RuleData rule = RuleData.builder().id("ws-stalled-rule").selectorId(SELECTOR_ID)
                .handle("{\"loadBalance\":\"random\"}").build();
        new WebSocketPluginDataHandler().handlerRule(rule);

        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/ws/stalled"));
        ShenyuContext context = new ShenyuContext();
        context.setRealUrl("/ws/stalled");
        exchange.getAttributes().put(Constants.CONTEXT, context);

        plugin.doExecute(exchange, mock(ShenyuPluginChain.class),
                SelectorData.builder().id(SELECTOR_ID).build(), rule).block();

        // Keep one healthy sibling session open to catch any double-decrement.
        WebSocketSession siblingSession = mock(WebSocketSession.class);
        when(siblingSession.closeStatus()).thenReturn(Mono.never());
        final Disposable siblingSub = captured.get().handle(siblingSession).subscribe();
        assertEquals(1L, GatewayRuntimeMetrics.getActiveWebSocketStreams());

        // Second session stalls on upstream handshake, then downstream disconnects.
        Sinks.One<CloseStatus> downstreamClose = Sinks.one();
        WebSocketSession stalledSession = mock(WebSocketSession.class);
        when(stalledSession.closeStatus()).thenReturn(downstreamClose.asMono());
        final Disposable stalledSub = captured.get().handle(stalledSession).subscribe();
        assertEquals(2L, GatewayRuntimeMetrics.getActiveWebSocketStreams());

        downstreamClose.tryEmitValue(CloseStatus.GOING_AWAY);
        assertTrue(upstreamCancelled.get());
        assertEquals(1L, GatewayRuntimeMetrics.getActiveWebSocketStreams());

        stalledSub.dispose();
        assertEquals(1L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
        siblingSub.dispose();
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
    }

    @Test
    public void testEstablishedSessionPropagatesCloseAndNullOrSyncThrowReleasesCount() {
        AtomicReference<WebSocketHandler> captured = new AtomicReference<>();
        WebSocketService wsService = (exchange, handler) -> {
            captured.set(handler);
            return Mono.empty();
        };
        WebSocketSession proxySession = mock(WebSocketSession.class);
        when(proxySession.isOpen()).thenReturn(true);
        when(proxySession.closeStatus()).thenReturn(Mono.never());
        when(proxySession.receive()).thenReturn(Flux.empty());
        when(proxySession.send(any())).thenReturn(Mono.empty());
        when(proxySession.close(any())).thenReturn(Mono.empty());

        WebSocketClient wsClient = mock(WebSocketClient.class);
        when(wsClient.execute(any(), any(), any())).thenAnswer(invocation -> {
            WebSocketHandler upstreamHandler = invocation.getArgument(2);
            return upstreamHandler.handle(proxySession);
        });

        final WebSocketPlugin plugin = new WebSocketPlugin(wsClient, wsService);
        RuleData rule = RuleData.builder().id("ws-established-rule").selectorId(SELECTOR_ID)
                .handle("{\"loadBalance\":\"random\"}").build();
        new WebSocketPluginDataHandler().handlerRule(rule);

        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/ws/live"));
        ShenyuContext context = new ShenyuContext();
        context.setRealUrl("/ws/live");
        exchange.getAttributes().put(Constants.CONTEXT, context);

        plugin.doExecute(exchange, mock(ShenyuPluginChain.class),
                SelectorData.builder().id(SELECTOR_ID).build(), rule).block();

        Sinks.One<CloseStatus> downstreamClose = Sinks.one();
        WebSocketSession clientSession = mock(WebSocketSession.class);
        when(clientSession.isOpen()).thenReturn(true);
        when(clientSession.closeStatus()).thenReturn(downstreamClose.asMono());
        when(clientSession.receive()).thenReturn(Flux.empty());
        when(clientSession.send(any())).thenReturn(Mono.empty());
        when(clientSession.close(any())).thenReturn(Mono.empty());

        downstreamClose.tryEmitValue(CloseStatus.NORMAL);
        captured.get().handle(clientSession).block();
        verify(proxySession).close(CloseStatus.NORMAL);
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());

        doReturn(null).when(wsClient).execute(any(), any(), any());
        captured.get().handle(clientSession).block();
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());

        doThrow(new IllegalStateException("sync fail")).when(wsClient).execute(any(), any(), any());
        assertThrows(IllegalStateException.class, () -> captured.get().handle(clientSession).block());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
    }
}

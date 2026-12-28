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

import java.time.Duration;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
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
        GatewayRuntimeMetrics.setTrackingEnabled(true);
        Upstream upstream = Upstream.builder().url("127.0.0.1:8080").protocol("ws://").build();
        UpstreamCacheManager.getInstance().submit(SELECTOR_ID, List.of(upstream));
    }

    @AfterEach
    public void tearDown() {
        UpstreamCacheManager.getInstance().removeByKey(SELECTOR_ID);
        GatewayRuntimeMetrics.reset();
    }

    @Test
    public void testDisabledTrackingSkipsWebSocketStreamCounter() {
        GatewayRuntimeMetrics.setTrackingEnabled(false);
        WebSocketSession proxy = session();
        Disposable sub = executePlugin(proxy, session(), "/ws/disabled").subscribe();
        verify(proxy).send(any());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
        sub.dispose();
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
    }

    @Test
    public void testWebSocketSessionTrackedAcrossCompletionCancelAndError() {
        WebSocketSession proxy = session();
        WebSocketSession client = session();
        Mono<Void> relay = executePlugin(proxy, client, "/ws/chat");
        verify(proxy, never()).send(any());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());

        Disposable sessionSub = relay.subscribe();
        assertEquals(1L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
        sessionSub.dispose();
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());

        IllegalStateException failure = new IllegalStateException("upstream closed");
        when(proxy.send(any())).thenReturn(Mono.error(failure));
        assertSame(failure, assertThrows(IllegalStateException.class,
                () -> executePlugin(proxy, client, "/ws/error").block(Duration.ofSeconds(5))));
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
    }

    @Test
    public void testEstablishedSessionPropagatesCloseAndSyncThrowReleasesCount() {
        WebSocketSession proxy = session();
        WebSocketSession client = session();
        Sinks.One<CloseStatus> downstreamClose = Sinks.one();
        when(client.closeStatus()).thenReturn(downstreamClose.asMono());
        when(proxy.close(any())).thenReturn(Mono.empty());
        when(client.send(any())).thenReturn(Mono.empty());
        downstreamClose.tryEmitValue(CloseStatus.NORMAL);
        executePlugin(proxy, client, "/ws/live").block(Duration.ofSeconds(5));
        verify(proxy).close(CloseStatus.NORMAL);
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());

        IllegalStateException failure = new IllegalStateException("sync fail");
        doThrow(failure).when(proxy).send(any());
        assertSame(failure, assertThrows(IllegalStateException.class,
                () -> executePlugin(proxy, client, "/ws/throw").block(Duration.ofSeconds(5))));
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
    }

    @Test
    public void failedUpstreamHandshakeDoesNotStartStreamTracking() {
        WebSocketSession client = session();
        WebSocketClient wsClient = mock(WebSocketClient.class);
        IllegalStateException failure = new IllegalStateException("handshake failed");
        when(wsClient.execute(any(), any(), any())).thenReturn(Mono.error(failure));
        assertSame(failure, assertThrows(IllegalStateException.class,
                () -> executePlugin(wsClient, client, "/ws/error").block(Duration.ofSeconds(5))));
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
        doThrow(failure).when(wsClient).execute(any(), any(), any());
        assertSame(failure, assertThrows(IllegalStateException.class,
                () -> executePlugin(wsClient, client, "/ws/throw").block(Duration.ofSeconds(5))));
        verify(client, never()).receive();
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
    }

    @Test
    public void rejectedUpstreamProtocolNeverCountsAsAnActiveStream() {
        WebSocketSession proxy = session();
        WebSocketSession client = session();
        when(proxy.getHandshakeInfo().getSubProtocol()).thenReturn("beta");
        when(proxy.close(CloseStatus.PROTOCOL_ERROR)).thenReturn(Mono.never());
        Disposable pendingClose = executePlugin(proxy, client, "/ws/reject").subscribe();
        try {
            verify(proxy).close(CloseStatus.PROTOCOL_ERROR);
            verify(client, never()).receive();
            assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
        } finally {
            pendingClose.dispose();
        }
    }

    private WebSocketSession session() {
        WebSocketSession session = mock(WebSocketSession.class);
        when(session.getHandshakeInfo()).thenReturn(mock(HandshakeInfo.class));
        when(session.isOpen()).thenReturn(true);
        when(session.receive()).thenReturn(Flux.never());
        when(session.send(any())).thenReturn(Mono.never());
        when(session.closeStatus()).thenReturn(Mono.never());
        return session;
    }

    private Mono<Void> executePlugin(final WebSocketSession proxy, final WebSocketSession client, final String path) {
        WebSocketClient wsClient = mock(WebSocketClient.class);
        when(wsClient.execute(any(), any(), any())).thenAnswer(call -> call.<WebSocketHandler>getArgument(2).handle(proxy));
        return executePlugin(wsClient, client, path);
    }

    private Mono<Void> executePlugin(final WebSocketClient wsClient, final WebSocketSession client, final String path) {
        WebSocketService wsService = (exchange, handler) -> handler.handle(client);
        final WebSocketPlugin plugin = new WebSocketPlugin(wsClient, wsService);
        RuleData rule = RuleData.builder().id("ws-metrics-rule").selectorId(SELECTOR_ID)
                .handle("{\"loadBalance\":\"random\"}").build();
        new WebSocketPluginDataHandler().handlerRule(rule);

        ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get(path));
        ShenyuContext context = new ShenyuContext();
        context.setRealUrl(path);
        exchange.getAttributes().put(Constants.CONTEXT, context);

        return plugin.doExecute(exchange, mock(ShenyuPluginChain.class),
                SelectorData.builder().id(SELECTOR_ID).build(), rule);
    }
}

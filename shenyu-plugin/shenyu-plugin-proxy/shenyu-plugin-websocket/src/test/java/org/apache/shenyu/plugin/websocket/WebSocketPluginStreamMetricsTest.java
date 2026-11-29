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
import org.springframework.web.reactive.socket.WebSocketHandler;
import org.springframework.web.reactive.socket.WebSocketSession;
import org.springframework.web.reactive.socket.client.WebSocketClient;
import org.springframework.web.reactive.socket.server.WebSocketService;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;

import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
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
}

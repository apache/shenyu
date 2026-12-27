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

import io.netty.handler.codec.http.HttpHeaderNames;
import io.netty.handler.codec.http.HttpResponseStatus;
import io.netty.handler.codec.http.websocketx.WebSocketClientHandshakeException;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.websocket.handler.WebSocketPluginDataHandler;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.http.server.reactive.ReactorHttpHandlerAdapter;
import org.springframework.web.reactive.socket.client.ReactorNettyWebSocketClient;
import org.springframework.web.reactive.socket.server.support.HandshakeWebSocketService;
import org.springframework.web.reactive.socket.server.upgrade.ReactorNettyRequestUpgradeStrategy;
import org.springframework.web.server.adapter.WebHttpHandlerBuilder;
import reactor.core.publisher.Mono;
import reactor.netty.DisposableServer;
import reactor.netty.http.client.HttpClient;
import reactor.netty.http.client.WebsocketClientSpec;
import reactor.netty.http.server.HttpServer;
import reactor.netty.http.server.WebsocketServerSpec;

import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Verify both WebSocket handshakes and message relay against a real upstream.
 */
class WebSocketSubprotocolTest {

    private static final Duration TIMEOUT = Duration.ofSeconds(10);

    private final SelectorData selector = new SelectorData();

    private final RuleData rule = new RuleData();

    private final WebSocketPluginDataHandler dataHandler = new WebSocketPluginDataHandler();

    private final AtomicReference<String> upstreamProtocol = new AtomicReference<>();

    private final AtomicReference<String> clientProtocol = new AtomicReference<>();

    private final AtomicBoolean clientUpgraded = new AtomicBoolean();

    private DisposableServer upstream;

    private DisposableServer gateway;

    private void startGateway(final WebsocketServerSpec serverSpec) {
        upstream = HttpServer.create().host("127.0.0.1").port(0)
                .route(routes -> routes.ws("/socket", (in, out) -> {
                    upstreamProtocol.set(in.selectedSubprotocol());
                    return out.sendString(in.receive().asString().map(text -> "echo:" + text));
                }, serverSpec)).bindNow(TIMEOUT);
        startGateway();
    }

    private void startGateway() {
        selector.setId("websocket-subprotocol");
        rule.setSelectorId(selector.getId());
        rule.setId("echo");
        rule.setHandle("{}");
        dataHandler.handlerRule(rule);
        UpstreamCacheManager.getInstance().submit(selector.getId(), List.of(Upstream.builder()
                .protocol("ws://").url("127.0.0.1:" + upstream.port()).status(true).healthCheckEnabled(false).build()));
        WebSocketPlugin plugin = new WebSocketPlugin(new ReactorNettyWebSocketClient(),
                new HandshakeWebSocketService(new ReactorNettyRequestUpgradeStrategy()));
        gateway = HttpServer.create().host("127.0.0.1").port(0)
                .handle(new ReactorHttpHandlerAdapter(WebHttpHandlerBuilder.webHandler(exchange -> {
                    ShenyuContext context = new ShenyuContext();
                    context.setRealUrl("/socket");
                    exchange.getAttributes().put(Constants.CONTEXT, context);
                    return plugin.doExecute(exchange, ignored -> Mono.error(new AssertionError("Plugin skipped")), selector, rule);
                }).build())).bindNow(TIMEOUT);
    }

    @AfterEach
    void tearDown() {
        if (Objects.nonNull(gateway)) {
            gateway.disposeNow(TIMEOUT);
        }
        if (Objects.nonNull(upstream)) {
            upstream.disposeNow(TIMEOUT);
        }
        dataHandler.removeRule(rule);
        dataHandler.removeSelector(selector);
    }

    @ParameterizedTest
    @CsvSource({"'alpha,beta', beta", "'alpha, beta', beta", "beta, beta", ","})
    void shouldRelayUsingTheUpstreamSubprotocol(final String offered, final String expected) {
        WebsocketServerSpec.Builder serverSpec = WebsocketServerSpec.builder();
        if (Objects.nonNull(expected)) {
            serverSpec.protocols(expected);
        }
        startGateway(serverSpec.build());
        assertEquals("echo:hello", sendMessage(offered).block(TIMEOUT));
        assertEquals(expected, upstreamProtocol.get());
        assertEquals(expected, clientProtocol.get());
    }

    @Test
    void shouldSelectAProtocolFromASecondHeaderLine() {
        startGateway(WebsocketServerSpec.builder().protocols("beta").build());
        // Send the upgrade as HTTP so the client does not combine both offers into one line.
        String protocol = HttpClient.create().headers(headers -> {
            headers.set(HttpHeaderNames.UPGRADE, "websocket");
            headers.set(HttpHeaderNames.CONNECTION, "Upgrade");
            headers.set(HttpHeaderNames.SEC_WEBSOCKET_VERSION, "13");
            headers.set(HttpHeaderNames.SEC_WEBSOCKET_KEY, "dGhlIHNhbXBsZSBub25jZQ==");
            headers.add(HttpHeaderNames.SEC_WEBSOCKET_PROTOCOL, "alpha");
            headers.add(HttpHeaderNames.SEC_WEBSOCKET_PROTOCOL, "beta");
        }).get().uri("http://127.0.0.1:" + gateway.port() + "/socket")
                .responseSingle((response, body) -> {
                    assertEquals(HttpResponseStatus.SWITCHING_PROTOCOLS, response.status());
                    return Mono.justOrEmpty(response.responseHeaders().get(HttpHeaderNames.SEC_WEBSOCKET_PROTOCOL));
                }).block(TIMEOUT);
        assertEquals("beta", protocol);
        assertEquals(protocol, upstreamProtocol.get());
    }

    @ParameterizedTest
    @ValueSource(strings = {"alpha", "alpha,gamma"})
    void shouldRejectTheHandshakeWhenNoProtocolMatches(final String offered) {
        startGateway(WebsocketServerSpec.builder().protocols("beta").build());
        assertHandshakeRejected(offered);
    }

    @Test
    void shouldRejectAnUnsolicitedUpstreamProtocolBeforeUpgradingTheClient() {
        // A compliant server would omit this header when the client offers nothing.
        upstream = HttpServer.create().host("127.0.0.1").port(0)
                .handle((request, response) -> response.header(HttpHeaderNames.SEC_WEBSOCKET_PROTOCOL, "beta")
                        .sendWebsocket((in, out) -> out.sendString(in.receive().asString())))
                .bindNow(TIMEOUT);
        startGateway();
        assertHandshakeRejected(null);
    }

    private void assertHandshakeRejected(final String offered) {
        WebSocketClientHandshakeException error = assertThrows(WebSocketClientHandshakeException.class, () -> sendMessage(offered).block(TIMEOUT));
        assertEquals(HttpResponseStatus.BAD_GATEWAY, error.response().status());
        assertFalse(clientUpgraded.get());
    }

    private Mono<String> sendMessage(final String offered) {
        WebsocketClientSpec.Builder spec = WebsocketClientSpec.builder();
        if (Objects.nonNull(offered)) {
            spec.protocols(offered);
        }
        return HttpClient.create().websocket(spec.build()).uri("ws://127.0.0.1:" + gateway.port() + "/socket")
                .handle((in, out) -> {
                    clientUpgraded.set(true);
                    clientProtocol.set(in.selectedSubprotocol());
                    return out.sendString(Mono.just("hello")).then().then(in.receive().asString().next());
                }).next();
    }
}

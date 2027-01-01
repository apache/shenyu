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

import org.apache.shenyu.common.config.ShenyuConfig.RuleMatchCache;
import org.apache.shenyu.common.config.ShenyuConfig.SelectorMatchCache;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.apache.shenyu.common.metrics.StreamRetirementMetrics;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.sync.data.websocket.handler.RuleDataHandler;
import org.apache.shenyu.plugin.sync.data.websocket.handler.SelectorDataHandler;
import org.apache.shenyu.plugin.websocket.handler.WebSocketPluginDataHandler;
import org.apache.shenyu.plugin.websocket.handler.WebSocketSessionRetirement;
import org.apache.shenyu.plugin.websocket.handler.WebSocketUpstreamDataHandler;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.springframework.http.server.reactive.ReactorHttpHandlerAdapter;
import org.springframework.web.reactive.socket.client.ReactorNettyWebSocketClient;
import org.springframework.web.reactive.socket.server.support.HandshakeWebSocketService;
import org.springframework.web.reactive.socket.server.upgrade.ReactorNettyRequestUpgradeStrategy;
import org.springframework.web.server.adapter.WebHttpHandlerBuilder;
import reactor.core.publisher.Mono;
import reactor.netty.DisposableServer;
import reactor.netty.http.server.HttpServer;

import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.WebSocket;
import java.net.http.WebSocketHandshakeException;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.BlockingQueue;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionStage;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/** Real sockets on both sides of the WebFlux gateway. */
class WebSocketRetirementTest {

    private static final Duration TIMEOUT = Duration.ofSeconds(10);

    private final SelectorData selector = SelectorData.builder().id("ws-retirement").enabled(true).continued(true).build();

    private final RuleData rule = RuleData.builder().selectorId(selector.getId()).id("echo").enabled(true).handle("{}").build();

    private final HttpClient http = HttpClient.newHttpClient();

    private final List<DisposableServer> servers = new ArrayList<>();

    private final List<WebSocket> clients = new ArrayList<>();

    private final AtomicInteger connections = new AtomicInteger();

    private final CompletableFuture<Integer> upstreamClose = new CompletableFuture<>();

    private WebSocketSessionRetirement retirement;

    private WebSocketPluginDataHandler handler;

    private WebSocketUpstreamDataHandler discovery;

    private URI gateway;

    @AfterEach
    void tearDown() {
        clients.forEach(WebSocket::abort);
        if (Objects.nonNull(retirement)) {
            retirement.close();
            handler.removeRule(rule);
            handler.removeSelector(selector);
        }
        servers.forEach(server -> server.disposeNow(TIMEOUT));
        GatewayRuntimeMetrics.reset();
    }

    @Test
    void replacementRoutesNewSessionsAndDisconnectReleasesTheOriginal() throws Exception {
        start(Duration.ofMinutes(1), 2);
        DisposableServer original = echo("old");
        publish(original);
        Client first = connect();
        first.echo("a", "old:a");
        publish(original);
        assertEquals(0, snapshot().retiring());
        publish(echo("new"));
        assertEquals(1, snapshot().retiring());
        Client second = connect();
        second.echo("b", "new:b");
        first.echo("c", "old:c");
        assertEquals(2, GatewayRuntimeMetrics.getActiveWebSocketStreams());
        first.socket.sendClose(1000, "done").get(10, TimeUnit.SECONDS);
        assertEquals(1000, upstreamClose.get(10, TimeUnit.SECONDS));
        await().until(() -> snapshot().retiring() == 0 && GatewayRuntimeMetrics.getActiveWebSocketStreams() == 1);
        second.echo("d", "new:d");
        assertEquals(2, connections.get());
    }

    @Test
    void abruptDisconnectCancelsTheOriginalUpstreamAndMakesCapacityAvailable() throws Exception {
        start(Duration.ofMinutes(1), 1);
        publish(echo("old"));
        Client first = connect();
        first.echo("a", "old:a");
        publish(echo("new"));
        assertEquals(1, snapshot().retiring());
        first.socket.abort();
        upstreamClose.get(10, TimeUnit.SECONDS);
        await().until(() -> snapshot().retiring() == 0 && GatewayRuntimeMetrics.getActiveWebSocketStreams() == 0);
        connect().echo("b", "new:b");
        assertEquals(2, connections.get());
    }

    @Test
    void repeatedReloadKeepsTheFirstDeadlineAndClosesBothPeers() throws Exception {
        start(Duration.ofSeconds(2), 1);
        publish(echo("old"));
        Client first = connect();
        first.echo("a", "old:a");
        DisposableServer replacement = echo("new");
        publish(replacement);
        assertTrue(snapshot().remainingMillis() > 0);
        await().until(() -> snapshot().remainingMillis() < 1500);
        publish(replacement);
        assertTrue(snapshot().remainingMillis() < 1500);
        assertClosed(first);
        connect().echo("b", "new:b");
        assertEquals(2, connections.get());
    }

    @Test
    void legacyReplayKeepsTheRelayUntilTheRuleIsOmitted() throws Exception {
        selector.setPluginName(PluginEnum.WEB_SOCKET.getName());
        rule.setPluginName(selector.getPluginName());
        start(Duration.ofMinutes(1), 2);
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(handler), new SelectorMatchCache(), new RuleMatchCache());
        SelectorDataHandler selectors = new SelectorDataHandler(subscriber);
        RuleDataHandler rules = new RuleDataHandler(subscriber);
        String selectorRows = GsonUtils.getInstance().toJson(List.of(selector));
        String ruleRows = GsonUtils.getInstance().toJson(List.of(rule));
        try {
            selectors.handle(selectorRows, "MYSELF");
            rules.handle(ruleRows, "MYSELF");
            publish(echo("old"));
            Client first = connect();
            first.echo("a", "old:a");
            selectors.handle(selectorRows, "MYSELF");
            assertUnavailable();
            rules.handle(ruleRows, "MYSELF");
            assertEquals(1, GatewayRuntimeMetrics.getActiveWebSocketStreams());
            assertEquals(0, snapshot().retiring());
            first.echo("b", "old:b");
            rules.handle(ruleRows, "MYSELF");
            first.echo("c", "old:c");
            assertEquals(0, snapshot().retiring());
            selectors.handle(selectorRows, "MYSELF");
            rules.handle("[]", "MYSELF");
            assertClosed(first);
            assertNull(WebSocketPluginDataHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(rule)));
            assertUnavailable();
            assertEquals(1, connections.get());
            rules.handle(ruleRows, "MYSELF");
            connect().echo("d", "old:d");
        } finally {
            subscriber.destroy();
            BaseDataCache.getInstance().cleanSelectorData();
        }
    }

    @Test
    void disabledRuleDropsCachedHandleAndClosesBothPeersDuringGrace() throws Exception {
        start(Duration.ofMinutes(1), 1);
        publish(echo("old"));
        Client first = connect();
        first.echo("a", "old:a");
        publish(echo("new"));
        assertEquals(1, snapshot().retiring());
        String key = CacheKeyUtils.INST.getKey(rule);
        assertNotNull(WebSocketPluginDataHandler.CACHED_HANDLE.get().obtainHandle(key));
        handler.handlerRule(RuleData.builder().selectorId(selector.getId()).id(rule.getId()).enabled(false).build());
        assertNull(WebSocketPluginDataHandler.CACHED_HANDLE.get().obtainHandle(key));
        assertClosed(first);
        assertUnavailable();
        assertEquals(1, connections.get());
    }

    @Test
    void ruleDeletionInterruptsGraceAndRejectsAStaleMatch() throws Exception {
        start(Duration.ofMinutes(1), 1);
        publish(echo("old"));
        Client first = connect();
        first.echo("a", "old:a");
        publish(echo("new"));
        assertEquals(1, snapshot().retiring());
        handler.removeRule(RuleData.builder().selectorId(selector.getId()).id(rule.getId()).build());
        assertClosed(first);
        assertUnavailable();
        assertEquals(1, connections.get());
    }

    @Test
    void pendingHandshakeCountsTowardCapacityAndIsCancelledOnWithdrawal() throws Exception {
        start(Duration.ofMinutes(1), 1);
        CompletableFuture<Void> disconnected = new CompletableFuture<>();
        DisposableServer pending = server().handle((request, response) -> {
            request.withConnection(connection -> connection.onDispose(() -> disconnected.complete(null)));
            connections.incrementAndGet();
            return Mono.never();
        }).bindNow(TIMEOUT);
        servers.add(pending);
        publish(pending);
        final CompletableFuture<WebSocket> first = http.newWebSocketBuilder().buildAsync(gateway, new Client());
        await().until(() -> connections.get() == 1);
        assertUnavailable();
        handler.removeRule(rule);
        assertEquals(503, status(assertThrows(ExecutionException.class, () -> first.get(10, TimeUnit.SECONDS))));
        disconnected.get(10, TimeUnit.SECONDS);
        assertEquals(1, connections.get());
        handler.handlerRule(rule);
        publish(echo("new"));
        connect().echo("a", "new:a");
    }

    private void assertUnavailable() {
        assertEquals(503, status(assertThrows(ExecutionException.class, this::connect)));
    }

    private int status(final ExecutionException error) {
        return ((WebSocketHandshakeException) error.getCause()).getResponse().statusCode();
    }

    private void assertClosed(final Client client) throws Exception {
        assertEquals(1001, client.close.get(10, TimeUnit.SECONDS));
        assertEquals(1001, upstreamClose.get(10, TimeUnit.SECONDS));
        await().until(() -> snapshot().retiring() == 0 && GatewayRuntimeMetrics.getActiveWebSocketStreams() == 0);
    }

    private StreamRetirementMetrics.Snapshot snapshot() {
        List<StreamRetirementMetrics.Snapshot> snapshots = StreamRetirementMetrics.WEB_SOCKET.snapshots();
        assertEquals(1, snapshots.size());
        return snapshots.get(0);
    }

    private void start(final Duration grace, final int capacity) {
        GatewayRuntimeMetrics.setTrackingEnabled(true);
        retirement = new WebSocketSessionRetirement(grace, capacity);
        handler = new WebSocketPluginDataHandler(retirement);
        discovery = new WebSocketUpstreamDataHandler(retirement);
        handler.handlerPlugin(PluginData.builder().enabled(true).build());
        handler.handlerSelector(selector);
        handler.handlerRule(rule);
        WebSocketPlugin plugin = new WebSocketPlugin(new ReactorNettyWebSocketClient(),
                new HandshakeWebSocketService(new ReactorNettyRequestUpgradeStrategy()), retirement);
        DisposableServer proxy = server().handle(new ReactorHttpHandlerAdapter(WebHttpHandlerBuilder.webHandler(exchange -> {
            ShenyuContext context = new ShenyuContext();
            context.setRealUrl("/socket");
            exchange.getAttributes().put(Constants.CONTEXT, context);
            return plugin.doExecute(exchange, ignored -> Mono.error(new AssertionError("Plugin skipped")), selector, rule);
        }).build())).bindNow(TIMEOUT);
        servers.add(proxy);
        gateway = URI.create("ws://127.0.0.1:" + proxy.port() + "/socket");
    }

    private HttpServer server() {
        return HttpServer.create().host("127.0.0.1").port(0);
    }

    private DisposableServer echo(final String name) {
        DisposableServer upstream = server().route(routes -> routes.ws("/socket", (in, out) -> {
            connections.incrementAndGet();
            return Mono.when(in.receiveCloseStatus().doOnNext(status -> upstreamClose.complete(status.code())),
                    out.sendString(in.receive().asString().map(text -> name + ":" + text)));
        })).bindNow(TIMEOUT);
        servers.add(upstream);
        return upstream;
    }

    private void publish(final DisposableServer upstream) {
        DiscoverySyncData data = new DiscoverySyncData();
        data.setSelectorId(selector.getId());
        data.setUpstreamDataList(List.of(DiscoveryUpstreamData.builder().protocol("ws://").url("127.0.0.1:" + upstream.port())
                .props("{\"healthCheckEnabled\":false}").weight(1).status(0).build()));
        discovery.handlerDiscoveryUpstreamData(data);
    }

    private Client connect() throws Exception {
        Client client = new Client();
        client.socket = http.newWebSocketBuilder().buildAsync(gateway, client).get(10, TimeUnit.SECONDS);
        clients.add(client.socket);
        return client;
    }

    private static final class Client implements WebSocket.Listener {

        private final BlockingQueue<String> received = new LinkedBlockingQueue<>();

        private final CompletableFuture<Integer> close = new CompletableFuture<>();

        private WebSocket socket;

        @Override
        public CompletionStage<?> onText(final WebSocket webSocket, final CharSequence data, final boolean last) {
            received.add(data.toString());
            webSocket.request(1);
            return null;
        }

        @Override
        public CompletionStage<?> onClose(final WebSocket webSocket, final int statusCode, final String reason) {
            close.complete(statusCode);
            return null;
        }

        private void echo(final String text, final String expected) throws Exception {
            socket.sendText(text, true).get(10, TimeUnit.SECONDS);
            assertEquals(expected, received.poll(10, TimeUnit.SECONDS));
        }
    }
}

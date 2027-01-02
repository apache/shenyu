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

package org.apache.shenyu.plugin.mcp.server;

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.mcp.server.handler.McpServerPluginDataHandler;
import org.apache.shenyu.plugin.mcp.server.handler.McpSessionRetirement;
import org.apache.shenyu.plugin.mcp.server.holder.ShenyuMcpExchangeHolder;
import org.apache.shenyu.plugin.mcp.server.manager.ShenyuMcpServerManager;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.http.codec.ServerCodecConfigurer;
import org.springframework.http.server.reactive.ReactorHttpHandlerAdapter;
import org.springframework.web.reactive.function.client.WebClient;
import org.springframework.web.server.adapter.WebHttpHandlerBuilder;
import reactor.core.Disposable;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.netty.DisposableServer;
import reactor.netty.http.server.HttpServer;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Real loopback HTTP/SSE tests for {@link McpSessionRetirement} across {@link McpServerPlugin},
 * {@link McpServerPluginDataHandler}, and {@link ShenyuMcpServerManager}.
 */
class McpServerRetirementHttpTest {

    private static final Duration TIMEOUT = Duration.ofSeconds(10);

    private static final String INITIALIZE_BODY = "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\","
            + "\"params\":{\"protocolVersion\":\"2025-03-26\",\"capabilities\":{},\"clientInfo\":{\"name\":\"test\",\"version\":\"1\"}}}";

    private static final String INITIALIZED_NOTIFICATION_BODY = "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}";

    private static final String CALL_TOOL_BODY = "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/call\","
            + "\"params\":{\"name\":\"echoTool\",\"arguments\":{}}}";

    @AfterEach
    void cleanHolders() {
        ShenyuMcpExchangeHolder.clear();
        McpServerPluginDataHandler.CACHED_SERVER.get().getAllCache().clear();
        McpServerPluginDataHandler.CACHED_TOOL.get().getAllCache().clear();
    }

    @Test
    void endpointReplacementRoutesNewSseConnectionsImmediatelyWhileInFlightToolFinishesWithinGrace() throws Exception {
        Sinks.Empty<Void> releaseTool = Sinks.empty();
        try (McpSessionRetirement retirement = new McpSessionRetirement(Duration.ofMinutes(1), 4);
             Probe probe = new Probe(releaseTool.asMono(), retirement)) {
            CountDownLatch toolCompleted = new CountDownLatch(1);
            AtomicReference<String> oldSessionId = new AtomicReference<>();
            StepVerifier.create(probe.sseEvents())
                    .assertNext(endpoint -> {
                        assertTrue(endpoint.contains("/message?sessionId="));
                        oldSessionId.set(extractSessionId(endpoint));
                    })
                    .then(() -> probe.initializeSseSession("/message", oldSessionId.get()))
                    .expectNextMatches(event -> event.contains("\"id\":1"))
                    .then(() -> {
                        Disposable inFlightMessage = probe.postMessage("/message", oldSessionId.get(), CALL_TOOL_BODY)
                                .doFinally(signal -> toolCompleted.countDown())
                                .subscribe();
                        try {
                            assertTrue(probe.awaitToolStarted());
                            probe.publishSelector("/rpc");
                            assertTrue(retirement.snapshot().retiring() >= 1);
                            assertTrue(retirement.snapshot().remainingMillis() > 0);
                            String replacementEndpoint = probe.sseEvents().next().block(TIMEOUT);
                            assertNotNull(replacementEndpoint);
                            assertTrue(replacementEndpoint.contains("/rpc?sessionId="));
                            releaseTool.tryEmitEmpty();
                            assertTrue(awaitLatch(toolCompleted));
                        } finally {
                            inFlightMessage.dispose();
                        }
                    })
                    .thenConsumeWhile(event -> !event.contains("\"id\":2"))
                    .expectNextMatches(event -> event.contains("\"id\":2"))
                    .expectComplete()
                    .verify(TIMEOUT);
            assertEquals(1, probe.toolCalls());
            await().atMost(TIMEOUT).until(() -> retirement.size() == 0 && retirement.retiringServerCount() == 0);
        }
    }

    @Test
    void repeatedReloadDoesNotExtendGraceAndExpiryCancelsHungToolAndClosesSseSession() {
        try (McpSessionRetirement retirement = new McpSessionRetirement(Duration.ofMillis(600), 2);
             Probe probe = new Probe(Mono.never(), retirement)) {
            AtomicReference<String> sessionId = new AtomicReference<>();
            Disposable[] inFlight = new Disposable[1];
            try {
                StepVerifier.create(probe.sseEvents())
                        .assertNext(endpoint -> sessionId.set(extractSessionId(endpoint)))
                        .then(() -> probe.initializeSseSession("/message", sessionId.get()))
                        .expectNextMatches(event -> event.contains("\"id\":1"))
                        .then(() -> {
                            inFlight[0] = probe.postMessage("/message", sessionId.get(), CALL_TOOL_BODY).subscribe();
                            assertTrue(probe.awaitToolStarted());
                            probe.publishRule("v2");
                            assertEquals(1, retirement.snapshot().retiring());
                        })
                        .thenConsumeWhile(event -> event.contains("notifications/tools/list_changed"))
                        .expectNoEvent(Duration.ofMillis(150))
                        .then(() -> {
                            final long remaining = retirement.snapshot().remainingMillis();
                            assertTrue(remaining > 0);
                            probe.publishRule("v3");
                            assertEquals(1, retirement.snapshot().retiring());
                            assertTrue(retirement.snapshot().remainingMillis() <= remaining);
                        })
                        .thenConsumeWhile(event -> event.contains("notifications/tools/list_changed"))
                        .expectComplete()
                        .verify(TIMEOUT);
            } finally {
                if (Objects.nonNull(inFlight[0])) {
                    inFlight[0].dispose();
                }
            }
            assertTrue(probe.awaitToolCancelled());
            assertEquals(1, probe.toolCalls());
            assertNull(ShenyuMcpExchangeHolder.get(sessionId.get()));
            await().atMost(TIMEOUT).until(() -> retirement.size() == 0 && retirement.retiringServerCount() == 0);
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {
        "selector-delete",
        "selector-disable",
        "plugin-disable",
        "plugin-absent",
        "rule-delete",
        "rule-disable"
    })
    void explicitWithdrawalImmediatelyClosesLiveSseSessionEvenDuringGrace(final String withdrawal) {
        try (McpSessionRetirement retirement = new McpSessionRetirement(Duration.ofMinutes(1), 2);
             Probe probe = new Probe(Mono.never(), retirement)) {
            AtomicReference<String> sessionId = new AtomicReference<>();
            StepVerifier.create(probe.sseEvents())
                    .assertNext(endpoint -> sessionId.set(extractSessionId(endpoint)))
                    .then(() -> {
                        probe.publishRule("v2");
                        assertEquals(1, retirement.snapshot().retiring());
                        probe.withdraw(withdrawal);
                    })
                    .thenConsumeWhile(event -> event.contains("notifications/tools/list_changed"))
                    .expectComplete()
                    .verify(TIMEOUT);
            assertNull(ShenyuMcpExchangeHolder.get(sessionId.get()));
            await().atMost(TIMEOUT).until(() -> retirement.size() == 0 && retirement.retiringServerCount() == 0);
        }
    }

    @Test
    void streamableHttpCapacityRejectsOverflowAndWithdrawalReturns503WithoutReplay() {
        try (McpSessionRetirement retirement = new McpSessionRetirement(Duration.ofMinutes(1), 1);
             Probe probe = new Probe(Mono.never(), retirement)) {
            ResponseEntity<String> initResponse = probe.postStreamable(INITIALIZE_BODY, null).block(TIMEOUT);
            assertNotNull(initResponse);
            assertEquals(HttpStatus.OK, initResponse.getStatusCode());

            StepVerifier.create(probe.postStreamable(CALL_TOOL_BODY, "streamable-client-1"))
                    .then(() -> {
                        assertTrue(probe.awaitToolStarted());
                        ResponseEntity<String> overflow = probe.postStreamable(INITIALIZE_BODY, null).block(TIMEOUT);
                        assertNotNull(overflow);
                        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, overflow.getStatusCode());
                        probe.withdraw("selector-delete");
                    })
                    .assertNext(response -> assertEquals(HttpStatus.SERVICE_UNAVAILABLE, response.getStatusCode()))
                    .expectComplete()
                    .verify(TIMEOUT);
            assertTrue(probe.awaitToolCancelled());
            assertEquals(1, probe.toolCalls());
            await().atMost(TIMEOUT).until(() -> retirement.size() == 0 && retirement.retiringServerCount() == 0);
        }
    }

    @Test
    void downstreamSseDisconnectDuringGraceReleasesTrackingAndSessionState() {
        try (McpSessionRetirement retirement = new McpSessionRetirement(Duration.ofMinutes(1), 1);
             Probe probe = new Probe(Mono.empty(), retirement)) {
            AtomicReference<String> sessionId = new AtomicReference<>();
            StepVerifier.create(probe.sseEvents())
                    .assertNext(endpoint -> sessionId.set(extractSessionId(endpoint)))
                    .then(() -> {
                        probe.publishRule("v2");
                        assertEquals(1, retirement.snapshot().retiring());
                    })
                    .expectNextMatches(event -> event.contains("notifications/tools/list_changed"))
                    .thenCancel()
                    .verify(TIMEOUT);
            await().atMost(TIMEOUT).until(() -> retirement.size() == 0 && Objects.isNull(ShenyuMcpExchangeHolder.get(sessionId.get())));
        }
    }

    @Test
    void identicalReplayLeavesLiveSseSessionOpen() {
        try (McpSessionRetirement retirement = new McpSessionRetirement(Duration.ZERO, 2);
             Probe probe = new Probe(Mono.empty(), retirement)) {
            StepVerifier.create(probe.sseEvents())
                    .assertNext(endpoint -> assertTrue(endpoint.contains("/message?sessionId=")))
                    .then(() -> {
                        probe.replayCurrentConfig();
                        assertEquals(0, retirement.snapshot().retiring());
                        assertEquals(1, retirement.size());
                    })
                    .expectNoEvent(Duration.ofMillis(150))
                    .thenCancel()
                    .verify(TIMEOUT);
            await().atMost(TIMEOUT).until(() -> retirement.size() == 0);
        }
    }

    private static String extractSessionId(final String endpoint) {
        int index = endpoint.indexOf("sessionId=");
        assertTrue(index >= 0, "Expected sessionId in endpoint: " + endpoint);
        return endpoint.substring(index + "sessionId=".length()).trim();
    }

    private static boolean awaitLatch(final CountDownLatch latch) {
        try {
            return latch.await(TIMEOUT.toMillis(), TimeUnit.MILLISECONDS);
        } catch (InterruptedException ex) {
            Thread.currentThread().interrupt();
            return false;
        }
    }

    /**
     * Real loopback MCP Server gateway fixture using Reactor Netty, WebFlux, McpServerPlugin,
     * McpServerPluginDataHandler, and ShenyuMcpServerManager.
     */
    private static final class Probe implements AutoCloseable {

        private static final AtomicInteger SEQUENCE = new AtomicInteger();

        private static final String NAMESPACE = Constants.SYS_DEFAULT_NAMESPACE_ID;

        private final String basePath;

        private final String selectorId;

        private final ShenyuMcpServerManager manager;

        private final McpServerPluginDataHandler handler;

        private final DisposableServer gateway;

        private final AtomicInteger toolCalls = new AtomicInteger();

        private final CountDownLatch toolStarted = new CountDownLatch(1);

        private final CountDownLatch toolCancelled = new CountDownLatch(1);

        private volatile SelectorData selector;

        private volatile RuleData rule;

        Probe(final Mono<Void> toolDelay, final McpSessionRetirement retirement) {
            int id = SEQUENCE.incrementAndGet();
            this.basePath = "/mcp-retire-" + id;
            this.selectorId = "mcp-sel-" + id;
            this.manager = new ShenyuMcpServerManager();
            this.handler = new McpServerPluginDataHandler(manager, retirement);
            publishSelector("/message");
            publishRule("v1");

            McpServerPlugin plugin = new McpServerPlugin(manager, ServerCodecConfigurer.create().getReaders(), null, retirement);
            ShenyuPluginChain downstreamChain = exchange -> {
                if (Boolean.TRUE.equals(exchange.getAttribute("MCP_TOOL_CALL"))) {
                    toolCalls.incrementAndGet();
                    toolStarted.countDown();
                    return toolDelay
                            .doOnCancel(toolCancelled::countDown)
                            .then(Mono.defer(() -> {
                                exchange.getResponse().setStatusCode(HttpStatus.OK);
                                byte[] bytes = "{\"ok\":true}".getBytes(StandardCharsets.UTF_8);
                                return exchange.getResponse().writeWith(Mono.just(exchange.getResponse().bufferFactory().wrap(bytes)));
                            }));
                }
                return Mono.empty();
            };

            ReactorHttpHandlerAdapter adapter = new ReactorHttpHandlerAdapter(
                    WebHttpHandlerBuilder.webHandler(exchange -> {
                        ShenyuContext context = new ShenyuContext();
                        context.setRpcType(RpcTypeEnum.HTTP.getName());
                        context.setPath(exchange.getRequest().getURI().getRawPath());
                        context.setRealUrl(exchange.getRequest().getURI().getRawPath());
                        context.setHttpMethod(exchange.getRequest().getMethod().name());
                        exchange.getAttributes().put(Constants.CONTEXT, context);
                        return plugin.doExecute(exchange, downstreamChain, selector, rule);
                    }).build());
            this.gateway = HttpServer.create().host("127.0.0.1").port(0).handle(adapter).bindNow();
        }

        void publishSelector(final String messageEndpoint) {
            ConditionData condition = new ConditionData();
            condition.setParamType(ParamTypeEnum.URI.getName());
            condition.setOperator("match");
            condition.setParamName("/");
            condition.setParamValue(basePath + "/**");
            SelectorData updated = SelectorData.builder()
                    .id(selectorId)
                    .namespaceId(NAMESPACE)
                    .pluginName(PluginEnum.MCP_SERVER.getName())
                    .type(1)
                    .matchMode(0)
                    .continued(true)
                    .sort(1)
                    .enabled(true)
                    .handle("{\"messageEndpoint\":\"" + messageEndpoint + "\"}")
                    .conditionList(List.of(condition))
                    .build();
            this.selector = updated;
            handler.handlerSelector(updated);
        }

        void publishRule(final String version) {
            String toolHandle = "{\"name\":\"echoTool\",\"description\":\"Tool " + version + "\","
                    + "\"requestConfig\":\"{\\\"requestTemplate\\\":{\\\"url\\\":\\\"/api/echo\\\",\\\"method\\\":\\\"GET\\\"},"
                    + "\\\"argsPosition\\\":{}}\",\"parameters\":[]}";
            RuleData updated = RuleData.builder()
                    .id("rule-" + selectorId)
                    .selectorId(selectorId)
                    .namespaceId(NAMESPACE)
                    .pluginName(PluginEnum.MCP_SERVER.getName())
                    .name("echoTool")
                    .matchMode(0)
                    .sort(1)
                    .enabled(true)
                    .handle(toolHandle)
                    .conditionDataList(List.of())
                    .build();
            this.rule = updated;
            handler.handlerRule(updated);
        }

        void replayCurrentConfig() {
            handler.handlerPlugin(PluginData.builder().namespaceId(NAMESPACE).name(PluginEnum.MCP_SERVER.getName())
                    .enabled(true).config("").build());
            handler.handlerSelector(selector);
            handler.handlerRule(rule);
        }

        void withdraw(final String action) {
            switch (action) {
                case "selector-delete" -> handler.removeSelector(selector);
                case "selector-disable" -> handler.handlerSelector(SelectorData.builder()
                        .id(selectorId)
                        .namespaceId(NAMESPACE)
                        .pluginName(PluginEnum.MCP_SERVER.getName())
                        .enabled(false)
                        .conditionList(selector.getConditionList())
                        .handle(selector.getHandle())
                        .build());
                case "plugin-disable" -> handler.handlerPlugin(PluginData.builder()
                        .namespaceId(NAMESPACE).name(PluginEnum.MCP_SERVER.getName()).enabled(false).build());
                case "plugin-absent" -> handler.onPluginSnapshotAbsent(NAMESPACE);
                case "rule-delete" -> handler.removeRule(rule);
                case "rule-disable" -> handler.handlerRule(RuleData.builder()
                        .id(rule.getId())
                        .selectorId(selectorId)
                        .namespaceId(NAMESPACE)
                        .pluginName(PluginEnum.MCP_SERVER.getName())
                        .name(rule.getName())
                        .enabled(false)
                        .handle(rule.getHandle())
                        .build());
                default -> throw new IllegalArgumentException("Unknown withdrawal: " + action);
            }
        }

        Flux<String> sseEvents() {
            return WebClient.create()
                    .get()
                    .uri("http://127.0.0.1:" + gateway.port() + basePath + "/sse")
                    .retrieve()
                    .bodyToFlux(String.class);
        }

        Mono<ResponseEntity<String>> postMessage(final String messageEndpoint, final String sessionId, final String body) {
            return WebClient.create()
                    .post()
                    .uri("http://127.0.0.1:" + gateway.port() + basePath + messageEndpoint + "?sessionId=" + sessionId)
                    .contentType(MediaType.APPLICATION_JSON)
                    .bodyValue(body)
                    .exchangeToMono(response -> response.toEntity(String.class));
        }

        void initializeSseSession(final String messageEndpoint, final String sessionId) {
            ResponseEntity<String> init = postMessage(messageEndpoint, sessionId, INITIALIZE_BODY).block(TIMEOUT);
            assertNotNull(init);
            assertEquals(HttpStatus.OK, init.getStatusCode());
            ResponseEntity<String> notified = postMessage(messageEndpoint, sessionId, INITIALIZED_NOTIFICATION_BODY).block(TIMEOUT);
            assertNotNull(notified);
            assertEquals(HttpStatus.OK, notified.getStatusCode());
        }

        Mono<ResponseEntity<String>> postStreamable(final String body, final String sessionId) {
            WebClient.RequestBodySpec request = WebClient.create()
                    .post()
                    .uri("http://127.0.0.1:" + gateway.port() + basePath + "/streamablehttp")
                    .contentType(MediaType.APPLICATION_JSON);
            if (Objects.nonNull(sessionId)) {
                request = request.header("Mcp-Session-Id", sessionId);
            }
            return request.bodyValue(body).exchangeToMono(response -> response.toEntity(String.class));
        }

        int toolCalls() {
            return toolCalls.get();
        }

        boolean awaitToolStarted() {
            return awaitLatch(toolStarted);
        }

        boolean awaitToolCancelled() {
            return awaitLatch(toolCancelled);
        }

        @Override
        public void close() {
            gateway.disposeNow();
            manager.close();
        }
    }
}

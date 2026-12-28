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

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.mcp.server.handler.McpServerPluginDataHandler;
import org.apache.shenyu.plugin.mcp.server.holder.ShenyuMcpExchangeHolder;
import org.apache.shenyu.plugin.mcp.server.manager.ShenyuMcpServerManager;
import org.apache.shenyu.plugin.mcp.server.transport.McpOriginPolicy;
import org.apache.shenyu.plugin.mcp.server.transport.McpSessionPolicy;
import org.apache.shenyu.plugin.mcp.server.model.ShenyuMcpServer;
import org.apache.shenyu.plugin.mcp.server.transport.ShenyuSseServerTransportProvider;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseCookie;
import org.springframework.http.codec.HttpMessageReader;
import org.springframework.http.server.reactive.ServerHttpRequest;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.web.reactive.function.server.HandlerStrategies;
import org.springframework.web.reactive.function.server.ServerRequest;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.Collections;
import java.util.List;
import java.util.Locale;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicReference;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link McpServerPlugin}.
 */
@ExtendWith(MockitoExtension.class)
class McpServerPluginTest {

    @Mock
    private ShenyuMcpServerManager shenyuMcpServerManager;

    @Mock
    private List<HttpMessageReader<?>> messageReaders;

    @Mock
    private ServerWebExchange exchange;

    @Mock
    private ShenyuPluginChain chain;

    @Mock
    private ServerHttpRequest request;

    @Mock
    private SelectorData selector;

    @Mock
    private RuleData rule;

    @Mock
    private ShenyuContext shenyuContext;

    private McpServerPlugin mcpServerPlugin;

    @BeforeEach
    void setUp() {
        mcpServerPlugin = new McpServerPlugin(shenyuMcpServerManager, messageReaders);
    }

    @AfterEach
    void tearDown() {
        ShenyuMcpExchangeHolder.clear();
    }

    @Test
    void testNamed() {
        assertEquals(PluginEnum.MCP_SERVER.getName(), mcpServerPlugin.named());
    }

    @Test
    void testGetOrder() {
        assertEquals(PluginEnum.MCP_SERVER.getCode(), mcpServerPlugin.getOrder());
    }

    @Test
    void testSkipWithMcpToolCall() {
        when(exchange.getAttribute("MCP_TOOL_CALL")).thenReturn(true);
        assertTrue(mcpServerPlugin.skip(exchange));
    }

    @Test
    void testSkipWithNonHttpRpcType() {
        when(exchange.getAttribute("MCP_TOOL_CALL")).thenReturn(null);
        when(exchange.getAttribute(Constants.CONTEXT)).thenReturn(shenyuContext);
        when(shenyuContext.getRpcType()).thenReturn(RpcTypeEnum.DUBBO.getName());
        
        assertTrue(mcpServerPlugin.skip(exchange));
    }

    @Test
    void testSkipWithHttpRpcType() {
        when(exchange.getAttribute("MCP_TOOL_CALL")).thenReturn(null);
        when(exchange.getAttribute(Constants.CONTEXT)).thenReturn(shenyuContext);
        when(shenyuContext.getRpcType()).thenReturn(RpcTypeEnum.HTTP.getName());
        
        assertFalse(mcpServerPlugin.skip(exchange));
    }

    @Test
    void testDoExecuteWhenCannotRoute() {
        when(selector.getId()).thenReturn("selector-1");
        when(exchange.getAttribute(Constants.CONTEXT)).thenReturn(shenyuContext);
        when(exchange.getRequest()).thenReturn(request);
        when(request.getURI()).thenReturn(URI.create("http://localhost:8080/test"));
        when(shenyuMcpServerManager.canRoute(anyString())).thenReturn(false);
        when(chain.execute(exchange)).thenReturn(Mono.empty());

        StepVerifier.create(mcpServerPlugin.doExecute(exchange, chain, selector, rule))
                .verifyComplete();
    }

    @Test
    void testDoExecuteWhenCanRoute() {
        when(selector.getId()).thenReturn("selector-1");
        when(exchange.getAttribute(Constants.CONTEXT)).thenReturn(shenyuContext);
        when(exchange.getRequest()).thenReturn(request);
        when(request.getURI()).thenReturn(URI.create("http://localhost:8080/mcp/sse"));
        when(shenyuMcpServerManager.canRoute(anyString())).thenReturn(false);
        when(chain.execute(exchange)).thenReturn(Mono.empty());

        StepVerifier.create(mcpServerPlugin.doExecute(exchange, chain, selector, rule))
                .verifyComplete();
    }

    @Test
    void testGetRawPath() {
        when(exchange.getRequest()).thenReturn(request);
        when(request.getURI()).thenReturn(URI.create("http://localhost:8080/test/path"));
        
        String rawPath = mcpServerPlugin.getRawPath(exchange);
        assertEquals("/test/path", rawPath);
    }

    @Test
    void testMessageResponseIsEscapedAndUtf8Encoded() throws Exception {
        final String message = "quoted \"value\" with slash \\ and 中文\nnext";

        final byte[] response = ReflectionTestUtils.invokeMethod(mcpServerPlugin, "serializeMessageResponse", message);
        final JsonNode json = new ObjectMapper().readTree(new String(response, StandardCharsets.UTF_8));

        assertEquals(message, json.get("message").asText());
    }

    @Test
    void rejectsOriginsBeforeSseOrStreamableSessionHandling() {
        try (ShenyuMcpServerManager manager = inspectorManager()) {
            McpServerPlugin plugin = new McpServerPlugin(manager, HandlerStrategies.withDefaults().messageReaders());
            for (MockServerHttpRequest request : List.of(
                    MockServerHttpRequest.get("/mcp").header("Origin", "null").build(),
                    MockServerHttpRequest.post("/mcp/rpc").header("Origin", "http://untrusted.example").build(),
                    MockServerHttpRequest.post("/mcp/streamablehttp").header("Origin", "http://localhost:6274", "http://localhost:6274").build(),
                    MockServerHttpRequest.options("/mcp/streamablehttp").header("Origin", "http://localhost:6274/").build())) {
                MockServerWebExchange exchange = MockServerWebExchange.from(request);
                exchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
                exchange.getResponse().getHeaders().setAccessControlAllowOrigin("http://untrusted.example");
                StepVerifier.create(plugin.doExecute(exchange, chain, selector, rule)).verifyComplete();
                assertEquals(HttpStatus.FORBIDDEN, exchange.getResponse().getStatusCode());
                assertNull(exchange.getResponse().getHeaders().getAccessControlAllowOrigin());
            }
        }
    }

    private ShenyuMcpServerManager inspectorManager() {
        ShenyuMcpServerManager manager = new ShenyuMcpServerManager(null, McpSessionPolicy.unlimited(),
                new McpOriginPolicy(Set.of("http://localhost:6274")));
        manager.getOrCreateMcpServerTransport("/mcp", "/rpc");
        manager.getOrCreateStreamableHttpTransport("/mcp/streamablehttp");
        return manager;
    }

    @Test
    void testPreflightWithConfiguredAllowHeaders() {
        try (ShenyuMcpServerManager manager = inspectorManager()) {
            final McpServerPlugin plugin = new McpServerPlugin(manager,
                    HandlerStrategies.withDefaults().messageReaders(), "Content-Type, XRequest, Authorization");
            final MockServerWebExchange webExchange = MockServerWebExchange.from(MockServerHttpRequest
                    .options("/mcp/streamablehttp")
                    .header("Origin", "http://localhost:6274")
                    .header("Access-Control-Request-Headers", "xrequest, authorization")
                    .build());
            webExchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
            webExchange.getResponse().getHeaders().setVary(List.of("Accept-Encoding"));

            StepVerifier.create(plugin.doExecute(webExchange, chain, selector, rule))
                    .verifyComplete();

            assertEquals(HttpStatus.OK, webExchange.getResponse().getStatusCode());
            assertEquals("http://localhost:6274",
                    webExchange.getResponse().getHeaders().getFirst("Access-Control-Allow-Origin"));
            assertEquals("POST, OPTIONS",
                    webExchange.getResponse().getHeaders().getFirst("Access-Control-Allow-Methods"));
            assertEquals("Content-Type, XRequest, Authorization",
                    webExchange.getResponse().getHeaders().getFirst("Access-Control-Allow-Headers"));
            assertTrue(webExchange.getResponse().getHeaders().getVary().contains("Accept-Encoding"));
            assertTrue(webExchange.getResponse().getHeaders().getVary().contains("Origin"));
            assertTrue(webExchange.getResponse().getHeaders().getVary().contains("Access-Control-Request-Headers"));
        }
    }

    @Test
    void testPreflightWithFallbackAllowHeaders() {
        try (ShenyuMcpServerManager manager = inspectorManager()) {
            final McpServerPlugin plugin = new McpServerPlugin(manager,
                    HandlerStrategies.withDefaults().messageReaders());
            final MockServerWebExchange webExchange = MockServerWebExchange.from(MockServerHttpRequest
                    .options("/mcp/streamablehttp")
                    .header("Origin", "http://localhost:6274")
                    .header("Access-Control-Request-Headers", "xrequest")
                    .build());
            webExchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());

            StepVerifier.create(plugin.doExecute(webExchange, chain, selector, rule))
                    .verifyComplete();

            final String allowHeaders = webExchange.getResponse().getHeaders().getFirst("Access-Control-Allow-Headers");
            assertTrue(allowHeaders.toLowerCase(Locale.ROOT).contains("xrequest"));
        }
    }

    /**
     * #8045: with a custom message endpoint, the SSE connect and the subsequent
     * JSON-RPC POST must share the same server/session, and no extra shared
     * server may be created for the endpoint path.
     */
    @Test
    void testCustomMessageEndpointKeepsSseSessionOnTheSameServer() {
        final ShenyuMcpServerManager manager = new ShenyuMcpServerManager();
        final McpServerPlugin plugin = new McpServerPlugin(manager,
                HandlerStrategies.withDefaults().messageReaders());
        final ShenyuMcpServer server = new ShenyuMcpServer();
        server.setPath("/mcp");
        server.setMessageEndpoint("/rpc");
        McpServerPluginDataHandler.CACHED_SERVER.get().cachedHandle("selector-1", server);
        when(selector.getId()).thenReturn("selector-1");

        // SSE connect on the canonical server path: the transport advertises /rpc?sessionId=...
        final ShenyuSseServerTransportProvider transport = manager.getOrCreateMcpServerTransport("/mcp", "/rpc");
        final ServerWebExchange sseExchange = MockServerWebExchange.from(MockServerHttpRequest
                .get("/mcp").build());
        final AtomicReference<String> sessionId = new AtomicReference<>();
        final Disposable sseConnection = transport.createSseFlux(
                        ServerRequest.create(sseExchange, HandlerStrategies.withDefaults().messageReaders()))
                .subscribe(event -> {
                    if (Objects.isNull(sessionId.get())) {
                        final Matcher matcher = Pattern.compile("sessionId=([A-Za-z0-9-]+)")
                                .matcher(String.valueOf(event.data()));
                        if (matcher.find()) {
                            sessionId.set(matcher.group(1));
                        }
                    }
                });
        try {
            await().atMost(Duration.ofSeconds(5))
                    .until(() -> Objects.nonNull(sessionId.get()));

            // the JSON-RPC POST on the custom endpoint reaches the same session
            final MockServerWebExchange messageExchange = MockServerWebExchange.from(MockServerHttpRequest
                    .post("/mcp/rpc?sessionId=" + sessionId)
                    .header("Content-Type", "application/json")
                    .body("{\"jsonrpc\":\"2.0\",\"id\":\"init-1\",\"method\":\"initialize\","
                            + "\"params\":{\"protocolVersion\":\"2025-03-26\",\"capabilities\":{},"
                            + "\"clientInfo\":{\"name\":\"test-client\",\"version\":\"1.0.0\"}}}"));
            messageExchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());

            StepVerifier.create(plugin.doExecute(messageExchange, chain, selector, rule))
                    .verifyComplete();

            // The SDK answers over SSE and completes empty; acknowledge the POST
            // without creating a fresh transport under the message endpoint.
            assertFalse(manager.hasMcpServer("/mcp/rpc"),
                    "no extra shared server may be created under the message endpoint path");
            assertEquals(HttpStatus.OK, messageExchange.getResponse().getStatusCode());
        } finally {
            sseConnection.dispose();
            McpServerPluginDataHandler.CACHED_SERVER.get().getAllCache().clear();
        }
    }

    /**
     * Unknown SSE session IDs must not retain the request exchange in the global holder.
     */
    @Test
    void testUnknownSseSessionsDoNotRetainExchanges() {
        final ShenyuMcpServerManager manager = new ShenyuMcpServerManager();
        final McpServerPlugin plugin = new McpServerPlugin(manager,
                HandlerStrategies.withDefaults().messageReaders());
        final ShenyuMcpServer server = new ShenyuMcpServer();
        server.setPath("/mcp");
        server.setMessageEndpoint("/rpc");
        McpServerPluginDataHandler.CACHED_SERVER.get().cachedHandle("selector-1", server);
        when(selector.getId()).thenReturn("selector-1");
        manager.getOrCreateMcpServerTransport("/mcp", "/rpc");

        try {
            for (int index = 0; index < 8; index++) {
                final String sessionId = "missing-session-" + index;
                final MockServerWebExchange messageExchange = MockServerWebExchange.from(MockServerHttpRequest
                        .post("/mcp/rpc?sessionId=" + sessionId)
                        .header("Content-Type", "application/json")
                        .build());
                messageExchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());

                StepVerifier.create(plugin.doExecute(messageExchange, chain, selector, rule))
                        .verifyComplete();

                assertEquals(HttpStatus.NOT_FOUND, messageExchange.getResponse().getStatusCode());
                assertNull(ShenyuMcpExchangeHolder.get(sessionId));
            }
        } finally {
            McpServerPluginDataHandler.CACHED_SERVER.get().getAllCache().clear();
        }
    }

    /**
     * A selector whose handle names no message endpoint serves the default one: a JSON-RPC POST to it is
     * routed to the message endpoint, as it is for a selector which names the endpoint.
     */
    @Test
    void testSelectorHandleWithoutMessageEndpointServesTheDefaultMessageEndpoint() {
        final ShenyuMcpServerManager manager = new ShenyuMcpServerManager();
        final McpServerPlugin plugin = new McpServerPlugin(manager,
                HandlerStrategies.withDefaults().messageReaders());
        ConditionData condition = new ConditionData();
        condition.setParamType(ParamTypeEnum.URI.getName());
        condition.setParamValue("/mcp/**");
        SelectorData selectorData = new SelectorData();
        selectorData.setId("selector-default-endpoint");
        selectorData.setConditionList(Collections.singletonList(condition));
        selectorData.setHandle("{}");
        when(selector.getId()).thenReturn("selector-default-endpoint");

        try {
            new McpServerPluginDataHandler(manager).handlerSelector(selectorData);

            final MockServerWebExchange messageExchange = MockServerWebExchange.from(MockServerHttpRequest
                    .post("/mcp/message?sessionId=missing-session")
                    .header("Content-Type", "application/json")
                    .build());
            messageExchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());

            StepVerifier.create(plugin.doExecute(messageExchange, chain, selector, rule))
                    .verifyComplete();

            assertEquals(HttpStatus.NOT_FOUND, messageExchange.getResponse().getStatusCode());
        } finally {
            McpServerPluginDataHandler.CACHED_SERVER.get().getAllCache().clear();
        }
    }

    /**
     * A JSON-RPC notification routed through the real plugin path must be
     * acknowledged with HTTP 202 and an empty body, not a serialized null
     * response body.
     */
    @Test
    void testStreamableHttpNotificationReturnsEmptyBodyViaPluginPath() {
        final ShenyuMcpServerManager manager = new ShenyuMcpServerManager();
        manager.getOrCreateStreamableHttpTransport("/mcp/streamablehttp");
        final McpServerPlugin plugin = new McpServerPlugin(manager,
                HandlerStrategies.withDefaults().messageReaders());

        // Initialize a session through the plugin path.
        final MockServerWebExchange initExchange = MockServerWebExchange.from(MockServerHttpRequest
                .post("/mcp/streamablehttp")
                .header("Content-Type", "application/json")
                .body("{\"jsonrpc\":\"2.0\",\"id\":\"init-1\",\"method\":\"initialize\","
                        + "\"params\":{\"protocolVersion\":\"2025-03-26\",\"capabilities\":{},"
                        + "\"clientInfo\":{\"name\":\"test-client\",\"version\":\"1.0.0\"}}}"));
        initExchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());

        StepVerifier.create(plugin.doExecute(initExchange, chain, selector, rule))
                .verifyComplete();

        assertEquals(HttpStatus.OK, initExchange.getResponse().getStatusCode());
        final String sessionId = initExchange.getResponse().getHeaders().getFirst("Mcp-Session-Id");
        assertNotNull(sessionId);

        // Send a notification on the same session through the plugin path.
        final MockServerWebExchange notificationExchange = MockServerWebExchange.from(MockServerHttpRequest
                .post("/mcp/streamablehttp")
                .header("Content-Type", "application/json")
                .header("Mcp-Session-Id", sessionId)
                .body("{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\",\"params\":{}}"));
        notificationExchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());

        StepVerifier.create(plugin.doExecute(notificationExchange, chain, selector, rule))
                .verifyComplete();

        assertEquals(HttpStatus.ACCEPTED, notificationExchange.getResponse().getStatusCode());
        assertEquals(sessionId, notificationExchange.getResponse().getHeaders().getFirst("Mcp-Session-Id"));
        assertEquals("", notificationExchange.getResponse().getBodyAsString().block());
    }

    /**
     * Regression test for SSE {@code tools/call}: downstream {@code writeWith} must use a
     * non-committing response decorator so {@code POST /message} stays uncommitted until
     * {@code handleMessageEndpoint} writes the JSON acknowledgement without backend metadata.
     */
    @Test
    void testSseToolsCallDoesNotPrematurelyCommitMessageResponse() throws Exception {
        runSseToolsCallScenario(false);
    }

    /**
     * Regression test for streaming SSE {@code tools/call}: downstream {@code writeAndFlushWith}
     * must also leave {@code POST /message} uncommitted and free of backend headers/cookies.
     */
    @Test
    void testSseToolsCallWriteAndFlushDoesNotPrematurelyCommitMessageResponse() throws Exception {
        runSseToolsCallScenario(true);
    }

    private void runSseToolsCallScenario(final boolean streamingWriteAndFlush) throws Exception {
        final ShenyuMcpServerManager manager = new ShenyuMcpServerManager();
        final McpServerPlugin plugin = new McpServerPlugin(manager,
                HandlerStrategies.withDefaults().messageReaders());
        final ShenyuMcpServer server = new ShenyuMcpServer();
        server.setPath("/mcp");
        server.setMessageEndpoint("/message");
        McpServerPluginDataHandler.CACHED_SERVER.get().cachedHandle("selector-sse-tool", server);
        when(selector.getId()).thenReturn("selector-sse-tool");

        final ShenyuSseServerTransportProvider transport = manager.getOrCreateMcpServerTransport("/mcp", "/message");
        manager.addTool("/mcp", "echoTool", "Echo backend response",
                "{\"requestTemplate\":{\"url\":\"/echo\",\"method\":\"GET\"},"
                        + "\"responseTemplate\":{\"body\":\"{{.msg}}\"}}",
                "{\"type\":\"object\",\"properties\":{}}");

        final ServerWebExchange sseExchange = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp").build());
        final AtomicReference<String> sessionId = new AtomicReference<>();
        final List<String> sseEvents = new CopyOnWriteArrayList<>();
        final Disposable sseConnection = subscribeSseEvents(transport, sseExchange, sessionId, sseEvents);

        try {
            await().atMost(Duration.ofSeconds(5)).until(() -> Objects.nonNull(sessionId.get()));
            assertEquals(HttpStatus.OK, postSseMessage(plugin, sessionId.get(),
                    "{\"jsonrpc\":\"2.0\",\"id\":\"init-1\",\"method\":\"initialize\","
                            + "\"params\":{\"protocolVersion\":\"2024-11-05\",\"capabilities\":{},"
                            + "\"clientInfo\":{\"name\":\"test-client\",\"version\":\"1.0.0\"}}}")
                    .getResponse().getStatusCode());
            assertEquals(HttpStatus.OK, postSseMessage(plugin, sessionId.get(),
                    "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\",\"params\":{}}")
                    .getResponse().getStatusCode());

            stubBackendToolResponse(streamingWriteAndFlush);

            final MockServerWebExchange toolCallExchange = postSseMessage(plugin, sessionId.get(),
                    "{\"jsonrpc\":\"2.0\",\"id\":\"call-1\",\"method\":\"tools/call\","
                            + "\"params\":{\"name\":\"echoTool\",\"arguments\":{}}}");

            assertSseToolAckAndResult(toolCallExchange, sseEvents);
        } finally {
            sseConnection.dispose();
            McpServerPluginDataHandler.CACHED_SERVER.get().getAllCache().clear();
        }
    }

    private Disposable subscribeSseEvents(final ShenyuSseServerTransportProvider transport,
                                          final ServerWebExchange sseExchange,
                                          final AtomicReference<String> sessionId,
                                          final List<String> sseEvents) {
        return transport.createSseFlux(
                        ServerRequest.create(sseExchange, HandlerStrategies.withDefaults().messageReaders()))
                .subscribe(event -> {
                    final String data = String.valueOf(event.data());
                    sseEvents.add(data);
                    if (Objects.isNull(sessionId.get())) {
                        final Matcher matcher = Pattern.compile("sessionId=([A-Za-z0-9-]+)").matcher(data);
                        if (matcher.find()) {
                            sessionId.set(matcher.group(1));
                        }
                    }
                });
    }

    private void stubBackendToolResponse(final boolean streamingWriteAndFlush) {
        when(chain.execute(any())).thenAnswer(invocation -> {
            final ServerWebExchange decorated = invocation.getArgument(0);
            decorated.getResponse().setStatusCode(HttpStatus.I_AM_A_TEAPOT);
            decorated.getResponse().getHeaders().set("X-Backend-Header", "leaked");
            decorated.getResponse().getHeaders().setContentLength(999L);
            decorated.getResponse().addCookie(ResponseCookie.from("backend-sid", "secret").build());
            decorated.getResponse().beforeCommit(
                    () -> Mono.error(new AssertionError("beforeCommit must not fire on caller response")));
            if (streamingWriteAndFlush) {
                return decorated.getResponse().writeAndFlushWith(Flux.just(
                        Flux.just(decorated.getResponse().bufferFactory()
                                .wrap("{\"msg\":\"po".getBytes(StandardCharsets.UTF_8))),
                        Flux.just(decorated.getResponse().bufferFactory()
                                .wrap("ng\"}".getBytes(StandardCharsets.UTF_8)))));
            }
            return decorated.getResponse().writeWith(Mono.just(decorated.getResponse().bufferFactory()
                    .wrap("{\"msg\":\"pong\"}".getBytes(StandardCharsets.UTF_8))));
        });
    }

    private void assertSseToolAckAndResult(final MockServerWebExchange toolCallExchange,
                                         final List<String> sseEvents) throws Exception {
        assertEquals(HttpStatus.OK, toolCallExchange.getResponse().getStatusCode());
        assertEquals(List.of("application/json"),
                toolCallExchange.getResponse().getHeaders().get(HttpHeaders.CONTENT_TYPE));
        assertNull(toolCallExchange.getResponse().getHeaders().getFirst("X-Backend-Header"));
        assertFalse(toolCallExchange.getResponse().getHeaders().containsHeader(HttpHeaders.CONTENT_LENGTH));
        assertFalse(toolCallExchange.getResponse().getHeaders().containsHeader(HttpHeaders.SET_COOKIE));
        assertTrue(toolCallExchange.getResponse().getCookies().isEmpty());
        final String ackBody = toolCallExchange.getResponse().getBodyAsString().block();
        final JsonNode ackJson = new ObjectMapper().readTree(ackBody);
        assertEquals("Message processed successfully", ackJson.get("message").asText());
        await().atMost(Duration.ofSeconds(5)).until(() -> sseEvents.stream()
                .anyMatch(data -> data.contains("\"id\":\"call-1\"") && data.contains("pong")));
    }

    private MockServerWebExchange postSseMessage(final McpServerPlugin plugin,
                                                 final String sessionId,
                                                 final String payload) {
        final MockServerWebExchange messageExchange = MockServerWebExchange.from(MockServerHttpRequest
                .post("/mcp/message?sessionId=" + sessionId)
                .header("Content-Type", "application/json")
                .body(payload));
        messageExchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        StepVerifier.create(plugin.doExecute(messageExchange, chain, selector, rule)).verifyComplete();
        return messageExchange;
    }
}

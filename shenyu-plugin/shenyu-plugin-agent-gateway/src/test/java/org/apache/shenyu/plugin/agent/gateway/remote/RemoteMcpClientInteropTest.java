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

package org.apache.shenyu.plugin.agent.gateway.remote;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ObjectNode;
import com.sun.net.httpserver.HttpServer;
import org.apache.shenyu.common.dto.AgentGatewayAggregationConfig.ProtocolProfile;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import reactor.adapter.JdkFlowAdapter;
import reactor.core.publisher.Flux;
import reactor.test.StepVerifier;

import java.net.InetSocketAddress;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpHeaders;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

class RemoteMcpClientInteropTest {

    private static final ObjectMapper JSON = new ObjectMapper();

    private static final Duration WAIT = Duration.ofSeconds(5);

    private static final char BOM = 0xFEFF;

    @ParameterizedTest
    @ValueSource(strings = {
        "application/json",
        "Application/JSON",
        "Application/JSON; charset=utf-8",
        "Application/JSON; charset=\"UTF-8\"",
        "text/event-stream",
        "Text/Event-Stream",
        "Text/Event-Stream; charset=UTF-8",
        "Text/Event-Stream; charset=\"utf-8\""
    })
    void legacyClientAcceptsMixedCaseMediaTypesAndHandlesCrBomSse(final String contentType) throws Exception {        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        try {
            server.createContext("/mcp", exchange -> {
                byte[] requestBytes = exchange.getRequestBody().readAllBytes();
                JsonNode request = JSON.readTree(requestBytes);
                String method = request.path("method").asText();
                if ("notifications/initialized".equals(method)) {
                    exchange.sendResponseHeaders(202, -1);
                    exchange.close();
                    return;
                }
                ObjectNode result = JSON.createObjectNode();
                String responseType = "application/json";
                boolean sse = false;
                if ("initialize".equals(method)) {                    result.put("protocolVersion", "2025-06-18");
                    result.putObject("capabilities").putObject("tools");
                    result.putObject("serverInfo").put("name", "stub").put("version", "1.0.0");
                    exchange.getResponseHeaders().set("MCP-Session-Id", "sess-1");
                } else if ("tools/list".equals(method)) {
                    result.putArray("tools").addObject().put("name", "echo").put("description", "Echo")
                            .putObject("inputSchema").put("type", "object");
                    responseType = contentType;
                    sse = responseType.toLowerCase(Locale.ROOT).startsWith("text/event-stream");
                }
                ObjectNode envelope = JSON.createObjectNode().put("jsonrpc", "2.0");
                envelope.set("id", request.get("id"));
                envelope.set("result", result);
                String bodyText = sse ? BOM + ": comment\revent: message\rdata: " + envelope + "\r\n\r" : envelope.toString();
                byte[] body = bodyText.getBytes(StandardCharsets.UTF_8);
                exchange.getResponseHeaders().set("Content-Type", responseType);
                exchange.sendResponseHeaders(200, body.length);
                exchange.getResponseBody().write(body);
                exchange.close();
            });
            server.start();
            URI uri = URI.create("http://127.0.0.1:" + server.getAddress().getPort() + "/mcp");
            RemoteServerBinding.Config target = new RemoteServerBinding.Config("orders", uri, "service/orders", "v1");
            RequestScopedMcpClient client = new RequestScopedMcpClient(
                    RemoteServerBinding.resolve(target, RemoteTransportRouteSet.parse(Set.of(uri + "=")),
                            ignored -> new RemoteServerBinding.Credential(target, "fixed-test-token")),
                    ignored -> { });
            try {
                assertEquals("2025-06-18", client.initialize().block(WAIT).protocolVersion());                assertEquals("echo", client.listTools(null).block(WAIT).tools().get(0).name());
            } finally {
                client.closeGracefully().block(WAIT);
            }
        } finally {
            server.stop(0);
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {
        "text/plain",
        "application/json-patch+json",
        "text/event-streamx",
        ";",
        "application/json;",
        "application/json; charset=iso-8859-1"
    })
    void legacyClientRejectsUnsupportedOrMalformedContentTypes(final String contentType) throws Exception {
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        try {
            server.createContext("/mcp", exchange -> {
                byte[] requestBytes = exchange.getRequestBody().readAllBytes();
                JsonNode request = JSON.readTree(requestBytes);
                String method = request.path("method").asText();
                if ("notifications/initialized".equals(method)) {
                    exchange.sendResponseHeaders(202, -1);
                    exchange.close();
                    return;
                }
                ObjectNode result = JSON.createObjectNode();
                String responseType = "application/json";
                if ("initialize".equals(method)) {
                    result.put("protocolVersion", "2025-06-18");
                    result.putObject("capabilities").putObject("tools");
                    result.putObject("serverInfo").put("name", "stub").put("version", "1.0.0");
                    exchange.getResponseHeaders().set("MCP-Session-Id", "sess-1");
                } else if ("tools/list".equals(method)) {
                    result.putArray("tools").addObject().put("name", "echo").put("description", "Echo")
                            .putObject("inputSchema").put("type", "object");
                    responseType = contentType;
                }
                ObjectNode envelope = JSON.createObjectNode().put("jsonrpc", "2.0");
                envelope.set("id", request.get("id"));
                envelope.set("result", result);
                byte[] body = envelope.toString().getBytes(StandardCharsets.UTF_8);
                exchange.getResponseHeaders().set("Content-Type", responseType);
                exchange.sendResponseHeaders(200, body.length);
                exchange.getResponseBody().write(body);
                exchange.close();
            });
            server.start();
            URI uri = URI.create("http://127.0.0.1:" + server.getAddress().getPort() + "/mcp");
            RemoteServerBinding.Config target = new RemoteServerBinding.Config("orders", uri, "service/orders", "v1");
            RequestScopedMcpClient client = new RequestScopedMcpClient(
                    RemoteServerBinding.resolve(target, RemoteTransportRouteSet.parse(Set.of(uri + "=")),
                            ignored -> new RemoteServerBinding.Credential(target, "fixed-test-token")),
                    ignored -> { });
            try {
                client.initialize().block(WAIT);
                StepVerifier.create(client.listTools(null)).expectError(IllegalArgumentException.class).verify(WAIT);
            } finally {
                client.closeGracefully().block(WAIT);
            }
        } finally {
            server.stop(0);
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {
        "application/json",
        "Application/JSON; charset=utf-8",
        "Application/JSON; charset=\"UTF-8\"",
        "Text/Event-Stream; charset=UTF-8",
        "Text/Event-Stream; charset=\"utf-8\""
    })
    void statelessClientAcceptsMixedCaseMediaTypesAndCrSse(final String contentType) {
        StatelessMcpClient client = statelessClient(List.of(contentType));
        assertEquals("2026-07-28", client.initialize().block(WAIT).protocolVersion());
        assertEquals("lookup", client.listTools(null).block(WAIT).tools().get(0).name());
        client.closeGracefully().block(WAIT);
    }

    @Test
    void statelessClientRejectsUnsupportedOrDuplicateMediaTypes() {
        for (List<String> contentTypes : List.of(
                List.of("text/plain"),
                List.of("application/json-patch+json"),
                List.of("text/event-stream2"),
                List.of("application/json;"),
                List.of("application/json; charset=iso-8859-1"),
                List.of("application/json", "application/json"))) {
            StatelessMcpClient client = statelessClient(contentTypes);
            StepVerifier.create(client.initialize()).expectError(IllegalArgumentException.class).verify(WAIT);
            client.closeGracefully().block(WAIT);
        }
    }

    private StatelessMcpClient statelessClient(final List<String> listContentTypes) {
        final String primary = listContentTypes.get(0);
        final boolean rejectAtDiscover = listContentTypes.size() != 1
                || primary.startsWith("text/plain")
                || primary.startsWith("application/json-")
                || primary.startsWith("text/event-stream2")
                || primary.endsWith(";")
                || primary.contains("iso-8859-1");
        HttpClient http = mock();
        when(http.sendAsync(any(HttpRequest.class), any(HttpResponse.BodyHandler.class))).thenAnswer(invocation -> {
            HttpRequest request = invocation.getArgument(0);
            var reader = HttpResponse.BodySubscribers.ofString(StandardCharsets.UTF_8);
            JdkFlowAdapter.flowPublisherToFlux(request.bodyPublisher().orElseThrow()).map(List::of)
                    .as(JdkFlowAdapter::publisherToFlowPublisher).subscribe(reader);
            JsonNode body = JSON.readTree(reader.getBody().toCompletableFuture().join());
            String method = body.path("method").asText();
            ObjectNode result = JSON.createObjectNode().put("resultType", "complete");
            List<String> responseTypes = listContentTypes;
            if ("server/discover".equals(method)) {
                result.putArray("supportedVersions").add("2026-07-28");
                result.putObject("capabilities").putObject("tools");
                responseTypes = rejectAtDiscover ? listContentTypes : List.of("application/json");
            } else if ("tools/list".equals(method)) {
                result.putArray("tools").addObject().put("name", "lookup").put("description", "Lookup")
                        .putObject("inputSchema").put("type", "object");
            }
            ObjectNode envelope = JSON.createObjectNode().put("jsonrpc", "2.0");
            envelope.set("id", body.get("id"));
            envelope.set("result", result);
            boolean sse = responseTypes.get(0).toLowerCase(Locale.ROOT).startsWith("text/event-stream");
            String text = sse ? BOM + ": comment\revent: message\rdata: " + envelope + "\r\n\r" : envelope.toString();
            HttpResponse.BodyHandler<byte[]> handler = invocation.getArgument(1);
            HttpHeaders headers = HttpHeaders.of(Map.of("Content-Type", responseTypes), (k, v) -> true);
            HttpResponse.ResponseInfo info = mock();
            when(info.headers()).thenReturn(headers);
            HttpResponse.BodySubscriber<byte[]> subscriber = handler.apply(info);
            Flux.just(List.of(ByteBuffer.wrap(text.getBytes(StandardCharsets.UTF_8))))
                    .as(JdkFlowAdapter::publisherToFlowPublisher).subscribe(subscriber);
            List<String> headerContentTypes = responseTypes;
            return subscriber.getBody().thenApply(payload -> {
                HttpResponse<byte[]> response = mock();
                when(response.statusCode()).thenReturn(200);
                when(response.headers()).thenReturn(HttpHeaders.of(Map.of("Content-Type", headerContentTypes), (k, v) -> true));
                when(response.body()).thenReturn(payload);
                return response;
            }).toCompletableFuture();
        });
        URI endpoint = URI.create("https://192.0.2.10:443/mcp");
        RemoteServerBinding.Config config = new RemoteServerBinding.Config("orders", endpoint, "service/orders", "v1");
        RemoteServerBinding binding = RemoteServerBinding.resolve(config, ProtocolProfile.NATIVE_2026_07_28, Set.of(endpoint),
                target -> new RemoteServerBinding.Credential(target, "service-token"));
        return new StatelessMcpClient(binding, ignored -> { }, http);
    }
}

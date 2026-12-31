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
import org.apache.shenyu.plugin.agent.gateway.AgentGatewayConstants;
import org.junit.jupiter.api.Test;

import java.net.InetSocketAddress;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;

class RequestScopedMcpClientVersionTest {

    private static final ObjectMapper JSON = new ObjectMapper();

    private static final Duration WAIT = Duration.ofSeconds(5);

    @Test
    void initializeReportsBuildVersionAndPreservesHandshakeOrder() throws Exception {
        AtomicReference<String> clientVersion = new AtomicReference<>();
        AtomicReference<String> protocolVersion = new AtomicReference<>();
        List<String> methods = new CopyOnWriteArrayList<>();
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        try {
            server.createContext("/mcp", exchange -> {
                JsonNode request = JSON.readTree(exchange.getRequestBody().readAllBytes());
                String method = request.path("method").asText();
                methods.add(method);
                if ("notifications/initialized".equals(method)) {
                    exchange.sendResponseHeaders(202, -1);
                    exchange.close();
                    return;
                }
                ObjectNode result = JSON.createObjectNode();
                if ("initialize".equals(method)) {
                    clientVersion.set(request.at("/params/clientInfo/version").asText());
                    protocolVersion.set(request.at("/params/protocolVersion").asText());
                    result.put("protocolVersion", "2025-06-18");
                    result.putObject("capabilities").putObject("tools");
                    result.putObject("serverInfo").put("name", "stub").put("version", "1.0.0");
                    exchange.getResponseHeaders().set("MCP-Session-Id", "sess-1");
                }
                ObjectNode envelope = JSON.createObjectNode().put("jsonrpc", "2.0");
                envelope.set("id", request.get("id"));
                envelope.set("result", result);
                byte[] body = envelope.toString().getBytes(StandardCharsets.UTF_8);
                exchange.getResponseHeaders().set("Content-Type", "application/json");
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
                assertEquals("2025-06-18", client.initialize().block(WAIT).protocolVersion());
                assertEquals("2025-06-18", protocolVersion.get());
                assertEquals(AgentGatewayConstants.MCP_SERVER_VERSION, clientVersion.get());
                assertNotEquals("2.7.2-SNAPSHOT", clientVersion.get());
                assertEquals(List.of("initialize", "notifications/initialized"), methods);
            } finally {
                client.closeGracefully().block(WAIT);
            }
        } finally {
            server.stop(0);
        }
    }
}
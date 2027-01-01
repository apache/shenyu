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

import com.fasterxml.jackson.databind.node.ObjectNode;
import com.sun.net.httpserver.HttpServer;
import io.modelcontextprotocol.common.McpTransportContext;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.NullAndEmptySource;
import org.junit.jupiter.params.provider.ValueSource;
import reactor.test.StepVerifier;

import java.net.InetSocketAddress;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.time.Instant;
import java.util.List;
import java.util.Locale;
import java.util.Map;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

class RemoteMcpHttpSupportTest {

    private static final String PAYLOAD = "{\"jsonrpc\":\"2.0\",\"id\":\"1\",\"result\":{\"tools\":[]}}";

    private static final char BOM = 0xFEFF;

    @ParameterizedTest
    @ValueSource(strings = {"application/json", "Application/JSON", "APPLICATION/json", "aPpLiCaTiOn/JsOn"})
    void acceptsJsonMediaTypeCaseInsensitively(final String contentType) {
        ObjectNode decoded = RemoteMcpHttpSupport.decodeEnvelope(PAYLOAD.getBytes(StandardCharsets.UTF_8), contentType, false);
        assertEquals("1", decoded.path("id").asText());
        ObjectNode strictDecoded = RemoteMcpHttpSupport.decodeEnvelope(PAYLOAD.getBytes(StandardCharsets.UTF_8), contentType, true);
        assertEquals("1", strictDecoded.path("id").asText());
    }

    @ParameterizedTest
    @ValueSource(strings = {"text/event-stream", "Text/Event-Stream", "TEXT/EVENT-STREAM", "tExT/eVeNt-StReAm"})
    void acceptsSseMediaTypeCaseInsensitively(final String contentType) {
        byte[] body = ("event: message\ndata: " + PAYLOAD + "\n\n").getBytes(StandardCharsets.UTF_8);
        assertEquals("1", RemoteMcpHttpSupport.decodeEnvelope(body, contentType, false).path("id").asText());
        assertEquals("1", RemoteMcpHttpSupport.decodeEnvelope(body, contentType, true).path("id").asText());
    }

    @ParameterizedTest
    @NullAndEmptySource
    @ValueSource(strings = {
        "text/plain",
        "application/json-patch+json",
        "application/json2",
        "text/event-stream2",
        " application/json",
        "application/json "
    })
    void rejectsUnsupportedOrNonExactMediaTypes(final String contentType) {
        byte[] body = PAYLOAD.getBytes(StandardCharsets.UTF_8);
        assertThrows(IllegalArgumentException.class, () -> RemoteMcpHttpSupport.decodeEnvelope(body, contentType, false));
        assertThrows(IllegalArgumentException.class, () -> RemoteMcpHttpSupport.decodeEnvelope(body, contentType, true));
    }

    @ParameterizedTest
    @ValueSource(strings = {"\n", "\r\n", "\r"})
    void supportsLfCrlfAndStandaloneCrSseLineEndingsForBothPaths(final String eol) {
        String stream = ": comment" + eol + "event: message" + eol + "data: " + PAYLOAD + eol + eol;
        byte[] body = stream.getBytes(StandardCharsets.UTF_8);
        ObjectNode legacy = RemoteMcpHttpSupport.decodeEnvelope(body, "text/event-stream", false);
        ObjectNode stateless = RemoteMcpHttpSupport.decodeEnvelope(body, "text/event-stream", true);
        assertEquals(legacy, stateless);
        assertEquals("1", legacy.path("id").asText());
    }

    @ParameterizedTest
    @ValueSource(strings = {"\n", "\r\n", "\r"})
    void rejectsEmptyAndMultipleFinalSseResponsesAcrossLineEndings(final String eol) {
        byte[] empty = (": only comment" + eol + eol).getBytes(StandardCharsets.UTF_8);
        assertThrows(IllegalArgumentException.class, () -> RemoteMcpHttpSupport.decodeEnvelope(empty, "text/event-stream", false));
        assertThrows(IllegalArgumentException.class, () -> RemoteMcpHttpSupport.decodeEnvelope(empty, "text/event-stream", true));

        byte[] duplicate = ("event: message" + eol + "data: " + PAYLOAD + eol + eol
                + "event: message" + eol + "data: " + PAYLOAD + eol + eol).getBytes(StandardCharsets.UTF_8);
        assertThrows(IllegalArgumentException.class, () -> RemoteMcpHttpSupport.decodeEnvelope(duplicate, "text/event-stream", false));
        assertThrows(IllegalArgumentException.class, () -> RemoteMcpHttpSupport.decodeEnvelope(duplicate, "text/event-stream", true));
    }

    @Test
    void stripsSingleLeadingBomAndHandlesMixedLineEndingsForBothPaths() {
        byte[] singleBom = (BOM + "data: " + PAYLOAD + "\r\n\r").getBytes(StandardCharsets.UTF_8);
        assertEquals("1", RemoteMcpHttpSupport.decodeEnvelope(singleBom, "text/event-stream", false).path("id").asText());
        assertEquals("1", RemoteMcpHttpSupport.decodeEnvelope(singleBom, "text/event-stream", true).path("id").asText());

        byte[] doubleBom = ("" + BOM + BOM + "data: " + PAYLOAD + "\n\n").getBytes(StandardCharsets.UTF_8);
        assertThrows(IllegalArgumentException.class, () -> RemoteMcpHttpSupport.decodeEnvelope(doubleBom, "text/event-stream", false));
        assertThrows(IllegalArgumentException.class, () -> RemoteMcpHttpSupport.decodeEnvelope(doubleBom, "text/event-stream", true));
    }

    @ParameterizedTest
    @ValueSource(strings = {
        "application/json",
        "Application/JSON; charset=utf-8",
        "Application/JSON;\tcharset=\"UTF-8\"",
        "text/event-stream",
        "Text/Event-Stream; ext=\"a;b\"; charset=\"utf-8\""
    })
    void parsesValidMediaTypeHeaders(final String header) {
        String parsed = RemoteMcpHttpSupport.parseMediaType(List.of(header));
        String expected = header.toLowerCase(Locale.ROOT).startsWith("text/event-stream")
                ? "text/event-stream" : "application/json";
        assertEquals(expected, parsed);
    }

    @ParameterizedTest
    @NullAndEmptySource
    @ValueSource(strings = {
        "application/json;",
        "application/json; ",
        "application/json; ; charset=utf-8",
        "application/json; charset",
        "application/json; charset = utf-8",
        "application/json; charset=",
        "application/json; charset=\"\"",
        "application/json; charset=iso-8859-1",
        "application/json; charset=\"iso-8859-1\"",
        "application/json; charset=utf-8; charset=utf-8",
        "application/json; ext=\"unterminated",
        "application/json; ext=a; ext=b",
        "text/plain",
        "application/json-patch+json",
        "text/event-stream2"
    })
    void rejectsMalformedOrUnsupportedMediaTypeHeaders(final String header) {
        assertThrows(IllegalArgumentException.class, () -> RemoteMcpHttpSupport.parseMediaType(header));
    }

    @Test
    void rejectsMissingOrDuplicateContentTypeHeaders() {
        assertThrows(IllegalArgumentException.class, () -> RemoteMcpHttpSupport.parseMediaType(List.of()));
        assertThrows(IllegalArgumentException.class,
                () -> RemoteMcpHttpSupport.parseMediaType(List.of("application/json", "text/event-stream")));
    }

    @Test
    void postClampsUnboundedAndFarFutureDeadlinesOnRealHttpClient() throws Exception {
        HttpServer server = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        server.createContext("/mcp", exchange -> {
            byte[] response = PAYLOAD.getBytes(StandardCharsets.UTF_8);
            exchange.getResponseHeaders().set("Content-Type", "application/json");
            exchange.sendResponseHeaders(200, response.length);
            exchange.getResponseBody().write(response);
            exchange.close();
        });
        server.start();
        try {
            URI endpoint = URI.create("http://127.0.0.1:" + server.getAddress().getPort() + "/mcp");
            RemoteServerBinding.Config config = new RemoteServerBinding.Config("orders", endpoint, "service/orders", "v1");
            HttpClient http = RemoteMcpHttpSupport.newHttpClient(null);
            RemoteMcpHttpSupport support = new RemoteMcpHttpSupport(http, config);
            ObjectNode message = RemoteMcpHttpSupport.JSON.createObjectNode()
                    .put("jsonrpc", "2.0").put("id", "1").put("method", "tools/list");
            for (Instant deadline : List.of(Instant.MAX, Instant.now().plus(Duration.ofDays(365L * 300)))) {
                McpTransportContext context = McpTransportContext.create(Map.of("deadline", deadline));
                StepVerifier.create(support.post(HttpRequest.newBuilder(endpoint), message, context,
                                HttpRequest.BodyPublishers::ofByteArray))
                        .assertNext(response -> assertEquals(200, response.statusCode()))
                        .verifyComplete();
                await().atMost(Duration.ofSeconds(2)).untilAsserted(() -> assertEquals(0, support.pending()));
            }
        } finally {
            server.stop(0);
        }
    }
}

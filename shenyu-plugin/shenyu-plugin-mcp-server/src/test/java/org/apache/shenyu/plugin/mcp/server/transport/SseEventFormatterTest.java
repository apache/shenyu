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

package org.apache.shenyu.plugin.mcp.server.transport;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.springframework.core.ResolvableType;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.http.codec.ServerSentEvent;
import org.springframework.http.codec.ServerSentEventHttpMessageReader;
import org.springframework.mock.http.client.reactive.MockClientHttpResponse;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.Map;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;

/**
 * Test cases for {@link SseEventFormatter}.
 */
final class SseEventFormatterTest {

    @Test
    void testFormatEventUsesUtf8() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp/sse").build());
        ServerSentEvent<String> event = ServerSentEvent.builder("{\"message\":\"你好，世界\"}")
                .event("message")
                .build();

        DataBuffer buffer = SseEventFormatter.formatEvent(event, exchange);

        assertArrayEquals("event: message\ndata: {\"message\":\"你好，世界\"}\n\n".getBytes(StandardCharsets.UTF_8),
                readAndRelease(buffer));
    }

    @Test
    void testFormatCommentUsesUtf8() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp/sse").build());

        DataBuffer buffer = SseEventFormatter.formatComment("保持连接", exchange);

        assertArrayEquals(": 保持连接\n\n".getBytes(StandardCharsets.UTF_8), readAndRelease(buffer));
    }

    @Test
    void testFormatEventFormatsRetryInMilliseconds() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp/sse").build());
        ServerSentEvent<String> event = ServerSentEvent.builder("ping")
                .id("evt-1")
                .retry(Duration.ofSeconds(5))
                .build();

        DataBuffer buffer = SseEventFormatter.formatEvent(event, exchange);

        assertArrayEquals("data: ping\nid: evt-1\nretry: 5000\n\n".getBytes(StandardCharsets.UTF_8),
                readAndRelease(buffer));
    }

    @ParameterizedTest
    @MethodSource("retryBoundaryCases")
    void testFormatEventRetryBoundaries(final Duration retry, final String expected) {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp/sse").build());
        ServerSentEvent<String> event = ServerSentEvent.builder("ping")
                .id("evt-1")
                .retry(retry)
                .build();

        DataBuffer buffer = SseEventFormatter.formatEvent(event, exchange);

        assertArrayEquals(expected.getBytes(StandardCharsets.UTF_8), readAndRelease(buffer));
    }

    private static Stream<Arguments> retryBoundaryCases() {
        String withoutRetry = "data: ping\nid: evt-1\n\n";
        String zeroRetry = "data: ping\nid: evt-1\nretry: 0\n\n";
        return Stream.of(
                Arguments.of(Duration.ofMillis(-5), withoutRetry),
                Arguments.of(Duration.ofNanos(-1), withoutRetry),
                Arguments.of(Duration.ZERO, zeroRetry),
                Arguments.of(Duration.ofNanos(999_999), zeroRetry));
    }

    @Test
    void testFormatEventPrefixesMultilineData() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp/sse").build());
        ServerSentEvent<String> event = ServerSentEvent.builder("line1\nline2\r\n\nline4")
                .event("message")
                .build();

        DataBuffer buffer = SseEventFormatter.formatEvent(event, exchange);

        assertArrayEquals("event: message\ndata: line1\ndata: line2\ndata: \ndata: line4\n\n".getBytes(StandardCharsets.UTF_8),
                readAndRelease(buffer));
    }

    @Test
    void testFormatEventPreservesTrailingNewlines() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp/sse").build());
        ServerSentEvent<String> event = ServerSentEvent.builder("第一行\n第二行\n\n").build();

        DataBuffer buffer = SseEventFormatter.formatEvent(event, exchange);

        assertArrayEquals("data: 第一行\ndata: 第二行\ndata: \ndata: \n\n".getBytes(StandardCharsets.UTF_8),
                readAndRelease(buffer));
    }

    @Test
    void testClientDecodesMultilineDataAndSkipsHeartbeat() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp/sse").build());
        String firstPayload = "第一行\n第二行";
        String secondPayload = "done";
        MockClientHttpResponse response = new MockClientHttpResponse(HttpStatus.OK);
        response.getHeaders().setContentType(MediaType.TEXT_EVENT_STREAM);
        response.setBody(Flux.just(
                SseEventFormatter.formatEvent(ServerSentEvent.builder(firstPayload).build(), exchange),
                SseEventFormatter.formatComment("keep-alive", exchange),
                SseEventFormatter.formatEvent(ServerSentEvent.builder(secondPayload).build(), exchange)));

        ServerSentEventHttpMessageReader reader = new ServerSentEventHttpMessageReader();
        StepVerifier.create(reader.read(ResolvableType.forClass(String.class), response, Map.of()))
                .expectNext(firstPayload, secondPayload)
                .expectComplete()
                .verify(Duration.ofSeconds(5));
    }

    @Test
    void testFormatCommentPrefixesMultilineComment() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp/sse").build());

        DataBuffer buffer = SseEventFormatter.formatComment("keep-alive\r\nsecond-line", exchange);

        assertArrayEquals(": keep-alive\n: second-line\n\n".getBytes(StandardCharsets.UTF_8), readAndRelease(buffer));
    }

    private static byte[] readAndRelease(final DataBuffer buffer) {
        try {
            byte[] bytes = new byte[buffer.readableByteCount()];
            buffer.read(bytes);
            return bytes;
        } finally {
            DataBufferUtils.release(buffer);
        }
    }
}

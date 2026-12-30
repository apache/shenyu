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

package org.apache.shenyu.plugin.api.result;

import io.netty.handler.codec.http.DefaultHttpHeaders;
import org.apache.shenyu.common.constant.Constants;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpHeaders;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.netty.http.client.HttpClientResponse;

import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Tests the default plugin result contract for payloads and upstream metadata.
 */
class ShenyuResultTest {

    private final ShenyuResult<DefaultShenyuEntity> result = new DefaultShenyuResult();

    private final MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/result"));

    @Test
    void testPreservesBinaryAndCharSequencePayloads() {
        byte[] bytes = "response".getBytes(StandardCharsets.UTF_8);
        StringBuilder text = new StringBuilder("already formatted");

        assertSame(bytes, result.format(exchange, bytes));
        assertSame(text, result.format(exchange, text));
        assertSame(text, result.result(exchange, text));
    }

    @Test
    void testSerializesStructuredPayloadAsJson() {
        assertEquals("{\"items\":[1,2]}", result.format(exchange, Map.of("items", List.of(1, 2))));
    }

    @Test
    void testReadsMediaTypeParametersFromNettyResponse() {
        HttpClientResponse upstream = mock(HttpClientResponse.class);
        when(upstream.responseHeaders()).thenReturn(new DefaultHttpHeaders().set(HttpHeaders.CONTENT_TYPE, "text/plain;charset=ISO-8859-1"));
        exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, upstream);

        MediaType contentType = result.contentType(exchange, "response");

        assertEquals(MediaType.TEXT_PLAIN.getType(), contentType.getType());
        assertEquals(MediaType.TEXT_PLAIN.getSubtype(), contentType.getSubtype());
        assertEquals(StandardCharsets.ISO_8859_1, contentType.getCharset());
    }

    @Test
    void testUsesMediaTypeFromResponseEntity() {
        MediaType upstreamType = MediaType.parseMediaType("application/problem+json");
        exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, ResponseEntity.ok().contentType(upstreamType).body(Flux.empty()));

        assertEquals(upstreamType, result.contentType(exchange, "response"));
    }

    @Test
    void testDefaultsToJsonWhenNoUpstreamContentTypeIsAvailable() {
        assertEquals(MediaType.APPLICATION_JSON, result.contentType(exchange, "response"));

        HttpClientResponse upstream = mock(HttpClientResponse.class);
        when(upstream.responseHeaders()).thenReturn(new DefaultHttpHeaders());
        exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, upstream);
        assertEquals(MediaType.APPLICATION_JSON, result.contentType(exchange, "response"));

        exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, ResponseEntity.ok().body(Flux.empty()));
        assertEquals(MediaType.APPLICATION_JSON, result.contentType(exchange, "response"));
    }

    @Test
    void testErrorPreservesCodeMessageAndData() {
        Map<String, String> errorData = Map.of("request", "req-1");

        DefaultShenyuEntity response = result.error(exchange, 429, "Too many requests", errorData);

        assertEquals(429, response.getCode());
        assertEquals("Too many requests", response.getMessage());
        assertSame(errorData, response.getData());
    }
}

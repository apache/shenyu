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

package org.apache.shenyu.plugin.base.support;

import org.apache.shenyu.plugin.base.utils.ResponseUtils;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.http.MediaType;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;

/**
 * Tests the request as seen by downstream plugins after replacing its body.
 */
class RequestDecoratorTest {

    @Test
    void testUsesReplacementBodyAndRetainsHttpMethodAndUri() {
        MockServerHttpRequest original = MockServerHttpRequest.post("/upload?mode=one").body("original");
        MockServerWebExchange exchange = MockServerWebExchange.from(original);
        CachedBodyOutputMessage replacement = ResponseUtils.newCachedBodyOutputMessage(exchange);
        StepVerifier.create(replacement.writeWith(Mono.just(replacement.bufferFactory().wrap("new body".getBytes(StandardCharsets.UTF_8)))))
                .verifyComplete();

        RequestDecorator decorator = new RequestDecorator(exchange, replacement);

        assertSame(original, decorator.getDelegate());
        assertEquals(HttpMethod.POST, decorator.getMethod());
        assertEquals(original.getURI(), decorator.getURI());
        StepVerifier.create(decorator.getBody().map(buffer -> buffer.toString(StandardCharsets.UTF_8)))
                .expectNext("new body")
                .verifyComplete();
        StepVerifier.create(original.getBody().map(buffer -> buffer.toString(StandardCharsets.UTF_8)))
                .expectNext("original")
                .verifyComplete();
    }

    @Test
    void testReplacesFramingHeadersWithoutChangingTheOriginalRequest() {
        MockServerHttpRequest original = MockServerHttpRequest.post("/upload")
                .contentLength(8)
                .contentType(MediaType.TEXT_PLAIN)
                .header(HttpHeaders.TRANSFER_ENCODING, "identity")
                .header("X-Gateway-Label", "one", "two")
                .body("original");
        MockServerWebExchange exchange = MockServerWebExchange.from(original);
        RequestDecorator decorator = new RequestDecorator(exchange, ResponseUtils.newCachedBodyOutputMessage(exchange));

        HttpHeaders headers = decorator.getHeaders();

        assertFalse(headers.containsHeader(HttpHeaders.CONTENT_LENGTH));
        assertEquals(List.of("chunked"), headers.get(HttpHeaders.TRANSFER_ENCODING));
        assertEquals(MediaType.TEXT_PLAIN, headers.getContentType());
        assertEquals(List.of("one", "two"), headers.get("X-Gateway-Label"));
        assertEquals(8, original.getHeaders().getContentLength());
        assertEquals("identity", original.getHeaders().getFirst(HttpHeaders.TRANSFER_ENCODING));
    }

    @Test
    void testEmptyReplacementDoesNotFallBackToTheOriginalBody() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/upload").body("original"));
        CachedBodyOutputMessage replacement = ResponseUtils.newCachedBodyOutputMessage(exchange);
        StepVerifier.create(replacement.setComplete()).verifyComplete();

        StepVerifier.create(new RequestDecorator(exchange, replacement).getBody()).verifyComplete();
    }
}

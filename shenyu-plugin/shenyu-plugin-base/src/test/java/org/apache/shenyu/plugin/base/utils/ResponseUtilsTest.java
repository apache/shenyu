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

package org.apache.shenyu.plugin.base.utils;

import io.netty.buffer.PooledByteBufAllocator;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.support.CachedBodyOutputMessage;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.core.io.buffer.NettyDataBuffer;
import org.springframework.core.io.buffer.NettyDataBufferFactory;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.http.codec.ServerCodecConfigurer;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.http.server.reactive.MockServerHttpResponse;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.reactive.function.client.ClientResponse;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;
import reactor.test.publisher.TestPublisher;

import java.nio.charset.StandardCharsets;
import java.time.Duration;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Tests response adaptation, chunked framing and ownership of cached buffers.
 */
class ResponseUtilsTest {

    private static final NettyDataBufferFactory BUFFER_FACTORY = new NettyDataBufferFactory(PooledByteBufAllocator.DEFAULT);

    @Test
    void testNewCachedMessageCopiesHeadersWithoutTheOriginalLength() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/request")
                .contentType(MediaType.TEXT_PLAIN).contentLength(8).header("X-Request-Id", "req-1").body("original"));

        CachedBodyOutputMessage message = ResponseUtils.newCachedBodyOutputMessage(exchange);

        assertEquals(MediaType.TEXT_PLAIN, message.getHeaders().getContentType());
        assertEquals("req-1", message.getHeaders().getFirst("X-Request-Id"));
        assertFalse(message.getHeaders().containsHeader(HttpHeaders.CONTENT_LENGTH));
        assertEquals(8, exchange.getRequest().getHeaders().getContentLength());
        assertSame(exchange.getResponse().bufferFactory(), message.bufferFactory());
    }

    @Test
    void testBuildClientResponseKeepsStatusHeadersAndReadableBody() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/request"));
        MockServerHttpResponse response = exchange.getResponse();
        response.setStatusCode(HttpStatus.CREATED);
        response.getHeaders().setContentType(MediaType.TEXT_PLAIN);
        response.getHeaders().set(HttpHeaders.LOCATION, "/resource/1");
        DataBuffer payload = response.bufferFactory().wrap("created".getBytes(StandardCharsets.UTF_8));
        SpringBeanUtils beans = SpringBeanUtils.getInstance();
        ApplicationContext previous = beans.getApplicationContext();
        ApplicationContext context = mock(ApplicationContext.class);
        when(context.getBean(ServerCodecConfigurer.class)).thenReturn(ServerCodecConfigurer.create());
        beans.setApplicationContext(context);

        try {
            ClientResponse clientResponse = ResponseUtils.buildClientResponse(response, Mono.just(payload));

            assertEquals(HttpStatus.CREATED, clientResponse.statusCode());
            assertEquals(MediaType.TEXT_PLAIN, clientResponse.headers().contentType().orElseThrow());
            assertEquals("/resource/1", clientResponse.headers().asHttpHeaders().getFirst(HttpHeaders.LOCATION));
            StepVerifier.create(clientResponse.bodyToMono(String.class)).expectNext("created").verifyComplete();
        } finally {
            beans.setApplicationContext(previous);
        }
    }

    @Test
    void testFixBodyJoinsBuffersAndUpdatesResponseFraming() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/request"));
        HttpHeaders headers = exchange.getResponse().getHeaders();
        headers.setContentLength(100);
        headers.setContentType(MediaType.TEXT_PLAIN);
        CachedBodyOutputMessage message = ResponseUtils.newCachedBodyOutputMessage(exchange);
        NettyDataBuffer first = buffer("first");
        NettyDataBuffer second = buffer("-second");
        try {
            StepVerifier.create(message.writeWith(Flux.just(first, second))).verifyComplete();

            StepVerifier.create(ResponseUtils.fixBodyMessage(exchange.getResponse(), message))
                    .assertNext(joined -> {
                        try {
                            assertEquals("first-second", joined.toString(StandardCharsets.UTF_8));
                        } finally {
                            DataBufferUtils.release(joined);
                        }
                    })
                    .verifyComplete();

            assertFalse(headers.containsHeader(HttpHeaders.CONTENT_LENGTH));
            assertEquals("chunked", headers.getFirst(HttpHeaders.TRANSFER_ENCODING));
            assertEquals(MediaType.TEXT_PLAIN, headers.getContentType());
            assertFalse(first.isAllocated());
            assertFalse(second.isAllocated());
        } finally {
            DataBufferUtils.release(first);
            DataBufferUtils.release(second);
        }
    }

    @Test
    void testCancellingAJoinReleasesAlreadyReceivedBuffer() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/request"));
        CachedBodyOutputMessage message = ResponseUtils.newCachedBodyOutputMessage(exchange);
        TestPublisher<DataBuffer> body = TestPublisher.create();
        NettyDataBuffer received = buffer("partial");
        try {
            StepVerifier.create(message.writeWith(body.flux())).verifyComplete();

            StepVerifier.create(ResponseUtils.fixBodyMessage(exchange.getResponse(), message))
                    .then(() -> body.next(received))
                    .thenCancel()
                    .verify(Duration.ofSeconds(5));

            body.assertCancelled();
            assertFalse(received.isAllocated());
        } finally {
            DataBufferUtils.release(received);
        }
    }

    @Test
    void testReleaseDiscardsPooledBuffersAndPropagatesTheOriginalFailure() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/request"));
        CachedBodyOutputMessage message = ResponseUtils.newCachedBodyOutputMessage(exchange);
        IllegalStateException failure = new IllegalStateException("write failed");
        NettyDataBuffer first = buffer("first");
        NettyDataBuffer second = buffer("second");
        try {
            StepVerifier.create(message.writeWith(Flux.just(first, second))).verifyComplete();

            StepVerifier.create(ResponseUtils.<Void>release(message, failure))
                    .expectErrorSatisfies(error -> assertSame(failure, error))
                    .verify();

            assertFalse(first.isAllocated());
            assertFalse(second.isAllocated());
        } finally {
            DataBufferUtils.release(first);
            DataBufferUtils.release(second);
        }
    }

    @Test
    void testReleaseWithoutCachedBodyPropagatesTheOriginalFailure() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/request"));
        CachedBodyOutputMessage message = ResponseUtils.newCachedBodyOutputMessage(exchange);
        IllegalStateException failure = new IllegalStateException("write failed before caching");

        StepVerifier.create(ResponseUtils.<Void>release(message, failure))
                .expectErrorSatisfies(error -> assertSame(failure, error))
                .verify();
    }

    @Test
    void testWriteWithPublishesResponseMetadataAndReplacementBody() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/request").header(HttpHeaders.CONTENT_TYPE, "text/plain"));
        exchange.getResponse().getHeaders().setContentLength(100);
        ClientResponse upstream = ClientResponse.create(HttpStatus.OK).build();

        Mono<Void> write = ResponseUtils.writeWith(upstream, exchange, Mono.just("replacement"), String.class);

        assertNull(exchange.getAttribute(Constants.CLIENT_RESPONSE_ATTR));
        StepVerifier.create(write).verifyComplete();
        assertSame(upstream, exchange.getAttribute(Constants.CLIENT_RESPONSE_ATTR));
        assertEquals("chunked", exchange.getResponse().getHeaders().getFirst(HttpHeaders.TRANSFER_ENCODING));
        assertFalse(exchange.getResponse().getHeaders().containsHeader(HttpHeaders.CONTENT_LENGTH));
        StepVerifier.create(exchange.getResponse().getBodyAsString()).expectNext("replacement").verifyComplete();
    }

    @Test
    void testWriteWithPropagatesSourceFailureWithoutCommitting() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/request"));
        ClientResponse upstream = ClientResponse.create(HttpStatus.OK).build();
        IllegalStateException failure = new IllegalStateException("body failed");

        StepVerifier.create(ResponseUtils.writeWith(upstream, exchange, Mono.error(failure), String.class))
                .expectErrorSatisfies(error -> assertSame(failure, error))
                .verify();

        assertFalse(exchange.getResponse().isCommitted());
    }

    private static NettyDataBuffer buffer(final String text) {
        byte[] bytes = text.getBytes(StandardCharsets.UTF_8);
        NettyDataBuffer buffer = BUFFER_FACTORY.allocateBuffer(bytes.length);
        buffer.write(bytes);
        return buffer;
    }
}

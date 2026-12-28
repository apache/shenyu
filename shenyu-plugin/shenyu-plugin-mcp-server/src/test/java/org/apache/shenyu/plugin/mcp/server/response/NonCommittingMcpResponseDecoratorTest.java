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

package org.apache.shenyu.plugin.mcp.server.response;

import com.google.gson.JsonObject;
import io.netty.buffer.PooledByteBufAllocator;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DefaultDataBufferFactory;
import org.springframework.core.io.buffer.NettyDataBuffer;
import org.springframework.core.io.buffer.NettyDataBufferFactory;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseCookie;
import org.springframework.http.server.reactive.ServerHttpResponse;
import org.springframework.mock.http.server.reactive.MockServerHttpResponse;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;

/**
 * Test cases for {@link NonCommittingMcpResponseDecorator}.
 */
@ExtendWith(MockitoExtension.class)
public final class NonCommittingMcpResponseDecoratorTest {

    @Mock
    private ServerHttpResponse delegate;

    private final DefaultDataBufferFactory bufferFactory = new DefaultDataBufferFactory();

    // ---------------------------------------------------------------
    // Chunks are accumulated incrementally instead of via collectList
    // ---------------------------------------------------------------

    @Test
    void testWriteWithAccumulatesChunksAndCompletesFuture() throws Exception {
        final CompletableFuture<String> future = new CompletableFuture<>();
        final NonCommittingMcpResponseDecorator decorator =
                new NonCommittingMcpResponseDecorator(delegate, "session-1", future, null);

        decorator.writeWith(Flux.just(buffer("part-1,"), buffer("part-2"))).block();

        assertEquals("part-1,part-2", future.get(5, TimeUnit.SECONDS));
        verify(delegate, never()).writeWith(any());
    }

    @Test
    void testWriteAndFlushWithProcessesInnerPublishersInOrder() throws Exception {
        final CompletableFuture<String> future = new CompletableFuture<>();
        final NonCommittingMcpResponseDecorator decorator =
                new NonCommittingMcpResponseDecorator(delegate, "session-1", future, null);

        decorator.writeAndFlushWith(Flux.just(Flux.just(buffer("part-1,")), Flux.just(buffer("part-2")))).block();

        assertEquals("part-1,part-2", future.get(5, TimeUnit.SECONDS));
        verify(delegate, never()).writeAndFlushWith(any());
    }

    @Test
    void testWriteWithAppliesResponseTemplateOnAccumulatedBody() throws Exception {
        final JsonObject contentTemplate = new JsonObject();
        contentTemplate.addProperty("type", "text");
        contentTemplate.addProperty("text", "${result}");
        final JsonObject responseTemplate = new JsonObject();
        responseTemplate.add("content", contentTemplate);

        final CompletableFuture<String> future = new CompletableFuture<>();
        final NonCommittingMcpResponseDecorator decorator =
                new NonCommittingMcpResponseDecorator(delegate, "session-1", future, responseTemplate);

        decorator.writeWith(Flux.just(buffer("{\"result\":"), buffer("\"ok\"}"))).block();

        assertEquals("{\"content\":{\"type\":\"text\",\"text\":\"ok\"}}", future.get(5, TimeUnit.SECONDS));
    }

    @Test
    void testWriteWithCompletesFutureExceptionallyOnError() {
        final CompletableFuture<String> future = new CompletableFuture<>();
        final NonCommittingMcpResponseDecorator decorator =
                new NonCommittingMcpResponseDecorator(delegate, "session-1", future, null);

        StepVerifier.create(decorator.writeWith(Flux.error(new IllegalStateException("boom"))))
                .verifyError(IllegalStateException.class);

        assertTrue(future.isCompletedExceptionally());
    }

    @Test
    void testSetCompleteCompletesFutureWithEmptyBody() throws Exception {
        final CompletableFuture<String> future = new CompletableFuture<>();
        final NonCommittingMcpResponseDecorator decorator =
                new NonCommittingMcpResponseDecorator(delegate, "session-1", future, null);

        StepVerifier.create(decorator.setComplete()).verifyComplete();

        assertEquals("", future.get(5, TimeUnit.SECONDS));
    }

    // ---------------------------------------------
    // Emitted buffers must always be released again
    // ---------------------------------------------

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void releasesCollectedBufferOnUpstreamError(final boolean flush) {
        NettyDataBuffer buffer = new NettyDataBufferFactory(PooledByteBufAllocator.DEFAULT).allocateBuffer();
        buffer.write("partial".getBytes(StandardCharsets.UTF_8));
        CompletableFuture<String> future = new CompletableFuture<>();
        NonCommittingMcpResponseDecorator decorator = new NonCommittingMcpResponseDecorator(new MockServerHttpResponse(), "session", future, null);
        IllegalStateException failure = new IllegalStateException("upstream failed");
        Flux<NettyDataBuffer> body = Flux.concat(Mono.just(buffer), Mono.error(failure));

        StepVerifier.create(flush ? decorator.writeAndFlushWith(Flux.just(body)) : decorator.writeWith(body))
                .expectErrorMatches(error -> error == failure).verify();

        assertEquals(0, buffer.getNativeBuffer().refCnt());
        assertTrue(future.isCompletedExceptionally());
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void releasesCollectedBufferOnCancellation(final boolean flush) {
        NettyDataBuffer buffer = new NettyDataBufferFactory(PooledByteBufAllocator.DEFAULT).allocateBuffer();
        buffer.write("partial".getBytes(StandardCharsets.UTF_8));
        NonCommittingMcpResponseDecorator decorator = new NonCommittingMcpResponseDecorator(new MockServerHttpResponse(), "session", new CompletableFuture<>(), null);
        Flux<NettyDataBuffer> body = Flux.concat(Mono.just(buffer), Mono.never());

        StepVerifier.create(flush ? decorator.writeAndFlushWith(Flux.just(body)) : decorator.writeWith(body))
                .thenCancel().verify();

        assertEquals(0, buffer.getNativeBuffer().refCnt());
    }

    @Test
    public void testWriteWithReleasesCollectedBuffers() {
        NettyDataBufferFactory nettyBufferFactory = new NettyDataBufferFactory(PooledByteBufAllocator.DEFAULT);
        NettyDataBuffer buffer = (NettyDataBuffer) nettyBufferFactory.wrap("response".getBytes(StandardCharsets.UTF_8));
        CompletableFuture<String> responseFuture = new CompletableFuture<>();
        NonCommittingMcpResponseDecorator decorator = new NonCommittingMcpResponseDecorator(
                new MockServerHttpResponse(), "session", responseFuture, null);

        decorator.writeWith(Mono.just(buffer)).block();

        assertEquals("response", responseFuture.join());
        assertEquals(0, buffer.getNativeBuffer().refCnt());
    }

    // ---------------------------------------------------------------
    // Bounded capture: UTF-8 boundaries and over-limit behaviour
    // ---------------------------------------------------------------

    @Test
    void testWriteWithPreservesUtf8AcrossChunkBoundaries() throws Exception {
        final CompletableFuture<String> future = new CompletableFuture<>();
        final NonCommittingMcpResponseDecorator decorator =
                new NonCommittingMcpResponseDecorator(delegate, "session-1", future, null);

        // "a€b" => 0x61 0xE2 0x82 0xAC 0x62; split inside the 3-byte euro sign.
        final byte[] full = "a€b".getBytes(StandardCharsets.UTF_8);
        final DataBuffer first = bufferFactory.wrap(new byte[]{full[0], full[1]});
        final DataBuffer second = bufferFactory.wrap(new byte[]{full[2], full[3], full[4]});

        decorator.writeWith(Flux.just(first, second)).block();

        assertEquals("a€b", future.get(5, TimeUnit.SECONDS));
    }

    @Test
    void testWriteWithExceedingCaptureLimitFailsDeterministically() {
        final int overLimitBytes = 1024 * 1024 + 1;
        final NettyDataBufferFactory factory = new NettyDataBufferFactory(PooledByteBufAllocator.DEFAULT);
        final NettyDataBuffer buffer = factory.allocateBuffer(overLimitBytes);
        buffer.write(new byte[overLimitBytes]);

        final CompletableFuture<String> future = new CompletableFuture<>();
        final NonCommittingMcpResponseDecorator decorator = new NonCommittingMcpResponseDecorator(
                new MockServerHttpResponse(), "session", future, null);

        decorator.writeWith(Mono.just(buffer)).block();

        assertTrue(future.isCompletedExceptionally());
        // The over-limit buffer must still be released.
        assertEquals(0, buffer.getNativeBuffer().refCnt());
    }

    @Test
    void testResponseMetadataIsolatedFromDelegate() throws Exception {
        final MockServerHttpResponse realDelegate = new MockServerHttpResponse();
        final CompletableFuture<String> future = new CompletableFuture<>();
        final NonCommittingMcpResponseDecorator decorator =
                new NonCommittingMcpResponseDecorator(realDelegate, "session-iso", future, null);

        assertTrue(decorator.setStatusCode(HttpStatus.I_AM_A_TEAPOT));
        assertFalse(decorator.setStatusCode(null));
        assertFalse(decorator.setRawStatusCode(null));
        assertEquals(HttpStatus.I_AM_A_TEAPOT, decorator.getStatusCode());
        decorator.getHeaders().add("X-Backend-Header", "backend-val");
        decorator.getHeaders().setContentLength(999L);
        decorator.addCookie(ResponseCookie.from("sid", "abc").build());
        decorator.beforeCommit(() -> Mono.error(new AssertionError("beforeCommit must not run on caller response")));

        decorator.writeWith(Mono.just(buffer("{\"ok\":true}"))).block();

        assertTrue(decorator.isCommitted());
        assertFalse(decorator.setStatusCode(HttpStatus.OK));
        decorator.addCookie(ResponseCookie.from("late", "ignored").build());
        assertNull(decorator.getCookies().getFirst("late"));
        assertFalse(realDelegate.isCommitted());
        assertNull(realDelegate.getStatusCode());
        assertTrue(realDelegate.getHeaders().isEmpty());
        assertTrue(realDelegate.getCookies().isEmpty());
        assertEquals(HttpStatus.I_AM_A_TEAPOT, decorator.getStatusCode());
        assertEquals("backend-val", decorator.getHeaders().getFirst("X-Backend-Header"));
        assertEquals("abc", decorator.getCookies().getFirst("sid").getValue());
        assertEquals("{\"ok\":true}", future.get(5, TimeUnit.SECONDS));
    }

    @Test
    void testWriteAndFlushWithIsolatedMetadataAndReleasesBuffers() throws Exception {
        final MockServerHttpResponse realDelegate = new MockServerHttpResponse();
        final NettyDataBufferFactory factory = new NettyDataBufferFactory(PooledByteBufAllocator.DEFAULT);
        final NettyDataBuffer first = factory.allocateBuffer(8);
        first.write("{\"a\":1".getBytes(StandardCharsets.UTF_8));
        final NettyDataBuffer second = factory.allocateBuffer(8);
        second.write(",\"b\":2}".getBytes(StandardCharsets.UTF_8));

        final CompletableFuture<String> future = new CompletableFuture<>();
        final NonCommittingMcpResponseDecorator decorator = new NonCommittingMcpResponseDecorator(
                realDelegate, "session-stream", future, null, NonCommittingMcpResponseDecorator.ResponseTemplateMode.BODY);
        decorator.getHeaders().setContentLength(512L);
        decorator.addCookie(ResponseCookie.from("stream-sid", "xyz").build());

        decorator.writeAndFlushWith(Flux.just(Flux.just(first), Flux.just(second))).block();

        assertEquals(0, first.getNativeBuffer().refCnt());
        assertEquals(0, second.getNativeBuffer().refCnt());
        assertFalse(realDelegate.isCommitted());
        assertTrue(realDelegate.getHeaders().isEmpty());
        assertTrue(realDelegate.getCookies().isEmpty());
        assertEquals("{\"a\":1,\"b\":2}", future.get(5, TimeUnit.SECONDS));
    }

    @Test
    void testWriteWithAppliesBodyAllTemplate() throws Exception {
        final JsonObject template = new JsonObject();
        template.addProperty("body", "{{.}}");
        final CompletableFuture<String> future = new CompletableFuture<>();
        final NonCommittingMcpResponseDecorator decorator = new NonCommittingMcpResponseDecorator(
                delegate, "session-body-all", future, template,
                NonCommittingMcpResponseDecorator.ResponseTemplateMode.BODY);

        decorator.writeWith(Mono.just(buffer("plain text payload"))).block();

        assertEquals("plain text payload", future.get(5, TimeUnit.SECONDS));
    }

    @Test
    void testWriteWithAppliesBodyFieldTemplate() throws Exception {
        final JsonObject template = new JsonObject();
        template.addProperty("body", "{{.message}}");
        final CompletableFuture<String> future = new CompletableFuture<>();
        final NonCommittingMcpResponseDecorator decorator = new NonCommittingMcpResponseDecorator(
                delegate, "session-body-field", future, template,
                NonCommittingMcpResponseDecorator.ResponseTemplateMode.BODY);

        decorator.writeWith(Mono.just(buffer("{\"message\":\"hello\",\"ignored\":1}"))).block();

        assertEquals("\"hello\"", future.get(5, TimeUnit.SECONDS));
    }

    @Test
    void testBodyModeIgnoresContentTemplateAndPrefersBodyKey() throws Exception {
        final JsonObject contentTemplate = new JsonObject();
        contentTemplate.addProperty("type", "text");
        contentTemplate.addProperty("text", "Hello ${message}");
        final JsonObject contentOnly = new JsonObject();
        contentOnly.add("content", contentTemplate);

        final CompletableFuture<String> contentOnlyFuture = new CompletableFuture<>();
        final NonCommittingMcpResponseDecorator sseContentOnly = new NonCommittingMcpResponseDecorator(
                delegate, "sse-content-ignored", contentOnlyFuture, contentOnly,
                NonCommittingMcpResponseDecorator.ResponseTemplateMode.BODY);
        sseContentOnly.writeWith(Mono.just(buffer("{\"message\":\"world\"}"))).block();
        assertEquals("{\"message\":\"world\"}", contentOnlyFuture.get(5, TimeUnit.SECONDS));

        final JsonObject bothTemplates = new JsonObject();
        bothTemplates.add("content", contentTemplate);
        bothTemplates.addProperty("body", "{{.message}}");
        final CompletableFuture<String> bothFuture = new CompletableFuture<>();
        final NonCommittingMcpResponseDecorator sseBoth = new NonCommittingMcpResponseDecorator(
                delegate, "sse-both", bothFuture, bothTemplates,
                NonCommittingMcpResponseDecorator.ResponseTemplateMode.BODY);
        sseBoth.writeWith(Mono.just(buffer("{\"message\":\"world\"}"))).block();
        assertEquals("\"world\"", bothFuture.get(5, TimeUnit.SECONDS));
    }

    @Test
    void testContentModeIgnoresBodyTemplateAndPrefersContentKey() throws Exception {
        final JsonObject bodyOnly = new JsonObject();
        bodyOnly.addProperty("body", "{{.message}}");

        final CompletableFuture<String> bodyOnlyFuture = new CompletableFuture<>();
        final NonCommittingMcpResponseDecorator streamableBodyOnly = new NonCommittingMcpResponseDecorator(
                delegate, "streamable-body-ignored", bodyOnlyFuture, bodyOnly,
                NonCommittingMcpResponseDecorator.ResponseTemplateMode.CONTENT);
        streamableBodyOnly.writeWith(Mono.just(buffer("{\"message\":\"world\",\"extra\":2}"))).block();
        assertEquals("{\"message\":\"world\",\"extra\":2}", bodyOnlyFuture.get(5, TimeUnit.SECONDS));

        final JsonObject contentTemplate = new JsonObject();
        contentTemplate.addProperty("type", "text");
        contentTemplate.addProperty("text", "Hello ${message}");
        final JsonObject bothTemplates = new JsonObject();
        bothTemplates.add("content", contentTemplate);
        bothTemplates.addProperty("body", "{{.message}}");
        final CompletableFuture<String> bothFuture = new CompletableFuture<>();
        final NonCommittingMcpResponseDecorator streamableBoth = new NonCommittingMcpResponseDecorator(
                delegate, "streamable-both", bothFuture, bothTemplates,
                NonCommittingMcpResponseDecorator.ResponseTemplateMode.CONTENT);
        streamableBoth.writeWith(Mono.just(buffer("{\"message\":\"world\"}"))).block();
        assertEquals("{\"content\":{\"type\":\"text\",\"text\":\"Hello world\"}}",
                bothFuture.get(5, TimeUnit.SECONDS));
    }

    private DataBuffer buffer(final String content) {
        return bufferFactory.wrap(content.getBytes(StandardCharsets.UTF_8));
    }
}

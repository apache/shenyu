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

package org.apache.shenyu.plugin.api.utils;

import io.netty.handler.codec.http.DefaultHttpHeaders;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.context.ApplicationContext;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.netty.http.client.HttpClientResponse;
import reactor.test.StepVerifier;

import java.nio.charset.Charset;
import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.Objects;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Tests response content type precedence and result formatting.
 */
class WebFluxResultUtilsTest {

    private ApplicationContext context;

    private MockServerWebExchange exchange;

    @BeforeEach
    void setUp() {
        context = mock(ApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(context);
        exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/").build());
    }

    @AfterEach
    void tearDown() {
        SpringBeanUtils.getInstance().setApplicationContext(null);
    }

    @ParameterizedTest
    @MethodSource("results")
    void testPreservesExplicitContentType(final Object result, final String body, final MediaType defaultType) {
        MediaType contentType = MediaType.parseMediaType("application/xml;charset=UTF-8");
        exchange.getResponse().getHeaders().setContentType(contentType);

        assertResponse(result, body, contentType);
    }

    @ParameterizedTest
    @CsvSource({"text/plain, ISO-8859-1", "text/plain, UTF-16LE", "text/html, ISO-8859-1", "text/html, UTF-16LE"})
    void testStringUsesDeclaredCharset(final String type, final String charset) {
        MediaType contentType = MediaType.parseMediaType(type + ";charset=" + charset);
        exchange.getResponse().getHeaders().setContentType(contentType);

        assertResponse("café", "café", contentType);
    }

    @ParameterizedTest
    @ValueSource(strings = {"ISO-8859-1", "UTF-16LE"})
    void testStructuredTextResultUsesDeclaredCharset(final String charset) {
        MediaType contentType = MediaType.parseMediaType("text/plain;charset=" + charset);
        exchange.getResponse().getHeaders().setContentType(contentType);

        assertResponse(Collections.singletonMap("value", "café"), "{\"value\":\"café\"}", contentType);
    }

    @ParameterizedTest
    @ValueSource(strings = {"application/json;charset=ISO-8859-1", "application/json;charset=UTF-16LE",
        "application/problem+json;charset=ISO-8859-1", "application/problem+json;charset=UTF-16LE",
        "application/json", "application/problem+json", "application/xml;charset=ISO-8859-1"})
    void testNonTextResultUsesUtf8(final String type) {
        MediaType contentType = MediaType.parseMediaType(type);
        exchange.getResponse().getHeaders().setContentType(contentType);

        assertResponse(Collections.singletonMap("value", "café"), "{\"value\":\"café\"}".getBytes(StandardCharsets.UTF_8),
                new MediaType(contentType, StandardCharsets.UTF_8));
    }

    @ParameterizedTest
    @ValueSource(strings = {"application/json;charset=ISO-8859-1", "application/json;charset=UTF-16LE",
        "application/problem+json;charset=ISO-8859-1", "application/problem+json;charset=UTF-16LE"})
    void testJsonStringUsesUtf8(final String type) {
        MediaType contentType = MediaType.parseMediaType(type);
        exchange.getResponse().getHeaders().setContentType(contentType);

        assertResponse("{\"value\":\"café\"}", "{\"value\":\"café\"}".getBytes(StandardCharsets.UTF_8),
                new MediaType(contentType, StandardCharsets.UTF_8));
    }

    @ParameterizedTest
    @CsvSource({"ISO-2022-CN, abc", "ISO-8859-1, café中", "ISO-8859-1, 你好", "US-ASCII, café"})
    void testUnencodableTextFallsBackToUtf8(final String charset, final String body) {
        MediaType contentType = MediaType.parseMediaType("text/plain;charset=" + charset + ";format=flowed");
        exchange.getResponse().getHeaders().setContentType(contentType);

        assertResponse(body, body.getBytes(StandardCharsets.UTF_8), new MediaType(contentType, StandardCharsets.UTF_8));
    }

    @Test
    void testStructuredUnencodableTextFallsBackToUtf8() {
        MediaType contentType = MediaType.parseMediaType("text/plain;charset=ISO-8859-1;format=flowed");
        exchange.getResponse().getHeaders().setContentType(contentType);

        assertResponse(Collections.singletonMap("value", "你好"), "{\"value\":\"你好\"}".getBytes(StandardCharsets.UTF_8),
                new MediaType(contentType, StandardCharsets.UTF_8));
    }

    @ParameterizedTest
    @CsvSource(delimiter = '|', value = {
        "text/plain;charset=x-user-defined;format=flowed | text/plain;charset=UTF-8;format=flowed",
        "text/plain;charset=ISO-8859_1;format=flowed | text/plain;charset=UTF-8;format=flowed",
        "text/plain;charset=\"invalid charset\";format=flowed | text/plain;charset=UTF-8;format=flowed",
        "text/plain;charset=x-user-defined;profile=\"charset=example;v=1\" | text/plain;charset=UTF-8;profile=\"charset=example;v=1\"",
        "text/plain;profile=\"example;charset=ISO-8859-1\";charset=x-user-defined | text/plain;profile=\"example;charset=ISO-8859-1\";charset=UTF-8"})
    void testUnknownCharsetFallsBackToUtf8(final String type, final String expectedType) {
        exchange.getResponse().getHeaders().set(HttpHeaders.CONTENT_TYPE, type);

        assertResponse("你好", "你好".getBytes(StandardCharsets.UTF_8), MediaType.parseMediaType(expectedType));
    }

    @Test
    void testMalformedUnicodeReturnsReactiveError() {
        exchange.getResponse().getHeaders().setContentType(MediaType.TEXT_PLAIN);

        StepVerifier.create(WebFluxResultUtils.result(exchange, String.valueOf(Character.MIN_HIGH_SURROGATE)))
                .expectError(java.nio.charset.CharacterCodingException.class).verify();

        assertEquals(-1, exchange.getResponse().getHeaders().getContentLength());
    }

    @ParameterizedTest
    @ValueSource(strings = {"text/plain;charset=ISO-2022-CN;format=flowed", "text/plain;charset=x-user-defined;format=flowed",
        "application/json;charset=x-user-defined"})
    void testByteArrayDoesNotResolveCharset(final String type) {
        exchange.getResponse().getHeaders().set(HttpHeaders.CONTENT_TYPE, type);
        byte[] body = "café中".getBytes(StandardCharsets.UTF_8);

        assertResponse(body, body, type);
    }

    @ParameterizedTest
    @CsvSource({"text/plain, ISO-8859-1", "text/plain, UTF-16LE", "application/json, ISO-8859-1",
        "application/json, UTF-16LE", "application/problem+json, ISO-8859-1", "application/problem+json, UTF-16LE"})
    void testByteArrayPreservesExistingEncoding(final String type, final String charset) {
        MediaType contentType = MediaType.parseMediaType(type + ";charset=" + charset);
        exchange.getResponse().getHeaders().setContentType(contentType);
        byte[] body = "café".getBytes(Charset.forName(charset));

        assertResponse(body, body, contentType);
    }

    @ParameterizedTest
    @MethodSource("results")
    void testDefaultContentType(final Object result, final String body, final MediaType defaultType) {
        MediaType contentType = result instanceof byte[] ? defaultType : new MediaType(defaultType, StandardCharsets.UTF_8);
        assertResponse(result, body, contentType);
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void testPreservesExplicitTypeOverUpstreamType(final boolean netty) {
        setUpstreamResponse(netty);
        MediaType contentType = MediaType.parseMediaType("application/problem+json;charset=UTF-8");
        exchange.getResponse().getHeaders().setContentType(contentType);

        assertResponse("{}".getBytes(StandardCharsets.UTF_8), "{}", contentType);
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void testFallsBackToUpstreamType(final boolean netty) {
        setUpstreamResponse(netty);

        assertResponse("<value/>".getBytes(StandardCharsets.UTF_8), "<value/>", MediaType.APPLICATION_XML);
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void testRetainsCustomResultFormatting(final boolean explicitType) {
        final MediaType customType = MediaType.parseMediaType("application/vnd.shenyu+json");
        ShenyuResult<Object> result = new ShenyuResult<>() {
            @Override
            public Object format(final ServerWebExchange webExchange, final Object origin) {
                return "formatted";
            }

            @Override
            public Object result(final ServerWebExchange webExchange, final Object formatted) {
                return "result:" + formatted;
            }

            @Override
            public MediaType contentType(final ServerWebExchange webExchange, final Object formatted) {
                return customType;
            }
        };
        when(context.getBean(ShenyuResult.class)).thenReturn(result);
        if (explicitType) {
            exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_XML);
        }

        assertResponse(Collections.singletonMap("value", true), "result:formatted",
                new MediaType(explicitType ? MediaType.APPLICATION_XML : customType, StandardCharsets.UTF_8));
    }

    @Test
    void testNullResultLeavesHeadersUntouched() {
        exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_XML);

        StepVerifier.create(WebFluxResultUtils.result(exchange, null)).verifyComplete();

        assertEquals(MediaType.APPLICATION_XML, exchange.getResponse().getHeaders().getContentType());
        assertEquals(-1, exchange.getResponse().getHeaders().getContentLength());
    }

    @Test
    void testRewriteConsumesTheClaimedWriteWithoutOpeningASecondWriter() {
        exchange.getAttributes().put(WebFluxResultUtils.OUTPUT_STARTED_ATTRIBUTE, Boolean.TRUE);

        StepVerifier.create(WebFluxResultUtils.rewrittenResult(exchange, "modified"))
                .verifyComplete();
        StepVerifier.create(WebFluxResultUtils.result(exchange, "competing"))
                .expectErrorMessage("Response output already started")
                .verify();

        StepVerifier.create(exchange.getResponse().getBodyAsString()).expectNext("modified").verifyComplete();
    }

    @Test
    void testFormattingFailureReleasesReservationForGlobalErrorResponse() {
        when(context.getBean(ShenyuResult.class)).thenReturn(new ShenyuResult<>() {
            @Override
            public Object format(final ServerWebExchange webExchange, final Object origin) {
                if ("explode".equals(origin)) {
                    throw new IllegalStateException("format failed");
                }
                return origin;
            }

            @Override
            public Object result(final ServerWebExchange webExchange, final Object formatted) {
                return formatted;
            }

            @Override
            public MediaType contentType(final ServerWebExchange webExchange, final Object formatted) {
                return MediaType.APPLICATION_JSON;
            }
        });

        StepVerifier.create(WebFluxResultUtils.result(exchange, "explode"))
                .expectErrorMessage("format failed")
                .verify();
        assertFalse(exchange.getAttributes().containsKey(WebFluxResultUtils.OUTPUT_STARTED_ATTRIBUTE));

        StepVerifier.create(WebFluxResultUtils.result(exchange, "recovered"))
                .verifyComplete();
        StepVerifier.create(exchange.getResponse().getBodyAsString()).expectNext("recovered").verifyComplete();
    }

    private void setUpstreamResponse(final boolean netty) {
        if (netty) {
            HttpClientResponse response = mock(HttpClientResponse.class);
            when(response.responseHeaders()).thenReturn(new DefaultHttpHeaders().set(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_XML_VALUE));
            exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, response);
        } else {
            exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR,
                    ResponseEntity.ok().contentType(MediaType.APPLICATION_XML).body(Flux.empty()));
        }
    }

    private void assertResponse(final Object result, final String body, final MediaType contentType) {
        Charset charset = Objects.isNull(contentType.getCharset()) ? StandardCharsets.UTF_8 : contentType.getCharset();
        assertResponse(result, body.getBytes(charset), contentType);
    }

    private void assertResponse(final Object result, final byte[] body, final MediaType contentType) {
        assertResponse(result, body, contentType.toString());
    }

    private void assertResponse(final Object result, final byte[] body, final String contentType) {
        StepVerifier.create(WebFluxResultUtils.result(exchange, result)).verifyComplete();

        assertEquals(contentType, exchange.getResponse().getHeaders().getFirst(HttpHeaders.CONTENT_TYPE));
        assertEquals(body.length, exchange.getResponse().getHeaders().getContentLength());
        StepVerifier.create(DataBufferUtils.join(exchange.getResponse().getBody()))
                .assertNext(buffer -> {
                    try {
                        byte[] actual = new byte[buffer.readableByteCount()];
                        buffer.read(actual);
                        assertArrayEquals(body, actual);
                    } finally {
                        DataBufferUtils.release(buffer);
                    }
                }).verifyComplete();
    }

    private static Stream<Arguments> results() {
        return Stream.of(
                Arguments.of("hello", "hello", MediaType.TEXT_PLAIN),
                Arguments.of("café", "café", MediaType.TEXT_PLAIN),
                Arguments.of(42, "42", MediaType.TEXT_PLAIN),
                Arguments.of("你好".getBytes(StandardCharsets.UTF_8), "你好", MediaType.APPLICATION_JSON),
                Arguments.of(Collections.singletonMap("value", true), "{\"value\":true}", MediaType.APPLICATION_JSON));
    }
}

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

package org.apache.shenyu.plugin.modify.response;

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.impl.ModifyResponseRuleHandle;
import org.apache.shenyu.common.dto.convert.rule.impl.ParamMappingRuleHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.modify.response.handler.ModifyResponsePluginDataHandler;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.junit.jupiter.MockitoExtension;
import org.reactivestreams.Publisher;
import org.springframework.context.ApplicationContext;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.HttpStatusCode;
import org.springframework.http.MediaType;
import org.springframework.http.ResponseEntity;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.http.server.reactive.MockServerHttpResponse;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.net.InetSocketAddress;
import java.nio.charset.Charset;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.Map;
import java.util.Objects;
import java.util.zip.GZIPOutputStream;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * The Test Case For ModifyResponse.
 */
@ExtendWith(MockitoExtension.class)
public final class ModifyResponsePluginTest {

    private static final int DEFAULT_LIMIT_BYTES = (int) ModifyResponseRuleHandle.DEFAULT_MAX_BODY_SIZE;

    private ModifyResponsePlugin modifyResponsePlugin;

    private ServerWebExchange exchange;

    private RuleData ruleData;

    private ShenyuPluginChain chain;

    private SelectorData selectorData;

    @BeforeEach
    public void setUp() {
        this.modifyResponsePlugin = new ModifyResponsePlugin();
        this.ruleData = mock(RuleData.class);
        this.chain = mock(ShenyuPluginChain.class);
        this.selectorData = mock(SelectorData.class);
        MockServerHttpRequest request = MockServerHttpRequest
                .get("localhost")
                .remoteAddress(new InetSocketAddress(8090))
                .header("X-source", "mock test")
                .queryParam("queryParam", "Hello,World")
                .build();
        this.exchange = spy(MockServerWebExchange.from(request));
        ShenyuContext shenyuContext = mock(ShenyuContext.class);
        exchange.getAttributes().put(Constants.CONTEXT, shenyuContext);
    }

    @AfterEach
    public void tearDown() {
        SpringBeanUtils.getInstance().setApplicationContext(null);
    }

    @Test
    public void testDoExecute() {
        when(chain.execute(any())).thenReturn(Mono.empty());
        final RuleData ruleDataTest = RuleData.builder().id("1")
                .name("test-modify-response-plugin")
                .pluginName("modifyResponse")
                .selectorId("1")
                .matchMode(1)
                .sort(1)
                .logged(true)
                .selectorId("test")
                .build();
        final ModifyResponseRuleHandle responseRuleHandle = new ModifyResponseRuleHandle();
        final Map<String, String> map = new HashMap<>();
        map.put("context-path-id", "1");
        responseRuleHandle.setAddHeaders(map);
        ModifyResponsePluginDataHandler.CACHED_HANDLE.get().cachedHandle("test_test-modify-response-plugin", responseRuleHandle);
        Mono<Void> result = modifyResponsePlugin.doExecute(exchange, chain, selectorData, ruleDataTest);
        StepVerifier.create(result).expectSubscription().verifyComplete();
    }

    @Test
    public void testWriteAndFlushWith() {
        final ModifyResponseRuleHandle responseRuleHandle = new ModifyResponseRuleHandle();
        final Map<String, String> addHeaders = new HashMap<>();
        addHeaders.put("X-Test", "streaming");
        responseRuleHandle.setAddHeaders(addHeaders);
        responseRuleHandle.setStatusCode(HttpStatus.CREATED.value());
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, responseRuleHandle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        final DataBuffer dataBuffer = response.bufferFactory()
                .wrap("data: hello\n\n".getBytes(StandardCharsets.UTF_8));
        final Publisher<? extends Publisher<? extends DataBuffer>> body = Flux.just(Flux.just(dataBuffer));

        StepVerifier.create(decorator.writeAndFlushWith(body)).verifyComplete();

        assertEquals("streaming", response.getHeaders().getFirst("X-Test"));
        assertEquals(HttpStatus.CREATED, response.getStatusCode());
        StepVerifier.create(response.getBodyAsString())
                .expectNext("data: hello\n\n")
                .verifyComplete();
    }

    @Test
    void rejectOversizedResponseInsteadOfBufferingIt() {
        final ModifyResponseRuleHandle handle = new ModifyResponseRuleHandle();
        handle.setRemoveBodyKeys(Collections.singleton("$.remove"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, handle, "selector_rule");
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.APPLICATION_JSON);
        response.getHeaders().setContentLength(DEFAULT_LIMIT_BYTES + 1);
        response.getHeaders().set(HttpHeaders.TRANSFER_ENCODING, "chunked");
        response.getHeaders().set(HttpHeaders.CONTENT_ENCODING, "gzip");
        final byte[] oversized = jsonBodyOfSize(DEFAULT_LIMIT_BYTES + 1);

        StepVerifier.create(decorator.writeWith(Mono.just(response.bufferFactory().wrap(oversized)))).verifyComplete();

        assertEquals(HttpStatus.PAYLOAD_TOO_LARGE, response.getStatusCode());
        // The upstream entity headers describe the body that is not written, so they must be gone.
        assertFalse(response.getHeaders().containsKey(HttpHeaders.CONTENT_LENGTH));
        assertFalse(response.getHeaders().containsKey(HttpHeaders.TRANSFER_ENCODING));
        assertFalse(response.getHeaders().containsKey(HttpHeaders.CONTENT_ENCODING));
        StepVerifier.create(response.getBodyAsString()).expectNext("").verifyComplete();
    }

    @Test
    void rewriteBodyAtTheConfiguredLimit() {
        mockShenyuResult();
        final ModifyResponseRuleHandle handle = new ModifyResponseRuleHandle();
        handle.setRemoveBodyKeys(Collections.singleton("$.v"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, handle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.APPLICATION_JSON);
        final byte[] atLimit = jsonBodyOfSize(DEFAULT_LIMIT_BYTES);
        response.getHeaders().setContentLength(atLimit.length);

        StepVerifier.create(decorator.writeWith(Mono.just(response.bufferFactory().wrap(atLimit)))).verifyComplete();

        verifyBytes(response, "{}".getBytes(StandardCharsets.UTF_8));
    }

    @Test
    void applyARuleSpecificBodyLimit() {
        final ModifyResponseRuleHandle handle = new ModifyResponseRuleHandle();
        handle.setMaxBodySize(16);
        handle.setRemoveBodyKeys(Collections.singleton("$.v"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, handle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.APPLICATION_JSON);
        final byte[] body = jsonBodyOfSize(17);

        StepVerifier.create(decorator.writeWith(Mono.just(response.bufferFactory().wrap(body)))).verifyComplete();

        assertEquals(HttpStatus.PAYLOAD_TOO_LARGE, response.getStatusCode());
    }

    @Test
    void noBoundWhenTheRuleSetsZero() {
        mockShenyuResult();
        final ModifyResponseRuleHandle handle = new ModifyResponseRuleHandle();
        // Zero restores the unbounded pass-through of previous releases.
        handle.setMaxBodySize(0);
        handle.setRemoveBodyKeys(Collections.singleton("$.v"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, handle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.APPLICATION_JSON);
        final byte[] overTheDefault = jsonBodyOfSize(DEFAULT_LIMIT_BYTES + 4096);

        StepVerifier.create(decorator.writeWith(Mono.just(response.bufferFactory().wrap(overTheDefault)))).verifyComplete();

        verifyBytes(response, "{}".getBytes(StandardCharsets.UTF_8));
    }

    @Test
    void bypassBodyRewritingForEventStream() {
        final ModifyResponseRuleHandle handle = new ModifyResponseRuleHandle();
        handle.setRemoveBodyKeys(Collections.singleton("$.remove"));
        handle.setSetHeaders(Collections.singletonMap("X-Rule", "sse"));
        handle.setStatusCode(HttpStatus.CREATED.value());
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, handle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.TEXT_EVENT_STREAM);
        final byte[] event = "data: {\"remove\":true}\n\n".getBytes(StandardCharsets.UTF_8);

        StepVerifier.create(decorator.writeWith(Flux.just(response.bufferFactory().wrap(event)))).verifyComplete();

        // Header and status rules still apply when body rewriting is bypassed.
        assertEquals("sse", response.getHeaders().getFirst("X-Rule"));
        assertEquals(HttpStatus.CREATED, response.getStatusCode());
        verifyBytes(response, event);
    }

    @Test
    public void testWriteWithNonStandardStatusCode() {
        final ModifyResponseRuleHandle responseRuleHandle = new ModifyResponseRuleHandle();
        responseRuleHandle.setStatusCode(499);
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, responseRuleHandle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        final DataBuffer dataBuffer = response.bufferFactory().wrap("ok".getBytes(StandardCharsets.UTF_8));

        StepVerifier.create(decorator.writeWith(Mono.just(dataBuffer))).verifyComplete();

        assertEquals(HttpStatusCode.valueOf(499), response.getStatusCode());
    }

    @Test
    public void testWriteWithPreservesNonJsonBodyForHeaderOnlyRule() {
        final ModifyResponseRuleHandle responseRuleHandle = new ModifyResponseRuleHandle();
        responseRuleHandle.setAddHeaders(Collections.singletonMap("X-Test", "header-only"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, responseRuleHandle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.TEXT_HTML);
        final DataBuffer dataBuffer = response.bufferFactory().wrap("<p>unchanged</p>".getBytes(StandardCharsets.UTF_8));

        StepVerifier.create(decorator.writeWith(Mono.just(dataBuffer))).verifyComplete();

        assertEquals("header-only", response.getHeaders().getFirst("X-Test"));
        StepVerifier.create(response.getBodyAsString())
                .expectNext("<p>unchanged</p>")
                .verifyComplete();
    }

    @Test
    public void testReplaceHeaderKeysRenamesKeyAndKeepsValues() {
        final ModifyResponseRuleHandle responseRuleHandle = new ModifyResponseRuleHandle();
        responseRuleHandle.setReplaceHeaderKeys(Collections.singletonMap("X-Old", "X-New"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, responseRuleHandle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().add("X-Old", "abc");
        response.getHeaders().add("X-Old", "def");
        final DataBuffer dataBuffer = response.bufferFactory().wrap("{}".getBytes(StandardCharsets.UTF_8));

        StepVerifier.create(decorator.writeWith(Mono.just(dataBuffer))).verifyComplete();

        assertFalse(response.getHeaders().containsKey("X-Old"));
        assertEquals(Arrays.asList("abc", "def"), response.getHeaders().get("X-New"));
    }

    @Test
    public void testReplaceHeaderKeysLeavesMissingSourceKeyUntouched() {
        final ModifyResponseRuleHandle responseRuleHandle = new ModifyResponseRuleHandle();
        responseRuleHandle.setReplaceHeaderKeys(Collections.singletonMap("X-Missing", "X-New"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, responseRuleHandle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        final DataBuffer dataBuffer = response.bufferFactory().wrap("{}".getBytes(StandardCharsets.UTF_8));

        StepVerifier.create(decorator.writeWith(Mono.just(dataBuffer))).verifyComplete();

        assertFalse(response.getHeaders().containsKey("X-New"));
    }

    @Test
    public void testReplaceHeaderKeysSameKeyIsNoOp() {
        final ModifyResponseRuleHandle responseRuleHandle = new ModifyResponseRuleHandle();
        responseRuleHandle.setReplaceHeaderKeys(Collections.singletonMap("X-Keep", "X-Keep"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, responseRuleHandle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().add("X-Keep", "abc");
        final DataBuffer dataBuffer = response.bufferFactory().wrap("{}".getBytes(StandardCharsets.UTF_8));

        StepVerifier.create(decorator.writeWith(Mono.just(dataBuffer))).verifyComplete();

        assertEquals(Collections.singletonList("abc"), response.getHeaders().get("X-Keep"));
    }

    @Test
    public void testReplaceHeaderKeysCaseOnlyRenameIsNoOp() {
        final ModifyResponseRuleHandle responseRuleHandle = new ModifyResponseRuleHandle();
        responseRuleHandle.setReplaceHeaderKeys(Collections.singletonMap("X-Keep", "x-keep"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, responseRuleHandle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().add("X-Keep", "abc");
        final DataBuffer dataBuffer = response.bufferFactory().wrap("{}".getBytes(StandardCharsets.UTF_8));

        StepVerifier.create(decorator.writeWith(Mono.just(dataBuffer))).verifyComplete();

        assertEquals(Collections.singletonList("abc"), response.getHeaders().get("X-Keep"));
    }

    @Test
    public void testWriteWithSkipsBodyRulesForNonJsonResponse() {
        final ModifyResponseRuleHandle responseRuleHandle = new ModifyResponseRuleHandle();
        responseRuleHandle.setRemoveBodyKeys(Collections.singleton("$.value"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, responseRuleHandle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.APPLICATION_XML);
        final DataBuffer dataBuffer = response.bufferFactory().wrap("<value>unchanged</value>".getBytes(StandardCharsets.UTF_8));

        StepVerifier.create(decorator.writeWith(Mono.just(dataBuffer))).verifyComplete();

        StepVerifier.create(response.getBodyAsString())
                .expectNext("<value>unchanged</value>")
                .verifyComplete();
    }

    @Test
    public void testWriteWithPreservesUntypedNonJsonBody() {
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        final byte[] body = "not-a-json-body".getBytes(StandardCharsets.UTF_8);
        response.getHeaders().setContentLength(body.length);
        final ModifyResponsePlugin.ModifyResponseDecorator decorator = createAddBodyDecorator();

        StepVerifier.create(decorator.writeWith(Mono.just(response.bufferFactory().wrap(body)))).verifyComplete();

        assertFalse(response.getHeaders().containsKey(HttpHeaders.CONTENT_TYPE));
        assertEquals(body.length, response.getHeaders().getContentLength());
        StepVerifier.create(response.getBodyAsString()).expectNext("not-a-json-body").verifyComplete();
    }

    @ParameterizedTest
    @ValueSource(strings = {"application/json", "application/problem+json"})
    public void testWriteWithRejectsInvalidDeclaredJson(final String contentType) {
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.parseMediaType(contentType));
        final DataBuffer body = response.bufferFactory().wrap("not-a-json-body".getBytes(StandardCharsets.UTF_8));

        StepVerifier.create(createAddBodyDecorator().writeWith(Mono.just(body))).expectError(ShenyuException.class).verify();
    }

    private ModifyResponsePlugin.ModifyResponseDecorator createAddBodyDecorator() {
        final ModifyResponseRuleHandle responseRuleHandle = new ModifyResponseRuleHandle();
        final ParamMappingRuleHandle.ParamMapInfo addBodyKey = new ParamMappingRuleHandle.ParamMapInfo();
        addBodyKey.setPath("$");
        addBodyKey.setKey("added");
        addBodyKey.setValue("true");
        responseRuleHandle.setAddBodyKeys(Collections.singletonList(addBodyKey));
        return new ModifyResponsePlugin.ModifyResponseDecorator(exchange, responseRuleHandle);
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    public void testWriteWithModifiesJsonBodyForPlainOrAbsentContentType(final boolean plainText) {
        mockShenyuResult();
        final ModifyResponsePlugin.ModifyResponseDecorator decorator = createAddBodyDecorator();
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        if (plainText) {
            response.getHeaders().setContentType(MediaType.TEXT_PLAIN);
        }
        final DataBuffer dataBuffer = response.bufferFactory().wrap("{\"value\":true}".getBytes(StandardCharsets.UTF_8));

        StepVerifier.create(decorator.writeWith(Mono.just(dataBuffer))).verifyComplete();

        assertEquals(plainText ? MediaType.TEXT_PLAIN : MediaType.APPLICATION_JSON, response.getHeaders().getContentType());
        StepVerifier.create(response.getBodyAsString())
                .expectNext("{\"value\":true,\"added\":\"true\"}")
                .verifyComplete();
    }

    @Test
    public void testWriteWithPreservesConfiguredContentTypeWithBodyChanges() {
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        when(applicationContext.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);
        final ModifyResponseRuleHandle responseRuleHandle = new ModifyResponseRuleHandle();
        final MediaType contentType = MediaType.parseMediaType("application/xml;charset=UTF-8");
        responseRuleHandle.setSetHeaders(Collections.singletonMap(HttpHeaders.CONTENT_TYPE, contentType.toString()));
        responseRuleHandle.setRemoveBodyKeys(Collections.singleton("$.remove"));
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.APPLICATION_JSON);
        response.getHeaders().setContentLength(999);
        exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR,
                ResponseEntity.ok().contentType(MediaType.APPLICATION_JSON).body(Flux.empty()));
        final DataBuffer body = response.bufferFactory().wrap("{\"value\":true,\"remove\":true}".getBytes(StandardCharsets.UTF_8));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, responseRuleHandle);

        StepVerifier.create(decorator.writeWith(Mono.just(body))).verifyComplete();

        assertEquals(contentType, response.getHeaders().getContentType());
        assertEquals("{\"value\":true}".getBytes(StandardCharsets.UTF_8).length, response.getHeaders().getContentLength());
        StepVerifier.create(response.getBodyAsString()).expectNext("{\"value\":true}").verifyComplete();
    }

    @Test
    public void testGetOrder() {
        assertEquals(modifyResponsePlugin.getOrder(), PluginEnum.MODIFY_RESPONSE.getCode());
    }

    @Test
    public void testClaimedResultPassesThroughTheBodyRewriteDecorator() {
        ApplicationContext context = mock(ApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(context);
        ModifyResponseRuleHandle rule = new ModifyResponseRuleHandle();
        rule.setRemoveBodyKeys(Collections.singleton("$.remove"));
        ModifyResponsePlugin.ModifyResponseDecorator decorator = new ModifyResponsePlugin.ModifyResponseDecorator(exchange, rule);
        ServerWebExchange decorated = exchange.mutate().response(decorator).build();
        StepVerifier.create(org.apache.shenyu.plugin.api.utils.WebFluxResultUtils.result(decorated,
                Collections.singletonMap("remove", true))).verifyComplete();
        MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        StepVerifier.create(response.getBodyAsString()).expectNext("{}").verifyComplete();
        StepVerifier.create(org.apache.shenyu.plugin.api.utils.WebFluxResultUtils.result(exchange, "competing"))
                .expectErrorMessage("Response output already started").verify();
    }

    @Test
    public void testNamed() {
        assertEquals(modifyResponsePlugin.named(), PluginEnum.MODIFY_RESPONSE.getName());
    }

    @Test
    public void testSkip() {
        assertFalse(modifyResponsePlugin.skip(exchange));
    }

    @ParameterizedTest
    @CsvSource(delimiter = '|', value = {
        "text/plain;charset=ISO-8859-1      | ISO-8859-1 |                                  | ISO-8859-1",
        "text/plain;charset=UTF-16LE        | UTF-16LE   |                                  | UTF-16LE",
        "application/json;charset=ISO-8859-1 | ISO-8859-1 |                                  | ISO-8859-1",
        "application/problem+json;charset=UTF-16LE | UTF-16LE |                              | UTF-16LE",
        "application/json;charset=UTF-16    | UTF-16     |                                  | UTF-16",
        "text/plain;charset=ISO-8859-1      | ISO-8859-1 | text/plain;charset=UTF-8         | UTF-8",
        "application/json                  | UTF-8      | application/json;charset=UTF-16LE | UTF-16LE",
        "                                  | UTF-8      | text/plain;charset=ISO-8859-1    | ISO-8859-1",
        "text/plain;charset=unknown         | UTF-8      | text/plain;charset=UTF-16LE      | UTF-16LE",
        "application/json;charset=          | UTF-8      | application/json;charset=UTF-8   | UTF-8",
        "text/plain;charset=UTF-8           | UTF-8      | text/plain;charset=US-ASCII      | UTF-8",
        "text/plain;charset=x-unknown       | UTF-8      |                                  | UTF-8",
        "text/plain;charset=                | UTF-8      |                                  | UTF-8",
        "text/plain                        | UTF-8      |                                  | UTF-8",
        "                                  | UTF-8      |                                  | UTF-8"
    })
    void rewriteUsingOriginalAndEffectiveCharsets(final String upstream, final String inputCharset,
                                                 final String replacement, final String outputCharset) {
        final ModifyResponseRuleHandle handle = new ModifyResponseRuleHandle();
        if (Objects.nonNull(replacement)) {
            handle.setSetHeaders(Collections.singletonMap(HttpHeaders.CONTENT_TYPE, replacement));
        }
        verifyRewrite(handle, upstream, Charset.forName(inputCharset), Charset.forName(outputCharset));
    }

    @Test
    void rewriteInUtf8WhenRuleRemovesContentType() {
        final ModifyResponseRuleHandle handle = new ModifyResponseRuleHandle();
        handle.setRemoveHeaderKeys(Collections.singleton("content-type"));
        final MediaType type = MediaType.parseMediaType("text/plain;charset=ISO-8859-1");
        exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, ResponseEntity.ok().contentType(type).body(Flux.empty()));
        verifyRewrite(handle, type.toString(), StandardCharsets.ISO_8859_1, StandardCharsets.UTF_8);
    }

    @Test
    void useDefaultContentTypeWhenRuleRemovesAbsentHeader() {
        mockShenyuResult();
        final ModifyResponseRuleHandle handle = new ModifyResponseRuleHandle();
        handle.setRemoveHeaderKeys(Collections.singleton(HttpHeaders.CONTENT_TYPE));
        handle.setRemoveBodyKeys(Collections.singleton("$.remove"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, handle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        final byte[] body = "{\"value\":\"café\",\"remove\":true}".getBytes(StandardCharsets.UTF_8);
        response.getHeaders().setContentLength(body.length);

        StepVerifier.create(decorator.writeWith(Mono.just(response.bufferFactory().wrap(body)))).verifyComplete();

        final byte[] expected = "{\"value\":\"café\"}".getBytes(StandardCharsets.UTF_8);
        assertEquals(MediaType.APPLICATION_JSON, response.getHeaders().getContentType());
        assertEquals(expected.length, response.getHeaders().getContentLength());
        verifyBytes(response, expected);
    }

    private void verifyRewrite(final ModifyResponseRuleHandle handle, final String upstream,
                               final Charset inputCharset, final Charset outputCharset) {
        mockShenyuResult();
        handle.setRemoveBodyKeys(Collections.singleton("$.remove"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, handle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        if (Objects.nonNull(upstream)) {
            response.getHeaders().set(HttpHeaders.CONTENT_TYPE, upstream);
        }
        final byte[] body = "{\"value\":\"café\",\"remove\":true}".getBytes(inputCharset);
        response.getHeaders().setContentLength(body.length);
        StepVerifier.create(decorator.writeWith(Mono.just(response.bufferFactory().wrap(body)))).verifyComplete();

        final byte[] expected = "{\"value\":\"café\"}".getBytes(outputCharset);
        final MediaType type = response.getHeaders().getContentType();
        if (Objects.nonNull(handle.getRemoveHeaderKeys()) && !handle.getRemoveHeaderKeys().isEmpty()) {
            assertFalse(response.getHeaders().containsKey(HttpHeaders.CONTENT_TYPE));
        } else {
            assertEquals(outputCharset, Objects.requireNonNullElse(type.getCharset(), StandardCharsets.UTF_8));
        }
        assertEquals(expected.length, response.getHeaders().getContentLength());
        verifyBytes(response, expected);
    }

    @Test
    void rewriteAcrossBuffersKeepsByteArrayResultContract() {
        final DefaultShenyuResult result = spy(new DefaultShenyuResult());
        final ApplicationContext applicationContext = mock(ApplicationContext.class);
        when(applicationContext.getBean(ShenyuResult.class)).thenReturn(result);
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);
        final ModifyResponseRuleHandle handle = new ModifyResponseRuleHandle();
        handle.setRemoveBodyKeys(Collections.singleton("$.remove"));
        handle.setSetHeaders(Collections.singletonMap(HttpHeaders.CONTENT_TYPE, "application/problem+json;charset=UTF-16LE"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, handle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.APPLICATION_JSON);
        final byte[] body = "{\"value\":\"é\",\"remove\":true}".getBytes(StandardCharsets.UTF_8);
        final int split = "{\"value\":\"".length() + 1;
        final Flux<DataBuffer> buffers = Flux.just(response.bufferFactory().wrap(Arrays.copyOfRange(body, 0, split)),
                response.bufferFactory().wrap(Arrays.copyOfRange(body, split, body.length)));

        StepVerifier.create(decorator.writeWith(buffers)).verifyComplete();

        final byte[] expected = "{\"value\":\"é\"}".getBytes(StandardCharsets.UTF_16LE);
        verify(result).format(exchange, expected);
        verify(result).result(exchange, expected);
        assertEquals("application/problem+json;charset=UTF-16LE", response.getHeaders().getFirst(HttpHeaders.CONTENT_TYPE));
        assertEquals(expected.length, response.getHeaders().getContentLength());
        verifyBytes(response, expected);
    }

    @Test
    void rejectMalformedDeclaredJsonRatherThanSubstitutingCharacters() {
        final ModifyResponseRuleHandle handle = new ModifyResponseRuleHandle();
        handle.setRemoveBodyKeys(Collections.singleton("$.remove"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, handle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.APPLICATION_JSON);
        final byte[] malformed = "{\"value\":\"café\",\"remove\":true}".getBytes(StandardCharsets.ISO_8859_1);

        StepVerifier.create(decorator.writeWith(Mono.just(response.bufferFactory().wrap(malformed))))
                .expectError(ShenyuException.class).verify();
    }

    @Test
    void passThroughUndecodableNonJsonWithoutReplacingBytes() {
        final ModifyResponseRuleHandle handle = new ModifyResponseRuleHandle();
        handle.setRemoveBodyKeys(Collections.singleton("$.remove"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, handle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.TEXT_PLAIN);
        final byte[] original = "{\"value\":\"café\",\"remove\":true}".getBytes(StandardCharsets.ISO_8859_1);

        StepVerifier.create(decorator.writeWith(Mono.just(response.bufferFactory().wrap(original)))).verifyComplete();
        verifyBytes(response, original);
    }

    @Test
    void skipCharsetParsingWhenOnlyHeadersChange() {
        final ModifyResponseRuleHandle handle = new ModifyResponseRuleHandle();
        handle.setSetHeaders(Collections.singletonMap(HttpHeaders.CONTENT_TYPE, "application/octet-stream"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, handle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().set(HttpHeaders.CONTENT_TYPE, "text/plain;charset=unknown");
        final byte[] bytes = "café".getBytes(StandardCharsets.ISO_8859_1);

        StepVerifier.create(decorator.writeWith(Mono.just(response.bufferFactory().wrap(bytes)))).verifyComplete();
        assertEquals(MediaType.APPLICATION_OCTET_STREAM, response.getHeaders().getContentType());
        verifyBytes(response, bytes);
    }

    /**
     * A client that accepts gzip gets the answer of the upstream compressed, and the rules must still apply.
     */
    @Test
    void rewriteGzipBody() throws IOException {
        mockShenyuResult();
        final ModifyResponseRuleHandle handle = new ModifyResponseRuleHandle();
        handle.setRemoveBodyKeys(Collections.singleton("$.password"));
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.APPLICATION_JSON);
        response.getHeaders().set(HttpHeaders.CONTENT_ENCODING, "gzip");
        final byte[] body = gzip("{\"name\":\"café\",\"password\":\"secret\"}");
        response.getHeaders().setContentLength(body.length);

        StepVerifier.create(new ModifyResponsePlugin.ModifyResponseDecorator(exchange, handle)
                .writeWith(Mono.just(response.bufferFactory().wrap(body)))).verifyComplete();

        final byte[] expected = "{\"name\":\"café\"}".getBytes(StandardCharsets.UTF_8);
        assertFalse(response.getHeaders().containsKey(HttpHeaders.CONTENT_ENCODING));
        assertEquals(expected.length, response.getHeaders().getContentLength());
        verifyBytes(response, expected);
    }

    @Test
    void passThroughGzipNonJsonUnchanged() throws IOException {
        final ModifyResponseRuleHandle handle = new ModifyResponseRuleHandle();
        handle.setRemoveBodyKeys(Collections.singleton("$.password"));
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.TEXT_HTML);
        response.getHeaders().set(HttpHeaders.CONTENT_ENCODING, "gzip");
        final byte[] body = gzip("<html></html>");

        StepVerifier.create(new ModifyResponsePlugin.ModifyResponseDecorator(exchange, handle)
                .writeWith(Mono.just(response.bufferFactory().wrap(body)))).verifyComplete();

        assertEquals("gzip", response.getHeaders().getFirst(HttpHeaders.CONTENT_ENCODING));
        verifyBytes(response, body);
    }

    private byte[] gzip(final String text) throws IOException {
        final ByteArrayOutputStream compressed = new ByteArrayOutputStream();
        try (GZIPOutputStream output = new GZIPOutputStream(compressed)) {
            output.write(text.getBytes(StandardCharsets.UTF_8));
        }
        return compressed.toByteArray();
    }

    private void verifyBytes(final MockServerHttpResponse response, final byte[] expected) {
        StepVerifier.create(response.getBody()).assertNext(buffer -> {
            final byte[] actual = new byte[buffer.readableByteCount()];
            try {
                buffer.read(actual);
                assertArrayEquals(expected, actual);
            } finally {
                DataBufferUtils.release(buffer);
            }
        }).verifyComplete();
    }

    private void mockShenyuResult() {
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        when(applicationContext.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);
    }

    private static byte[] jsonBodyOfSize(final int size) {
        StringBuilder builder = new StringBuilder(size);
        builder.append("{\"v\":\"");
        final int padding = size - builder.length() - 2;
        for (int index = 0; index < padding; index++) {
            builder.append('a');
        }
        builder.append("\"}");
        return builder.toString().getBytes(StandardCharsets.UTF_8);
    }

    @Test
    public void testWriteWithSkipsBodyRulesWhosePathIsMissing() {
        mockShenyuResult();
        final ModifyResponseRuleHandle responseRuleHandle = new ModifyResponseRuleHandle();
        final ParamMappingRuleHandle.ParamMapInfo missing = new ParamMappingRuleHandle.ParamMapInfo();
        missing.setPath("$");
        missing.setKey("name");
        missing.setValue("realName");
        final ParamMappingRuleHandle.ParamMapInfo present = new ParamMappingRuleHandle.ParamMapInfo();
        present.setPath("$");
        present.setKey("value");
        present.setValue("result");
        responseRuleHandle.setReplaceBodyKeys(Arrays.asList(missing, present));
        responseRuleHandle.setRemoveBodyKeys(Collections.singleton("$.user.password"));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, responseRuleHandle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.APPLICATION_JSON);
        final DataBuffer dataBuffer = response.bufferFactory().wrap("{\"value\":true}".getBytes(StandardCharsets.UTF_8));

        StepVerifier.create(decorator.writeWith(Mono.just(dataBuffer))).verifyComplete();

        StepVerifier.create(response.getBodyAsString())
                .expectNext("{\"result\":true}")
                .verifyComplete();
    }
}

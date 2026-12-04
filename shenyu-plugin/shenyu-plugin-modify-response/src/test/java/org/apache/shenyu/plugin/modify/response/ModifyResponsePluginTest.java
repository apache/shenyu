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
import org.junit.jupiter.params.provider.NullSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.junit.jupiter.MockitoExtension;
import org.reactivestreams.Publisher;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.context.ApplicationContext;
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

import java.net.InetSocketAddress;
import java.nio.charset.Charset;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.Map;
import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.when;

/**
 * The Test Case For ModifyResponse.
 */
@ExtendWith(MockitoExtension.class)
public final class ModifyResponsePluginTest {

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
    public void testWriteWithModifiesJsonBodyForNonJsonContentType() {
        mockShenyuResult();
        final ModifyResponseRuleHandle responseRuleHandle = new ModifyResponseRuleHandle();
        final ParamMappingRuleHandle.ParamMapInfo addBodyKey = new ParamMappingRuleHandle.ParamMapInfo();
        addBodyKey.setPath("$");
        addBodyKey.setKey("added");
        addBodyKey.setValue("true");
        responseRuleHandle.setAddBodyKeys(Collections.singletonList(addBodyKey));
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, responseRuleHandle);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(MediaType.TEXT_PLAIN);
        final DataBuffer dataBuffer = response.bufferFactory().wrap("{\"value\":true}".getBytes(StandardCharsets.UTF_8));

        StepVerifier.create(decorator.writeWith(Mono.just(dataBuffer))).verifyComplete();

        assertEquals(MediaType.TEXT_PLAIN, response.getHeaders().getContentType());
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

    @ParameterizedTest
    @CsvSource({
        "application/json;charset=ISO-8859-1, application/json;charset=ISO-8859-1",
        "application/json;charset=UTF-16LE, application/json;charset=UTF-16LE",
        "text/plain;charset=ISO-8859-1, text/plain;charset=ISO-8859-1",
        "text/plain;charset=UTF-16LE, text/plain;charset=UTF-16LE",
        "application/json;charset=ISO-8859-1, application/json;charset=UTF-8",
        "application/json;charset=UTF-8, text/plain;charset=UTF-16LE",
        "application/problem+json;charset=ISO-8859-1, application/problem+json;charset=ISO-8859-1",
        "application/vnd.example+json;charset=UTF-16LE, application/json;charset=UTF-8",
        "application/json, application/json",
        "text/plain, text/plain"
    })
    public void testWriteWithUsesOriginalAndConfiguredCharsets(final String originalContentType, final String configuredContentType) {
        mockShenyuResult();
        final ModifyResponseRuleHandle responseRuleHandle = new ModifyResponseRuleHandle();
        responseRuleHandle.setRemoveBodyKeys(Collections.singleton("$.remove"));
        if (!originalContentType.equals(configuredContentType)) {
            responseRuleHandle.setSetHeaders(Collections.singletonMap(HttpHeaders.CONTENT_TYPE, configuredContentType));
        }
        final MediaType inputType = MediaType.parseMediaType(originalContentType);
        final MediaType outputType = MediaType.parseMediaType(configuredContentType);
        final Charset inputCharset = Objects.requireNonNullElse(inputType.getCharset(), StandardCharsets.UTF_8);
        final Charset outputCharset = Objects.requireNonNullElse(outputType.getCharset(), StandardCharsets.UTF_8);
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        final ModifyResponsePlugin.ModifyResponseDecorator decorator =
                new ModifyResponsePlugin.ModifyResponseDecorator(exchange, responseRuleHandle);
        response.getHeaders().setContentType(inputType);
        final DataBuffer body = response.bufferFactory().wrap("{\"value\":\"café\",\"remove\":true}".getBytes(inputCharset));

        StepVerifier.create(decorator.writeWith(Mono.just(body))).verifyComplete();

        assertEquals(outputType, response.getHeaders().getContentType());
        StepVerifier.create(response.getBodyAsString()).expectNext("{\"value\":\"café\"}").verifyComplete();
        assertEquals("{\"value\":\"café\"}".getBytes(outputCharset).length, response.getHeaders().getContentLength());
    }

    @ParameterizedTest
    @NullSource
    @ValueSource(strings = {"application/json;charset=foo", "application/json;charset="})
    public void testWriteWithRepairsMissingOrInvalidUpstreamCharset(final String upstreamContentType) {
        mockShenyuResult();
        final ModifyResponseRuleHandle rule = new ModifyResponseRuleHandle();
        rule.setRemoveBodyKeys(Collections.singleton("$.remove"));
        rule.setSetHeaders(Collections.singletonMap(HttpHeaders.CONTENT_TYPE, "application/json;charset=UTF-16LE"));
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        if (Objects.nonNull(upstreamContentType)) {
            response.getHeaders().set(HttpHeaders.CONTENT_TYPE, upstreamContentType);
        }
        final ModifyResponsePlugin.ModifyResponseDecorator decorator = new ModifyResponsePlugin.ModifyResponseDecorator(exchange, rule);
        final DataBuffer body = response.bufferFactory().wrap("{\"value\":\"café\",\"remove\":true}".getBytes(StandardCharsets.UTF_8));

        StepVerifier.create(decorator.writeWith(Mono.just(body))).verifyComplete();

        assertEquals(StandardCharsets.UTF_16LE, response.getHeaders().getContentType().getCharset());
        assertEquals("{\"value\":\"café\"}".getBytes(StandardCharsets.UTF_16LE).length, response.getHeaders().getContentLength());
        StepVerifier.create(response.getBodyAsString()).expectNext("{\"value\":\"café\"}").verifyComplete();
    }

    @Test
    public void testWriteWithKeepsRemovedContentTypeAbsent() {
        mockShenyuResult();
        final MediaType upstreamType = MediaType.parseMediaType("application/json;charset=ISO-8859-1");
        final ModifyResponseRuleHandle rule = new ModifyResponseRuleHandle();
        rule.setRemoveHeaderKeys(Collections.singleton("content-type"));
        rule.setRemoveBodyKeys(Collections.singleton("$.remove"));
        final MockServerHttpResponse response = (MockServerHttpResponse) exchange.getResponse();
        response.getHeaders().setContentType(upstreamType);
        exchange.getAttributes().put(Constants.CLIENT_RESPONSE_ATTR, ResponseEntity.ok().contentType(upstreamType).build());
        final ModifyResponsePlugin.ModifyResponseDecorator decorator = new ModifyResponsePlugin.ModifyResponseDecorator(exchange, rule);
        final DataBuffer body = response.bufferFactory().wrap("{\"value\":\"café\",\"remove\":true}".getBytes(StandardCharsets.ISO_8859_1));

        StepVerifier.create(decorator.writeWith(Mono.just(body))).verifyComplete();

        assertNull(response.getHeaders().getContentType());
        StepVerifier.create(response.getBodyAsString()).expectNext("{\"value\":\"café\"}").verifyComplete();
        assertEquals("{\"value\":\"café\"}".getBytes(StandardCharsets.UTF_8).length, response.getHeaders().getContentLength());
    }

    @Test
    public void testGetOrder() {
        assertEquals(modifyResponsePlugin.getOrder(), PluginEnum.MODIFY_RESPONSE.getCode());
    }

    @Test
    public void testNamed() {
        assertEquals(modifyResponsePlugin.named(), PluginEnum.MODIFY_RESPONSE.getName());
    }

    @Test
    public void testSkip() {
        assertFalse(modifyResponsePlugin.skip(exchange));
    }

    private void mockShenyuResult() {
        ApplicationContext applicationContext = mock(ApplicationContext.class);
        when(applicationContext.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);
    }
}

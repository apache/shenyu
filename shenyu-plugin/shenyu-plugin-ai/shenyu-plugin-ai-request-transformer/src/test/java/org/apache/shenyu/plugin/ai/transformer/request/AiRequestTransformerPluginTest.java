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

package org.apache.shenyu.plugin.ai.transformer.request;

import com.google.gson.JsonSyntaxException;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.plugin.AiRequestTransformerConfig;
import org.apache.shenyu.common.enums.AiModelProviderEnum;
import org.apache.shenyu.common.dto.convert.rule.AiRequestTransformerHandle;
import org.apache.shenyu.common.utils.Singleton;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.common.spring.ai.AiModelFactory;
import org.apache.shenyu.plugin.ai.common.spring.ai.registry.AiModelFactoryRegistry;
import org.apache.shenyu.plugin.ai.transformer.request.cache.ChatClientCache;
import org.apache.shenyu.plugin.ai.transformer.request.handler.AiRequestTransformerPluginHandler;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.utils.RequestUrlUtils;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.NullSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;
import org.springframework.ai.chat.client.ChatClient;
import org.springframework.ai.chat.model.ChatModel;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.core.io.buffer.DefaultDataBufferFactory;
import org.springframework.http.HttpHeaders;
import org.springframework.http.MediaType;
import org.springframework.http.codec.HttpMessageReader;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.reactive.function.server.HandlerStrategies;
import org.springframework.web.reactive.function.server.ServerRequest;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Consumer;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.RETURNS_DEEP_STUBS;
import static org.mockito.Mockito.any;
import static org.mockito.Mockito.anyString;
import static org.mockito.Mockito.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class AiRequestTransformerPluginTest {

    private AiModelFactoryRegistry aiModelFactoryRegistry;

    private ChatClientCache chatClientCache;

    private ShenyuPluginChain chain;

    private AiRequestTransformerPlugin plugin;

    @BeforeEach
    void setUp() {

        aiModelFactoryRegistry = mock(AiModelFactoryRegistry.class);
        chatClientCache = mock(ChatClientCache.class);
        chain = mock(ShenyuPluginChain.class);
        plugin = new AiRequestTransformerPlugin(aiModelFactoryRegistry);
    }

    @Test
    void testDoExecuteWithMissingConfigurations() {

        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test").build());
        RuleData rule = new RuleData();
        rule.setId("test-request-rule-id");
        rule.setSelectorId("test-selector-id");

        when(chain.execute(exchange)).thenReturn(Mono.empty());

        SelectorData selector = new SelectorData();
        StepVerifier.create(plugin.doExecute(exchange, chain, selector, rule))
                .verifyComplete();

        verify(chain).execute(exchange);
    }

    @ParameterizedTest
    @ValueSource(strings = {
            "[{\"generated\":\"array\",\"nested\":[[1,2],true,null],\"number\":12345678901234567890},1,true,null]",
            "[]",
            "{\n  \"generated\": \"object\",\n  \"items\": [1,true],\n  \"missing\": null\n}",
            "{\"a\":[[1,2]]}"
    })
    void testDoExecuteWithValidConfigurations(final String body) {
        AiRequestTransformerHandle handle = new AiRequestTransformerHandle();
        handle.setProvider("TEST_PROVIDER");
        handle.setBaseUrl("http://test.com");
        handle.setApiKey("test-api-key");
        handle.setModel("test-model");

        ChatClient mockClient = mock(ChatClient.class, RETURNS_DEEP_STUBS);
        String aiResponse = "POST /test HTTP/1.1\nContent-Type: application/json\n\n" + body;
        when(mockClient.prompt().user(anyString()).stream().content()).thenReturn(Flux.just(aiResponse));
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .header(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_JSON_VALUE)
                .body("[{\"original\":true}]"));
        RuleData rule = new RuleData();
        rule.setId("test-json-body-rule-id");
        rule.setSelectorId("test-selector-id");
        when(chatClientCache.getClient(rule.getId())).thenReturn(mockClient);
        List<HttpMessageReader<?>> readers = HandlerStrategies.withDefaults().messageReaders();
        AtomicReference<String> downstreamBody = new AtomicReference<>();
        when(chain.execute(any(ServerWebExchange.class))).thenAnswer(invocation ->
                ServerRequest.create(invocation.getArgument(0), readers).bodyToMono(String.class)
                        .doOnNext(downstreamBody::set).then());

        String cacheKey = CacheKeyUtils.INST.getKey(rule);
        AiRequestTransformerPluginHandler.CACHED_HANDLE.get().cachedHandle(cacheKey, handle);
        try (MockedStatic<ChatClientCache> mockedCache = mockStatic(ChatClientCache.class)) {
            mockedCache.when(ChatClientCache::getInstance).thenReturn(chatClientCache);
            StepVerifier.create(plugin.doExecute(exchange, chain, new SelectorData(), rule)).verifyComplete();

            assertEquals(body, downstreamBody.get());
            verify(chain).execute(any(ServerWebExchange.class));
        } finally {
            AiRequestTransformerPluginHandler.CACHED_HANDLE.get().removeHandle(cacheKey);
        }
    }

    @Test
    void testDownstreamFailurePropagatesWithoutReenteringChain() {
        AtomicInteger cursor = new AtomicInteger();
        IllegalStateException downstreamFailure = new IllegalStateException("downstream failure");
        ShenyuPluginChain advancingChain = ignored -> Mono.defer(() -> cursor.getAndIncrement() == 0
                ? Mono.error(downstreamFailure) : Mono.empty());
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .contentType(MediaType.APPLICATION_JSON).body("{}"));
        RuleData rule = new RuleData();
        rule.setId("downstream-failure-rule-id");
        rule.setSelectorId("test-selector-id");

        invokeWithModel(exchange, Flux.just("POST /test HTTP/1.1\nContent-Type: application/json\n\n{}"), advancingChain, rule,
            result -> StepVerifier.create(result)
                    .expectErrorMatches(error -> error == downstreamFailure)
                    .verify());

        assertEquals(1, cursor.get());
    }

    @Test
    void testDownstreamPublisherSubscribedOnce() {
        AtomicInteger subscriptions = new AtomicInteger();
        IllegalStateException downstreamFailure = new IllegalStateException("downstream failure");
        ShenyuPluginChain failingChain = ignored -> Mono.<Void>error(downstreamFailure)
                .doOnSubscribe(subscription -> subscriptions.incrementAndGet());
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .contentType(MediaType.APPLICATION_JSON).body("{}"));
        RuleData rule = new RuleData();
        rule.setId("downstream-subscription-rule-id");
        rule.setSelectorId("test-selector-id");

        invokeWithModel(exchange, Flux.just("POST /test HTTP/1.1\nContent-Type: application/json\n\n{}"), failingChain, rule,
            result -> StepVerifier.create(result)
                    .expectErrorMatches(error -> error == downstreamFailure)
                    .verify());

        assertEquals(1, subscriptions.get());
    }

    @Test
    void testModelFailureProceedsWithoutTransformation() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .contentType(MediaType.APPLICATION_JSON).body("{}"));
        RuleData rule = new RuleData();
        rule.setId("model-failure-rule-id");
        rule.setSelectorId("test-selector-id");
        AtomicReference<String> downstreamBody = new AtomicReference<>();
        ShenyuPluginChain readingChain = downstream -> DataBufferUtils.join(downstream.getRequest().getBody())
                .doOnNext(buffer -> {
                    downstreamBody.set(buffer.toString(StandardCharsets.UTF_8));
                    DataBufferUtils.release(buffer);
                }).then();

        invokeWithModel(exchange, Flux.error(new IllegalStateException("model failure")), readingChain, rule,
            result -> StepVerifier.create(result).verifyComplete());

        assertEquals("{}", downstreamBody.get());
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void testOneShotRequestBodyIsReadOnceAndReplayed(final boolean modelFails) {
        String original = "{\"original\":true}";
        AtomicInteger subscriptions = new AtomicInteger();
        Flux<DataBuffer> oneShotBody = Flux.defer(() -> subscriptions.getAndIncrement() == 0
                ? Flux.just(new DefaultDataBufferFactory().wrap(original.getBytes(StandardCharsets.UTF_8)))
                : Flux.error(new IllegalStateException("request body already consumed")));
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .contentType(MediaType.APPLICATION_JSON).body(oneShotBody));
        AtomicReference<String> downstreamBody = new AtomicReference<>();
        ShenyuPluginChain readingChain = downstream -> DataBufferUtils.join(downstream.getRequest().getBody())
                .doOnNext(buffer -> {
                    downstreamBody.set(buffer.toString(StandardCharsets.UTF_8));
                    DataBufferUtils.release(buffer);
                }).then();
        Flux<String> model = modelFails ? Flux.error(new IllegalStateException("model unavailable"))
                : Flux.just("POST /test HTTP/1.1\nContent-Type: application/json\n\n{\"transformed\":true}");
        RuleData rule = new RuleData();
        rule.setId("one-shot-body-rule-id");
        rule.setSelectorId("test-selector-id");

        invokeWithModel(exchange, model, readingChain, rule,
            result -> StepVerifier.create(result).verifyComplete());

        assertEquals(modelFails ? original : "{\"transformed\":true}", downstreamBody.get());
        assertEquals(1, subscriptions.get());
    }

    @ParameterizedTest
    @CsvSource({
            "application/json, , application/json",
            "application/json;charset=ISO-8859-1;profile=original, , application/json;charset=UTF-8;profile=original",
            "application/json;profile=original, application/json;profile=generated, application/json;profile=generated",
            "application/json;charset=ISO-8859-1, application/json;charset=ISO-8859-1;profile=generated, application/json;charset=UTF-8;profile=generated"
    })
    void testGeneratedHeadersReachDownstream(final String originalType, final String generatedType, final String expectedType) {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/original")
                .contentType(MediaType.parseMediaType(originalType)).header("X-Display-Mode", "before").header("X-Obsolete", "old").body("{}"));
        String aiResponse = "POST /translated HTTP/1.1\r\n" + (Objects.nonNull(generatedType) ? "Content-Type: " + generatedType + "\r\n" : "")
                + "x-display-mode: after\r\nX-Tag: one\r\nX-Tag: two\r\n\r\n{\"city\":\"東京\"}";
        RuleData rule = RuleData.builder().selectorId("test-selector-id").id("generated-headers-rule-id").build();
        ShenyuPluginChain downstream = current -> {
            assertEquals("/translated", current.getRequest().getURI().getPath());
            HttpHeaders headers = current.getRequest().getHeaders();
            assertEquals("after", headers.getFirst("X-Display-Mode"));
            assertEquals(List.of("one", "two"), headers.get("X-Tag"));
            assertEquals("old", headers.getFirst("X-Obsolete"));
            assertEquals(MediaType.parseMediaType(expectedType), headers.getContentType());
            assertFalse(headers.containsHeader(HttpHeaders.CONTENT_LENGTH));
            assertEquals("chunked", headers.getFirst(HttpHeaders.TRANSFER_ENCODING));
            return ServerRequest.create(current, HandlerStrategies.withDefaults().messageReaders()).bodyToMono(String.class)
                    .doOnSuccess(body -> assertEquals("{\"city\":\"東京\"}", body)).then();
        };

        invokeWithModel(exchange, Flux.just(aiResponse), downstream, rule, result -> StepVerifier.create(result).verifyComplete());
    }

    @Test
    void testAnswerWithoutHeadersKeepsOriginalHeaders() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/original")
                .contentType(MediaType.APPLICATION_JSON).header("X-Display-Mode", "before").body("{}"));
        RuleData rule = RuleData.builder().selectorId("test-selector-id").id("empty-headers-rule-id").build();
        ShenyuPluginChain downstream = current -> {
            assertEquals("before", current.getRequest().getHeaders().getFirst("X-Display-Mode"));
            assertEquals(MediaType.APPLICATION_JSON, current.getRequest().getHeaders().getContentType());
            return ServerRequest.create(current, HandlerStrategies.withDefaults().messageReaders()).bodyToMono(String.class)
                    .doOnSuccess(body -> assertEquals("{\"translated\":true}", body)).then();
        };
        String aiResponse = "POST /translated HTTP/1.1\r\n\r\n{\"translated\":true}";

        invokeWithModel(exchange, Flux.just(aiResponse), downstream, rule, result -> StepVerifier.create(result).verifyComplete());
    }

    @ParameterizedTest
    @CsvSource({
            "text/plain, text/plain, text/plain",
            "text/plain;charset=ISO-8859-1, , text/plain;charset=ISO-8859-1",
            ", , "
    })
    void testGeneratedHeadersKeepFramingOfUnchangedBody(final String originalType, final String generatedType, final String expectedType) {
        MockServerHttpRequest.BodyBuilder request = MockServerHttpRequest.post("/original").contentLength(5);
        if (Objects.nonNull(originalType)) {
            request.contentType(MediaType.parseMediaType(originalType));
        }
        MockServerWebExchange exchange = MockServerWebExchange.from(request.body("hello"));
        RuleData rule = RuleData.builder().selectorId("test-selector-id").id("unchanged-body-rule-id").build();
        String aiResponse = "POST /original HTTP/1.1\r\n" + (Objects.nonNull(generatedType) ? "Content-Type: " + generatedType + "\r\n" : "")
                + "Content-Length: 9\r\nX-Tag: new\r\n\r\ngenerated";
        ShenyuPluginChain downstream = current -> {
            HttpHeaders headers = current.getRequest().getHeaders();
            assertEquals("new", headers.getFirst("X-Tag"));
            assertEquals(expectedType, headers.getFirst(HttpHeaders.CONTENT_TYPE));
            assertEquals(5, headers.getContentLength());
            assertFalse(headers.containsHeader(HttpHeaders.TRANSFER_ENCODING));
            return ServerRequest.create(current, HandlerStrategies.withDefaults().messageReaders()).bodyToMono(String.class)
                    .doOnSuccess(body -> assertEquals("hello", body)).then();
        };

        invokeWithModel(exchange, Flux.just(aiResponse), downstream, rule, result -> StepVerifier.create(result).verifyComplete());
    }

    @Test
    void testEmptyRequestBodyIsReplacedByGeneratedBody() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .contentType(MediaType.APPLICATION_JSON).build());
        RuleData rule = new RuleData();
        rule.setId("empty-body-rule-id");
        rule.setSelectorId("test-selector-id");
        AtomicReference<String> downstreamBody = new AtomicReference<>();
        ShenyuPluginChain readingChain = downstream -> DataBufferUtils.join(downstream.getRequest().getBody())
                .map(buffer -> {
                    try {
                        return buffer.toString(StandardCharsets.UTF_8);
                    } finally {
                        DataBufferUtils.release(buffer);
                    }
                })
                .defaultIfEmpty("")
                .doOnNext(downstreamBody::set).then();

        invokeWithModel(exchange, Flux.just("POST /test HTTP/1.1\nContent-Type: application/json\n\n{\"generated\":true}"),
            readingChain, rule, result -> StepVerifier.create(result).verifyComplete());

        assertEquals("{\"generated\":true}", downstreamBody.get());
    }

    @Test
    void testEmptyRequestBodyIsForwardedWhenTheModelFails() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .contentType(MediaType.APPLICATION_JSON).build());
        RuleData rule = new RuleData();
        rule.setId("empty-body-failure-rule-id");
        rule.setSelectorId("test-selector-id");
        AtomicReference<String> downstreamBody = new AtomicReference<>();
        ShenyuPluginChain readingChain = downstream -> DataBufferUtils.join(downstream.getRequest().getBody())
                .map(buffer -> {
                    try {
                        return buffer.toString(StandardCharsets.UTF_8);
                    } finally {
                        DataBufferUtils.release(buffer);
                    }
                })
                .defaultIfEmpty("")
                .doOnNext(downstreamBody::set).then();

        invokeWithModel(exchange, Flux.error(new IllegalStateException("model failure")), readingChain, rule,
            result -> StepVerifier.create(result).verifyComplete());

        assertEquals("", downstreamBody.get());
    }

    @ParameterizedTest
    @NullSource
    @ValueSource(strings = {"UTF-8", "ISO-8859-1"})
    void testFormRequestBodyIsReplacedByGeneratedFormBody(final String generatedCharset) {
        boolean includeContentType = Objects.nonNull(generatedCharset);
        MediaType originalType = new MediaType(MediaType.APPLICATION_FORM_URLENCODED, StandardCharsets.ISO_8859_1);
        MediaType generatedType = new MediaType(MediaType.APPLICATION_FORM_URLENCODED, StandardCharsets.UTF_8);
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .contentType(includeContentType ? MediaType.APPLICATION_JSON : originalType).body(includeContentType ? "{}" : "a=1"));
        RuleData rule = RuleData.builder().selectorId("test-selector-id").id("form-body-rule-id").build();
        String aiResponse = "POST /test HTTP/1.1\r\nX-Tag: new\r\n"
                + (includeContentType ? "Content-Type: application/x-www-form-urlencoded;charset=" + generatedCharset + "\r\n" : "")
                + "\r\n{\"b\":\"東京\"}";
        ShenyuPluginChain downstream = current -> {
            assertEquals(generatedType, current.getRequest().getHeaders().getContentType());
            return ServerRequest.create(current, HandlerStrategies.withDefaults().messageReaders()).bodyToMono(String.class)
                    .doOnSuccess(body -> assertEquals("b=%E6%9D%B1%E4%BA%AC", body)).then();
        };

        invokeWithModel(exchange, Flux.just(aiResponse), downstream, rule, result -> StepVerifier.create(result).verifyComplete());
    }

    @Test
    void testRuleHandleInheritsMissingFieldsFromGlobalConfiguration() {
        AiRequestTransformerConfig globalConfig = new AiRequestTransformerConfig();
        globalConfig.setProvider("TEST_PROVIDER");
        globalConfig.setBaseUrl("http://test.invalid");
        globalConfig.setApiKey("synthetic-global-key");
        globalConfig.setModel("global-model");
        globalConfig.setContent("global content");
        Singleton.INST.single(AiRequestTransformerConfig.class, globalConfig);

        AiRequestTransformerHandle handle = new AiRequestTransformerHandle();
        handle.setContent("rule content");
        RuleData rule = RuleData.builder().selectorId("test-selector-id").id("partial-handle-rule-id").build();
        String cacheKey = CacheKeyUtils.INST.getKey(rule);
        AiRequestTransformerPluginHandler.CACHED_HANDLE.get().cachedHandle(cacheKey, handle);

        ChatClient mockClient = mock(ChatClient.class, RETURNS_DEEP_STUBS);
        when(mockClient.prompt().user(anyString()).stream().content())
                .thenReturn(Flux.just("POST /test HTTP/1.1\nContent-Type: application/json\n\n{\"rewritten\":true}"));
        when(chatClientCache.getClient(rule.getId())).thenReturn(mockClient);
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .contentType(MediaType.APPLICATION_JSON).body("{\"original\":true}"));
        AtomicReference<String> downstreamBody = new AtomicReference<>();
        List<HttpMessageReader<?>> readers = HandlerStrategies.withDefaults().messageReaders();
        when(chain.execute(any(ServerWebExchange.class))).thenAnswer(invocation ->
                ServerRequest.create(invocation.getArgument(0), readers).bodyToMono(String.class)
                        .doOnNext(downstreamBody::set).then());
        try (MockedStatic<ChatClientCache> mockedCache = mockStatic(ChatClientCache.class)) {
            mockedCache.when(ChatClientCache::getInstance).thenReturn(chatClientCache);
            StepVerifier.create(plugin.doExecute(exchange, chain, new SelectorData(), rule)).verifyComplete();
        } finally {
            AiRequestTransformerPluginHandler.CACHED_HANDLE.get().removeHandle(cacheKey);
            Singleton.INST.remove(AiRequestTransformerConfig.class);
        }

        assertEquals("{\"rewritten\":true}", downstreamBody.get());
        assertEquals("http://test.invalid", globalConfig.getBaseUrl());
    }

    @Test
    void testRuleHandleOverridesGlobalFieldsAndKeepsTheRest() {
        AiRequestTransformerConfig globalConfig = new AiRequestTransformerConfig();
        globalConfig.setProvider("OpenAI");
        globalConfig.setBaseUrl("http://global.invalid");
        globalConfig.setApiKey("synthetic-global-key");
        globalConfig.setModel("global-model");
        globalConfig.setContent("global content");
        Singleton.INST.single(AiRequestTransformerConfig.class, globalConfig);

        AiRequestTransformerHandle handle = new AiRequestTransformerHandle();
        handle.setBaseUrl("http://rule.invalid");
        handle.setModel("rule-model");
        RuleData rule = RuleData.builder().selectorId("test-selector-id").id("override-handle-rule-id").build();
        String cacheKey = CacheKeyUtils.INST.getKey(rule);
        AiRequestTransformerPluginHandler.CACHED_HANDLE.get().cachedHandle(cacheKey, handle);

        AtomicReference<AiCommonConfig> createdConfig = new AtomicReference<>();
        AiModelFactoryRegistry registry = mock(AiModelFactoryRegistry.class);
        AiModelFactory factory = mock(AiModelFactory.class);
        when(registry.getFactory(AiModelProviderEnum.OPEN_AI)).thenReturn(factory);
        when(factory.createAiModel(any(AiCommonConfig.class))).thenAnswer(invocation -> {
            createdConfig.set(invocation.getArgument(0));
            return mock(ChatModel.class);
        });
        ChatClient mockClient = mock(ChatClient.class, RETURNS_DEEP_STUBS);
        when(mockClient.prompt().user(anyString()).stream().content())
                .thenReturn(Flux.just("POST /test HTTP/1.1\nContent-Type: application/json\n\n{\"rewritten\":true}"));
        when(chatClientCache.getClient(rule.getId())).thenReturn(null);
        when(chatClientCache.init(eq(rule.getId()), any(ChatModel.class))).thenReturn(mockClient);
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .contentType(MediaType.APPLICATION_JSON).body("{\"original\":true}"));
        AtomicReference<String> downstreamBody = new AtomicReference<>();
        List<HttpMessageReader<?>> readers = HandlerStrategies.withDefaults().messageReaders();
        when(chain.execute(any(ServerWebExchange.class))).thenAnswer(invocation ->
                ServerRequest.create(invocation.getArgument(0), readers).bodyToMono(String.class)
                        .doOnNext(downstreamBody::set).then());
        try (MockedStatic<ChatClientCache> mockedCache = mockStatic(ChatClientCache.class)) {
            mockedCache.when(ChatClientCache::getInstance).thenReturn(chatClientCache);
            StepVerifier.create(new AiRequestTransformerPlugin(registry).doExecute(exchange, chain, new SelectorData(), rule)).verifyComplete();
        } finally {
            AiRequestTransformerPluginHandler.CACHED_HANDLE.get().removeHandle(cacheKey);
            Singleton.INST.remove(AiRequestTransformerConfig.class);
        }

        assertEquals("{\"rewritten\":true}", downstreamBody.get());
        assertEquals("http://rule.invalid", createdConfig.get().getBaseUrl());
        assertEquals("rule-model", createdConfig.get().getModel());
        assertEquals("synthetic-global-key", createdConfig.get().getApiKey());
        assertEquals("http://global.invalid", globalConfig.getBaseUrl());
    }

    @Test
    void testOversizedDeclaredBodySkipsTransformationWithoutReadingIt() {
        AtomicInteger subscriptions = new AtomicInteger();
        Flux<DataBuffer> body = Flux.defer(() -> {
            subscriptions.incrementAndGet();
            return Flux.just(new DefaultDataBufferFactory().wrap(new byte[1]));
        });
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .contentType(MediaType.APPLICATION_JSON)
                .header(HttpHeaders.CONTENT_LENGTH, String.valueOf(5 * 1024 * 1024 + 1))
                .body(body));
        RuleData rule = new RuleData();
        rule.setId("oversized-body-rule-id");
        rule.setSelectorId("test-selector-id");
        when(chain.execute(exchange)).thenReturn(Mono.empty());

        invokeWithModel(exchange, Flux.just("POST /test HTTP/1.1\nContent-Type: application/json\n\n{}"), chain, rule,
            result -> StepVerifier.create(result).verifyComplete());

        verify(chain).execute(exchange);
        assertEquals(0, subscriptions.get());
    }

    @Test
    void testConvertBodyJsonWithMalformedJson() {
        String aiResponse = "POST /test HTTP/1.1\nContent-Type: application/json\n\n[{\"broken\":}]";
        assertThrows(JsonSyntaxException.class, () -> AiRequestTransformerPlugin.convertBodyJson(aiResponse));
    }

    @ParameterizedTest
    @CsvSource({
        ", http://upstream.example/rewritten",
        "/forced, http://upstream.example/forced"
    })
    void testRewriteRequestRouting(final String rewriteUri, final String expectedOutboundUri) {
        AiRequestTransformerHandle handle = new AiRequestTransformerHandle();
        handle.setProvider("TEST_PROVIDER");
        handle.setBaseUrl("http://test.com");
        handle.setApiKey("test-api-key");
        handle.setModel("test-model");

        ChatClient mockClient = mock(ChatClient.class, RETURNS_DEEP_STUBS);
        String aiResponse = "POST /rewritten HTTP/1.1\nContent-Type: application/json\n\n{}";
        when(mockClient.prompt().user(anyString()).stream().content()).thenReturn(Flux.just(aiResponse));
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("http://localhost/original")
                .header(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_JSON_VALUE)
                .body("{}"));
        ShenyuContext context = new ShenyuContext();
        context.setPath("/original");
        context.setRealUrl("/original");
        exchange.getAttributes().put(Constants.CONTEXT, context);
        if (Objects.nonNull(rewriteUri)) {
            exchange.getAttributes().put(Constants.REWRITE_URI, rewriteUri);
        }
        RuleData rule = new RuleData();
        rule.setId("test-routing-rule-id");
        rule.setSelectorId("test-selector-id");
        when(chatClientCache.getClient(rule.getId())).thenReturn(mockClient);
        AtomicReference<ServerWebExchange> downstreamExchange = new AtomicReference<>();
        when(chain.execute(any(ServerWebExchange.class))).thenAnswer(invocation -> {
            downstreamExchange.set(invocation.getArgument(0));
            return Mono.empty();
        });

        String cacheKey = CacheKeyUtils.INST.getKey(rule);
        AiRequestTransformerPluginHandler.CACHED_HANDLE.get().cachedHandle(cacheKey, handle);
        try (MockedStatic<ChatClientCache> mockedCache = mockStatic(ChatClientCache.class)) {
            mockedCache.when(ChatClientCache::getInstance).thenReturn(chatClientCache);
            StepVerifier.create(plugin.doExecute(exchange, chain, new SelectorData(), rule)).verifyComplete();

            ServerWebExchange downstream = downstreamExchange.get();
            assertEquals(URI.create("http://localhost/rewritten"), downstream.getRequest().getURI());
            assertEquals(URI.create(expectedOutboundUri), RequestUrlUtils.buildRequestUri(downstream, "http://upstream.example"));
            assertEquals("/rewritten", context.getPath());
            assertEquals("/rewritten", context.getRealUrl());
        } finally {
            AiRequestTransformerPluginHandler.CACHED_HANDLE.get().removeHandle(cacheKey);
        }
    }

    @Test
    void testExtractHeadersFromAiResponse() {

        String aiResponse = "HTTP/1.1 / 200 OK\nContent-Type: application/json\nAuthorization: Bearer token\n\n{\"key\":\"value\"}";
        HttpHeaders headers = AiRequestTransformerPlugin.extractHeadersFromAiResponse(aiResponse);
        assertEquals("application/json", headers.getFirst(HttpHeaders.CONTENT_TYPE));
        assertEquals("Bearer token", headers.getFirst(HttpHeaders.AUTHORIZATION));
    }

    @Test
    void testRewriteRequestPath() {

        String aiResponse = "HTTP/1.1 / 200 OK\nContent-Type: application/json\nAuthorization: Bearer token\n\n{\"key\":\"value\"}";
        String result = AiRequestTransformerPlugin.extractRequestPathFromAiResponse(aiResponse);
        assertEquals("/", result);
    }

    @Test
    void testRewriteRequestPathWithQueryString() {
        String aiResponse = "POST /rewritten?new=2 HTTP/1.1\nContent-Type: application/json\n\n{\"ai\":\"query\"}";

        URI forwardedUri = forwardAndCaptureRequestUri(aiResponse, "/original?old=1");

        assertEquals("/rewritten", forwardedUri.getPath());
        assertEquals("new=2", forwardedUri.getQuery());
    }

    @Test
    void testRewriteRequestPathKeepsPercentEncodedQueryString() {
        String aiResponse = "POST /rewritten?q=a%20b&n=1 HTTP/1.1\nContent-Type: application/json\n\n{\"ai\":\"query\"}";

        URI forwardedUri = forwardAndCaptureRequestUri(aiResponse, "/original");

        assertEquals("/rewritten", forwardedUri.getPath());
        assertEquals("q=a%20b&n=1", forwardedUri.getRawQuery());
    }

    @Test
    void testRewriteRequestPathKeepsOriginalTargetOnMalformedQueryString() {
        String aiResponse = "POST /rewritten?bad=%zz HTTP/1.1\nContent-Type: application/json\n\n{\"ai\":\"query\"}";

        URI forwardedUri = forwardAndCaptureRequestUri(aiResponse, "/original?old=1");

        assertEquals("/original", forwardedUri.getPath());
        assertEquals("old=1", forwardedUri.getQuery());
    }

    @Test
    void testEchoedMaskedQueryValueIsRestoredBeforeForwarding() {
        // The model sees access_token=*** in the prompt and echoes it; the inbound credential must survive.
        String aiResponse = "POST /orders?access_token=***&page=2 HTTP/1.1\nContent-Type: application/json\n\n{}";

        URI forwardedUri = forwardAndCaptureRequestUri(aiResponse, "/orders?access_token=query-secret&page=2");

        assertEquals("/orders", forwardedUri.getPath());
        assertEquals("access_token=query-secret&page=2", forwardedUri.getRawQuery());
    }

    @Test
    void testEchoedValuelessQueryParametersAreForwardedUnchanged() {
        // The model echoes valueless parameters as written in the prompt; they must not turn into "***".
        String aiResponse = "POST /search?debug&access_token=***&flag HTTP/1.1\nContent-Type: application/json\n\n{}";

        URI forwardedUri = forwardAndCaptureRequestUri(aiResponse, "/search?debug&access_token=query-secret&flag");

        assertEquals("/search", forwardedUri.getPath());
        assertEquals("debug&access_token=query-secret&flag", forwardedUri.getRawQuery());
    }

    @Test
    void testNonCredentialQueryValueEchoedByTheModelIsForwardedUnchanged() {
        String aiResponse = "POST /orders?page=***&sort=desc HTTP/1.1\nContent-Type: application/json\n\n{}";

        URI forwardedUri = forwardAndCaptureRequestUri(aiResponse, "/orders?page=2&sort=desc");

        assertEquals("/orders", forwardedUri.getPath());
        assertEquals("page=2&sort=desc", forwardedUri.getRawQuery());
    }

    @Test
    void testTransformedHeadersAreAppliedAndUsedForBodyConversion() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .header(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_JSON_VALUE)
                .header("X-Original", "stale")
                .body("{\"original\":true}"));
        RuleData rule = new RuleData();
        rule.setId("transformed-headers-rule-id");
        rule.setSelectorId("test-selector-id");
        AtomicReference<HttpHeaders> downstreamHeaders = new AtomicReference<>();
        AtomicReference<String> downstreamBody = new AtomicReference<>();
        ShenyuPluginChain capturingChain = downstream -> {
            downstreamHeaders.set(downstream.getRequest().getHeaders());
            return DataBufferUtils.join(downstream.getRequest().getBody())
                    .map(buffer -> {
                        try {
                            return buffer.toString(StandardCharsets.UTF_8);
                        } finally {
                            DataBufferUtils.release(buffer);
                        }
                    })
                    .defaultIfEmpty("")
                    .doOnNext(downstreamBody::set)
                    .then();
        };
        String aiResponse = "POST /test HTTP/1.1\n"
                + "Content-Type: application/x-www-form-urlencoded\n"
                + "X-Transformed: yes\n\n"
                + "{\"name\":\"shenyu\"}";

        invokeWithModel(exchange, Flux.just(aiResponse), capturingChain, rule,
            result -> StepVerifier.create(result).verifyComplete());

        assertEquals("yes", downstreamHeaders.get().getFirst("X-Transformed"));
        assertEquals("stale", downstreamHeaders.get().getFirst("X-Original"));
        assertEquals(MediaType.APPLICATION_FORM_URLENCODED, downstreamHeaders.get().getContentType());
        assertEquals("name=shenyu", downstreamBody.get());
    }

    @Test
    void testSensitiveHeadersAreForwardedButNotSentToModel() {
        AiRequestTransformerHandle handle = new AiRequestTransformerHandle();
        handle.setProvider("TEST_PROVIDER");
        handle.setBaseUrl("http://test.invalid");
        handle.setApiKey("synthetic-audit-key");
        handle.setModel("audit-model");
        ChatClient mockClient = mock(ChatClient.class, RETURNS_DEEP_STUBS);
        ArgumentCaptor<String> promptCaptor = ArgumentCaptor.forClass(String.class);
        when(mockClient.prompt().user(promptCaptor.capture()).stream().content())
                .thenReturn(Flux.just("POST /test HTTP/1.1\r\nContent-Type: application/json\r\nX-Transformed: yes\r\n\r\n{\"ok\":true}"));
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test?access_token=query-secret")
                .header(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_JSON_VALUE)
                .header(HttpHeaders.AUTHORIZATION, "Bearer secret-token")
                .header(HttpHeaders.COOKIE, "SESSION=secret-cookie")
                .header("X-Tenant-Id", "tenant-a")
                .body("{\"original\":true}"));
        RuleData rule = RuleData.builder().selectorId("test-selector-id").id("sensitive-headers-rule-id").build();
        when(chatClientCache.getClient(rule.getId())).thenReturn(mockClient);
        AtomicReference<HttpHeaders> downstreamHeaders = new AtomicReference<>();
        ShenyuPluginChain capturingChain = downstream -> {
            downstreamHeaders.set(downstream.getRequest().getHeaders());
            return ServerRequest.create(downstream, HandlerStrategies.withDefaults().messageReaders())
                    .bodyToMono(String.class).then();
        };

        String cacheKey = CacheKeyUtils.INST.getKey(rule);
        AiRequestTransformerPluginHandler.CACHED_HANDLE.get().cachedHandle(cacheKey, handle);
        try (MockedStatic<ChatClientCache> mockedCache = mockStatic(ChatClientCache.class)) {
            mockedCache.when(ChatClientCache::getInstance).thenReturn(chatClientCache);
            StepVerifier.create(plugin.doExecute(exchange, capturingChain, new SelectorData(), rule)).verifyComplete();
        } finally {
            AiRequestTransformerPluginHandler.CACHED_HANDLE.get().removeHandle(cacheKey);
        }

        HttpHeaders forwarded = downstreamHeaders.get();
        assertEquals("Bearer secret-token", forwarded.getFirst(HttpHeaders.AUTHORIZATION));
        assertEquals("SESSION=secret-cookie", forwarded.getFirst(HttpHeaders.COOKIE));
        assertEquals("tenant-a", forwarded.getFirst("X-Tenant-Id"));
        assertEquals("yes", forwarded.getFirst("X-Transformed"));
        String prompt = promptCaptor.getValue();
        assertFalse(prompt.contains("secret-token"), "Authorization must not reach the model");
        assertFalse(prompt.contains("secret-cookie"), "Cookie must not reach the model");
        assertFalse(prompt.contains("tenant-a"), "Tenant header must not reach the model");
        assertFalse(prompt.contains("query-secret"), "Query values must not reach the model");
    }

    @Test
    void testModelAnswerCannotReplaceInboundCredentials() {
        AiRequestTransformerHandle handle = new AiRequestTransformerHandle();
        handle.setProvider("TEST_PROVIDER");
        handle.setBaseUrl("http://test.invalid");
        handle.setApiKey("synthetic-audit-key");
        handle.setModel("audit-model");
        ChatClient mockClient = mock(ChatClient.class, RETURNS_DEEP_STUBS);
        when(mockClient.prompt().user(anyString()).stream().content()).thenReturn(Flux.just("POST /test HTTP/1.1\n"
                + "Content-Type: application/json\n"
                + "Authorization: Bearer injected-token\n"
                + "Cookie: SESSION=injected-cookie\n"
                + "Set-Cookie: injected=1\n\n{}"));
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .header(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_JSON_VALUE)
                .header(HttpHeaders.AUTHORIZATION, "Bearer secret-token")
                .header(HttpHeaders.COOKIE, "SESSION=secret-cookie")
                .body("{\"original\":true}"));
        RuleData rule = RuleData.builder().selectorId("test-selector-id").id("credential-header-rule-id").build();
        when(chatClientCache.getClient(rule.getId())).thenReturn(mockClient);
        AtomicReference<HttpHeaders> downstreamHeaders = new AtomicReference<>();
        ShenyuPluginChain capturingChain = downstream -> {
            downstreamHeaders.set(downstream.getRequest().getHeaders());
            return ServerRequest.create(downstream, HandlerStrategies.withDefaults().messageReaders())
                    .bodyToMono(String.class).then();
        };

        String cacheKey = CacheKeyUtils.INST.getKey(rule);
        AiRequestTransformerPluginHandler.CACHED_HANDLE.get().cachedHandle(cacheKey, handle);
        try (MockedStatic<ChatClientCache> mockedCache = mockStatic(ChatClientCache.class)) {
            mockedCache.when(ChatClientCache::getInstance).thenReturn(chatClientCache);
            StepVerifier.create(plugin.doExecute(exchange, capturingChain, new SelectorData(), rule)).verifyComplete();
        } finally {
            AiRequestTransformerPluginHandler.CACHED_HANDLE.get().removeHandle(cacheKey);
        }

        HttpHeaders forwarded = downstreamHeaders.get();
        assertEquals("Bearer secret-token", forwarded.getFirst(HttpHeaders.AUTHORIZATION));
        assertEquals("SESSION=secret-cookie", forwarded.getFirst(HttpHeaders.COOKIE));
        assertFalse(forwarded.containsHeader(HttpHeaders.SET_COOKIE));
    }

    @Test
    void testTransformationFailurePreservesOriginalHeadersOnFallback() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/test")
                .header(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_JSON_VALUE)
                .header("X-Original", "keep")
                .body("{\"original\":true}"));
        RuleData rule = new RuleData();
        rule.setId("fallback-headers-rule-id");
        rule.setSelectorId("test-selector-id");
        AtomicReference<HttpHeaders> downstreamHeaders = new AtomicReference<>();
        ShenyuPluginChain capturingChain = downstream -> {
            downstreamHeaders.set(downstream.getRequest().getHeaders());
            return Mono.empty();
        };
        String malformedBodyResponse = "POST /test HTTP/1.1\n"
                + "Content-Type: application/json\n"
                + "X-Transformed: should-not-leak\n\n"
                + "{not-json}";

        invokeWithModel(exchange, Flux.just(malformedBodyResponse), capturingChain, rule,
            result -> StepVerifier.create(result).verifyComplete());

        assertEquals("keep", downstreamHeaders.get().getFirst("X-Original"));
        assertNull(downstreamHeaders.get().getFirst("X-Transformed"));
    }

    /**
     * Runs the plugin with a mocked model answer and returns the request URI the plugin chain received.
     *
     * @param aiResponse  the mocked model answer, a full HTTP request message
     * @param originalUri the URI of the incoming request
     * @return the URI handed to the downstream plugin chain
     */
    private URI forwardAndCaptureRequestUri(final String aiResponse, final String originalUri) {
        AiRequestTransformerHandle handle = new AiRequestTransformerHandle();
        handle.setProvider("TEST_PROVIDER");
        handle.setBaseUrl("http://test.com");
        handle.setApiKey("test-api-key");
        handle.setModel("test-model");

        ChatClient mockClient = mock(ChatClient.class, RETURNS_DEEP_STUBS);
        when(mockClient.prompt().user(anyString()).stream().content()).thenReturn(Flux.just(aiResponse));
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post(originalUri)
                .header(HttpHeaders.CONTENT_TYPE, MediaType.APPLICATION_JSON_VALUE)
                .body("{\"original\":true}"));
        RuleData rule = new RuleData();
        rule.setId("test-request-target-rule-id");
        rule.setSelectorId("test-selector-id");
        when(chatClientCache.getClient(rule.getId())).thenReturn(mockClient);
        AtomicReference<URI> downstreamUri = new AtomicReference<>();
        when(chain.execute(any(ServerWebExchange.class))).thenAnswer(invocation -> {
            downstreamUri.set(invocation.getArgument(0, ServerWebExchange.class).getRequest().getURI());
            return Mono.empty();
        });

        String cacheKey = CacheKeyUtils.INST.getKey(rule);
        AiRequestTransformerPluginHandler.CACHED_HANDLE.get().cachedHandle(cacheKey, handle);
        try (MockedStatic<ChatClientCache> mockedCache = mockStatic(ChatClientCache.class)) {
            mockedCache.when(ChatClientCache::getInstance).thenReturn(chatClientCache);
            StepVerifier.create(plugin.doExecute(exchange, chain, new SelectorData(), rule)).verifyComplete();
        } finally {
            AiRequestTransformerPluginHandler.CACHED_HANDLE.get().removeHandle(cacheKey);
        }

        return downstreamUri.get();
    }

    /**
     * Runs the plugin with a mocked model answer and lets the caller subscribe to the result.
     *
     * @param exchange        the incoming request exchange
     * @param model           the mocked model output stream
     * @param downstreamChain the plugin chain invoked after the transformation
     * @param rule            the rule that selects the cached AI handle
     * @param assertion       subscribes to and asserts on the plugin result
     */
    private void invokeWithModel(final MockServerWebExchange exchange, final Flux<String> model,
                                 final ShenyuPluginChain downstreamChain, final RuleData rule,
                                 final Consumer<Mono<Void>> assertion) {
        AiRequestTransformerHandle handle = new AiRequestTransformerHandle();
        handle.setProvider("TEST_PROVIDER");
        handle.setBaseUrl("http://test.invalid");
        handle.setApiKey("synthetic-audit-key");
        handle.setModel("audit-model");

        ChatClient mockClient = mock(ChatClient.class, RETURNS_DEEP_STUBS);
        when(mockClient.prompt().user(anyString()).stream().content()).thenReturn(model);
        when(chatClientCache.getClient(rule.getId())).thenReturn(mockClient);

        String cacheKey = CacheKeyUtils.INST.getKey(rule);
        AiRequestTransformerPluginHandler.CACHED_HANDLE.get().cachedHandle(cacheKey, handle);
        try (MockedStatic<ChatClientCache> mockedCache = mockStatic(ChatClientCache.class)) {
            mockedCache.when(ChatClientCache::getInstance).thenReturn(chatClientCache);
            assertion.accept(plugin.doExecute(exchange, downstreamChain, new SelectorData(), rule));
        } finally {
            AiRequestTransformerPluginHandler.CACHED_HANDLE.get().removeHandle(cacheKey);
        }
    }
}

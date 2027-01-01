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

package org.apache.shenyu.plugin.ai.sensitive.word;

import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.convert.rule.SensitiveWordHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.plugin.ai.sensitive.word.ac.AhoCorasick;
import org.apache.shenyu.plugin.ai.sensitive.word.handler.SensitiveWordPluginDataHandler;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.core.io.buffer.DefaultDataBufferFactory;
import org.springframework.data.redis.core.ReactiveRedisTemplate;
import org.springframework.data.redis.core.ReactiveSetOperations;
import org.springframework.http.HttpHeaders;
import org.springframework.http.MediaType;
import org.springframework.http.codec.ServerCodecConfigurer;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.scheduler.Scheduler;
import reactor.core.scheduler.Schedulers;
import reactor.test.StepVerifier;

import java.nio.charset.Charset;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Consumer;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link SensitiveWordPlugin}.
 */
public final class SensitiveWordPluginTest {

    private static final String REDIS_KEY = "test:sensitive:words";

    private SensitiveWordPlugin plugin;

    private ShenyuPluginChain chain;

    private RuleData ruleData;

    @BeforeEach
    public void setUp() {
        ConfigurableApplicationContext applicationContext = mock(ConfigurableApplicationContext.class);
        when(applicationContext.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);

        plugin = new SensitiveWordPlugin(ServerCodecConfigurer.create().getReaders());
        chain = mock(ShenyuPluginChain.class);
        when(chain.execute(any(ServerWebExchange.class))).thenReturn(Mono.empty());
        ruleData = new RuleData();
        ruleData.setId("rule-1");
        ruleData.setName("rule-1");
        ruleData.setSelectorId("selector-1");
        ruleData.setPluginName(PluginEnum.SENSITIVE_WORD.getName());
        ruleData.setHandle("{\"redisKey\":\"" + REDIS_KEY + "\"}");
        SensitiveWordHandle handle = SensitiveWordHandle.newDefaultInstance();
        handle.setRedisKey(REDIS_KEY);
        SensitiveWordPluginDataHandler.CACHED_HANDLE.get()
                .cachedHandle(CacheKeyUtils.INST.getKey(ruleData), handle);
    }

    @AfterEach
    public void tearDown() {
        SpringBeanUtils.getInstance().setApplicationContext(null);
        SensitiveWordPluginDataHandler.CACHED_HANDLE.get().removeHandle(CacheKeyUtils.INST.getKey(ruleData));
        SensitiveWordPluginDataHandler.REDIS_TEMPLATES.get().removeHandle(SensitiveWordPluginDataHandler.PLUGIN_NAME);
        SensitiveWordPluginDataHandler.DICTIONARIES.get().getAllCache().clear();
    }

    @Test
    public void testNamed() {
        assertEquals(PluginEnum.SENSITIVE_WORD.getName(), plugin.named());
    }

    @Test
    public void testGetOrder() {
        assertEquals(PluginEnum.SENSITIVE_WORD.getCode(), plugin.getOrder());
    }

    @Test
    public void testPassThroughWhenNoRuleHandle() {
        SensitiveWordPluginDataHandler.CACHED_HANDLE.get().removeHandle(CacheKeyUtils.INST.getKey(ruleData));
        StepVerifier.create(plugin.doExecute(exchange("a clean request"), chain, null, ruleData)).verifyComplete();
        verify(chain).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testPassThroughWhenRedisIsNotInitialized() {
        StepVerifier.create(plugin.doExecute(exchange("a clean request"), chain, null, ruleData)).verifyComplete();
        verify(chain).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testFailClosedRejectsTheRequestWhenTheRedisTemplateIsNotInitialized() {
        SensitiveWordPluginDataHandler.CACHED_HANDLE.get()
                .cachedHandle(CacheKeyUtils.INST.getKey(ruleData), failClosedHandle());
        SensitiveWordPluginDataHandler.REDIS_TEMPLATES.get().removeHandle(SensitiveWordPluginDataHandler.PLUGIN_NAME);
        MockServerWebExchange exchange = exchange("a clean request");
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
        StepVerifier.create(exchange.getResponse().getBodyAsString())
                .expectNextMatches(body -> body.contains("sensitive content detected"))
                .verifyComplete();
    }

    @Test
    public void testPassThroughWhenTheBodyIsClean() {
        mockRedisDictionary("forbidden", "banned");
        StepVerifier.create(plugin.doExecute(exchange("a clean request"), chain, null, ruleData)).verifyComplete();
        verify(chain).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testRejectTheRequestContainingASensitiveWord() {
        mockRedisDictionary("forbidden", "banned");
        MockServerWebExchange exchange = exchange("this request is banned");
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
        // the client is told that the request was rejected, never which word matched
        StepVerifier.create(exchange.getResponse().getBodyAsString())
                .expectNextMatches(body -> body.contains("sensitive content detected") && !body.contains("banned"))
                .verifyComplete();
    }

    @Test
    public void testRejectTheEscapedContentOfAChatRequest() {
        mockRedisDictionary("secret");
        MockServerWebExchange literal = jsonExchange(chatBody("secret"));
        StepVerifier.create(plugin.doExecute(literal, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
        clearInvocations(chain);

        // the same message written with a Unicode escape must be rejected as well
        MockServerWebExchange escaped = jsonExchange(chatBody("s\\u0065cret"));
        StepVerifier.create(plugin.doExecute(escaped, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testRejectTheEscapedContentSplitAcrossBuffers() {
        mockRedisDictionary("secret");
        String body = chatBody("s\\u0065cret");
        // split the body inside the escape sequence, so no single buffer holds the decoded word
        int split = body.indexOf("\\u0065") + 3;
        DefaultDataBufferFactory bufferFactory = new DefaultDataBufferFactory();
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/ai/chat")
                .contentType(MediaType.APPLICATION_JSON)
                .body(Flux.just(
                        bufferFactory.wrap(body.substring(0, split).getBytes(StandardCharsets.UTF_8)),
                        bufferFactory.wrap(body.substring(split).getBytes(StandardCharsets.UTF_8)))));
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testRejectTheEscapedTextPartOfMultimodalContent() {
        mockRedisDictionary("secret");
        MockServerWebExchange exchange = jsonExchange("{\"messages\":[{\"role\":\"user\",\"content\":["
                + "{\"type\":\"text\",\"text\":\"s\\u0065cret\"},"
                + "{\"type\":\"image_url\",\"image_url\":{\"url\":\"https://example.com/a.png\"}}]}]}");
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testRejectTheEscapedToolDefinition() {
        mockRedisDictionary("secret");
        MockServerWebExchange exchange = jsonExchange("{\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}],"
                + "\"tools\":[{\"type\":\"function\",\"function\":{\"name\":\"lookup\","
                + "\"description\":\"s\\u0065cret\"}}]}");
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testRejectTheEscapedInputOfAResponsesRequest() {
        mockRedisDictionary("secret");
        MockServerWebExchange exchange = jsonExchange("{\"input\":\"s\\u0065cret\"}");
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testForwardTheOriginalBodyWhenTheEscapedContentIsClean() {
        mockRedisDictionary("forbidden");
        String body = chatBody("s\\u0065cret");
        MockServerWebExchange exchange = jsonExchange(body);
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();

        // the decoded scan must not reserialize the body: the downstream receives the original bytes
        ArgumentCaptor<ServerWebExchange> forwarded = ArgumentCaptor.forClass(ServerWebExchange.class);
        verify(chain).execute(forwarded.capture());
        StepVerifier.create(DataBufferUtils.join(forwarded.getValue().getRequest().getBody()))
                .assertNext(buffer -> {
                    try {
                        assertEquals(body, buffer.toString(StandardCharsets.UTF_8));
                    } finally {
                        DataBufferUtils.release(buffer);
                    }
                })
                .verifyComplete();
    }

    @Test
    public void testMalformedJsonKeepsThePlainTextScan() {
        mockRedisDictionary("secret");
        // the document cannot be decoded, so the literal word is still found by the raw text scan
        MockServerWebExchange exchange = jsonExchange("{\"messages\":[{\"role\":\"user\",\"content\":\"secret\"}");
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testFailClosedRejectsTheRequestWhenTheDictionaryIsUnavailable() {
        SensitiveWordPluginDataHandler.CACHED_HANDLE.get()
                .cachedHandle(CacheKeyUtils.INST.getKey(ruleData), failClosedHandle());
        ReactiveRedisTemplate<String, String> redisTemplate = mock(ReactiveRedisTemplate.class);
        ReactiveSetOperations<String, String> setOperations = mock(ReactiveSetOperations.class);
        when(redisTemplate.opsForSet()).thenReturn(setOperations);
        when(setOperations.members(REDIS_KEY)).thenReturn(Flux.error(new IllegalStateException("redis is down")));
        cacheRedisTemplate(redisTemplate);

        MockServerWebExchange exchange = exchange("a clean request");
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
        StepVerifier.create(exchange.getResponse().getBodyAsString())
                .expectNextMatches(body -> body.contains("sensitive content detected"))
                .verifyComplete();
    }

    @Test
    public void testTheStaleDictionaryIsUsedWhenRedisFails() {
        mockRedisDictionary("forbidden", "banned");
        MockServerWebExchange first = exchange("a clean request");
        StepVerifier.create(plugin.doExecute(first, chain, null, ruleData)).verifyComplete();
        // the first request legitimately went through, only what follows matters here
        clearInvocations(chain);

        // failClosed + refreshIntervalSeconds = 0: the dictionary is read again on every request
        SensitiveWordPluginDataHandler.CACHED_HANDLE.get()
                .cachedHandle(CacheKeyUtils.INST.getKey(ruleData), failClosedHandle());
        ReactiveRedisTemplate<String, String> brokenTemplate = mock(ReactiveRedisTemplate.class);
        ReactiveSetOperations<String, String> setOperations = mock(ReactiveSetOperations.class);
        when(brokenTemplate.opsForSet()).thenReturn(setOperations);
        when(setOperations.members(REDIS_KEY)).thenReturn(Flux.error(new IllegalStateException("redis is down")));
        cacheRedisTemplate(brokenTemplate);

        MockServerWebExchange exchange = exchange("this request is banned");
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();
        // the stale dictionary is still enforced instead of letting the request through
        verify(chain, never()).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testPassThroughWhenRedisFails() {
        ReactiveRedisTemplate<String, String> redisTemplate = mock(ReactiveRedisTemplate.class);
        ReactiveSetOperations<String, String> setOperations = mock(ReactiveSetOperations.class);
        when(redisTemplate.opsForSet()).thenReturn(setOperations);
        when(setOperations.members(REDIS_KEY)).thenReturn(Flux.error(new IllegalStateException("redis is down")));
        cacheRedisTemplate(redisTemplate);

        // fail open: a broken redis must not stop the traffic
        StepVerifier.create(plugin.doExecute(exchange("this request is banned"), chain, null, ruleData)).verifyComplete();
        verify(chain).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testTheWordsOfTheRuleAreEnforced() {
        // the redis set is empty, the rule carries its own words
        mockRedisDictionary();
        cacheHandle(handle(customized -> customized.setWords("forbidden, banned")));
        MockServerWebExchange exchange = exchange("this request is banned");
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
        StepVerifier.create(exchange.getResponse().getBodyAsString())
                .expectNextMatches(body -> body.contains("sensitive content detected") && !body.contains("banned"))
                .verifyComplete();
    }

    @Test
    public void testTheWordsOfTheRuleAreSeparatedByNewLines() {
        mockRedisDictionary();
        cacheHandle(handle(customized -> customized.setWords("forbidden\nbanned")));
        StepVerifier.create(plugin.doExecute(exchange("this request is banned"), chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testTheWordsOfTheRuleAndTheRedisSetAreBothEnforced() {
        mockRedisDictionary("forbidden");
        cacheHandle(handle(customized -> customized.setWords("banned")));
        // the word of the redis set is still enforced
        StepVerifier.create(plugin.doExecute(exchange("this request is forbidden"), chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
        // and so is the word configured on the rule
        StepVerifier.create(plugin.doExecute(exchange("this request is banned"), chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testTheWordsOfTheRuleAreEnforcedWhenRedisFails() {
        cacheHandle(handle(customized -> customized.setWords("banned")));
        ReactiveRedisTemplate<String, String> redisTemplate = mock(ReactiveRedisTemplate.class);
        ReactiveSetOperations<String, String> setOperations = mock(ReactiveSetOperations.class);
        when(redisTemplate.opsForSet()).thenReturn(setOperations);
        when(setOperations.members(REDIS_KEY)).thenReturn(Flux.error(new IllegalStateException("redis is down")));
        cacheRedisTemplate(redisTemplate);

        // the words of the rule do not depend on redis, they must still be enforced
        StepVerifier.create(plugin.doExecute(exchange("this request is banned"), chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testRejectTheOversizedRequestWhenFailClosed() {
        mockRedisDictionary("forbidden");
        cacheHandle(handle(customized -> {
            customized.setMaxBodySize(10L);
            customized.setFailClosed(true);
        }));
        MockServerWebExchange exchange = exchange("this request is not scanned");
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
        StepVerifier.create(exchange.getResponse().getBodyAsString())
                .expectNextMatches(body -> body.contains("sensitive content detected"))
                .verifyComplete();
    }

    @Test
    public void testPassThroughTheOversizedRequestWhenFailOpen() {
        mockRedisDictionary("banned");
        cacheHandle(handle(customized -> customized.setMaxBodySize(10L)));
        // the body is above the bound, so it is not scanned even though it contains a sensitive word
        StepVerifier.create(plugin.doExecute(exchange("this request is banned"), chain, null, ruleData)).verifyComplete();
        verify(chain).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testRejectTheOversizedBodyWhoseSizeIsNotDeclared() {
        mockRedisDictionary("forbidden");
        cacheHandle(handle(customized -> {
            customized.setMaxBodySize(10L);
            customized.setFailClosed(true);
        }));
        // no content length: the size is only known once the body has been read
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/ai/chat")
                .contentType(MediaType.TEXT_PLAIN)
                .body(Flux.just(new DefaultDataBufferFactory().wrap("this request is not scanned".getBytes(StandardCharsets.UTF_8)))));
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testRejectTheChunkedMultiByteBodyMeasuredInBytes() {
        mockRedisDictionary("forbidden");
        cacheHandle(handle(customized -> {
            customized.setMaxBodySize(10L);
            customized.setFailClosed(true);
        }));
        // six CJK characters are 6 code units but 18 UTF-8 bytes, above the 10-byte limit
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/ai/chat")
                .contentType(MediaType.TEXT_PLAIN)
                .body(Flux.just(new DefaultDataBufferFactory().wrap("你好世界你好".getBytes(StandardCharsets.UTF_8)))));
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
        StepVerifier.create(exchange.getResponse().getBodyAsString())
                .expectNextMatches(body -> body.contains("sensitive content detected"))
                .verifyComplete();
    }

    @Test
    public void testChunkedAndDeclaredLengthAgreeOnIncomingByteLimit() {
        mockRedisDictionary("forbidden");
        for (Charset charset : Arrays.asList(StandardCharsets.UTF_8, StandardCharsets.UTF_16BE)) {
            byte[] body = "all clear".getBytes(charset);
            for (boolean declaredLength : new boolean[]{true, false}) {
                cacheHandle(handle(customized -> {
                    customized.setMaxBodySize(body.length);
                    customized.setFailClosed(true);
                }));
                clearInvocations(chain);
                MockServerWebExchange exact = exchangeWithBody(body, charset, declaredLength);
                StepVerifier.create(plugin.doExecute(exact, chain, null, ruleData)).verifyComplete();
                verify(chain).execute(any(ServerWebExchange.class));

                cacheHandle(handle(customized -> {
                    customized.setMaxBodySize(body.length - 1);
                    customized.setFailClosed(true);
                }));
                clearInvocations(chain);
                MockServerWebExchange over = exchangeWithBody(body, charset, declaredLength);
                StepVerifier.create(plugin.doExecute(over, chain, null, ruleData)).verifyComplete();
                verify(chain, never()).execute(any(ServerWebExchange.class));
                StepVerifier.create(over.getResponse().getBodyAsString())
                        .expectNextMatches(response -> response.contains("sensitive content detected"))
                        .verifyComplete();
            }
        }
    }

    @Test
    public void testChunkedOversizedBodyPassesThroughWhenFailOpen() {
        mockRedisDictionary("banned");
        cacheHandle(handle(customized -> {
            customized.setMaxBodySize(10L);
            customized.setFailClosed(false);
        }));
        // 6 + 6 bytes in UTF-8, above the 10-byte limit, so the sensitive word is not scanned
        MockServerWebExchange exchange = exchangeWithBody("你好banned".getBytes(StandardCharsets.UTF_8), StandardCharsets.UTF_8, false);
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();
        verify(chain).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testChunkedMultiByteBodyUnderByteLimitIsStillScanned() {
        mockRedisDictionary("forbidden");
        cacheHandle(handle(customized -> {
            customized.setMaxBodySize(20L);
            customized.setFailClosed(true);
        }));
        // 6 + 9 bytes in UTF-8, under the 20-byte limit, so the sensitive word is still found
        MockServerWebExchange exchange = exchangeWithBody("你好forbidden".getBytes(StandardCharsets.UTF_8), StandardCharsets.UTF_8, false);
        StepVerifier.create(plugin.doExecute(exchange, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
        StepVerifier.create(exchange.getResponse().getBodyAsString())
                .expectNextMatches(response -> response.contains("sensitive content detected"))
                .verifyComplete();
    }

    @Test
    public void testChunkedBodySplitAcrossBuffersCountsEveryByte() {
        mockRedisDictionary("forbidden");
        byte[] body = "你好世界".getBytes(StandardCharsets.UTF_8);
        cacheHandle(handle(customized -> {
            customized.setMaxBodySize(10L);
            customized.setFailClosed(true);
        }));
        MockServerWebExchange rejected = exchangeWithBuffers(splitEachByte(body), StandardCharsets.UTF_8, false);
        StepVerifier.create(plugin.doExecute(rejected, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));
        StepVerifier.create(rejected.getResponse().getBodyAsString())
                .expectNextMatches(response -> response.contains("sensitive content detected"))
                .verifyComplete();

        cacheHandle(handle(customized -> {
            customized.setMaxBodySize(12L);
            customized.setFailClosed(true);
        }));
        clearInvocations(chain);
        MockServerWebExchange accepted = exchangeWithBuffers(splitEachByte(body), StandardCharsets.UTF_8, false);
        StepVerifier.create(plugin.doExecute(accepted, chain, null, ruleData)).verifyComplete();
        verify(chain).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testChunkedBodyWithEmptyBufferBetweenChunksIsCounted() {
        mockRedisDictionary("forbidden");
        byte[] payload = "hello!".getBytes(StandardCharsets.UTF_8);
        cacheHandle(handle(customized -> {
            customized.setMaxBodySize(5L);
            customized.setFailClosed(true);
        }));
        MockServerWebExchange rejected = exchangeWithBuffers(List.of(
                new DefaultDataBufferFactory().wrap(Arrays.copyOfRange(payload, 0, 2)),
                new DefaultDataBufferFactory().wrap(new byte[0]),
                new DefaultDataBufferFactory().wrap(Arrays.copyOfRange(payload, 2, payload.length))), StandardCharsets.UTF_8, false);
        StepVerifier.create(plugin.doExecute(rejected, chain, null, ruleData)).verifyComplete();
        verify(chain, never()).execute(any(ServerWebExchange.class));

        cacheHandle(handle(customized -> {
            customized.setMaxBodySize(6L);
            customized.setFailClosed(true);
        }));
        clearInvocations(chain);
        MockServerWebExchange accepted = exchangeWithBuffers(List.of(
                new DefaultDataBufferFactory().wrap(Arrays.copyOfRange(payload, 0, 2)),
                new DefaultDataBufferFactory().wrap(new byte[0]),
                new DefaultDataBufferFactory().wrap(Arrays.copyOfRange(payload, 2, payload.length))), StandardCharsets.UTF_8, false);
        StepVerifier.create(plugin.doExecute(accepted, chain, null, ruleData)).verifyComplete();
        verify(chain).execute(any(ServerWebExchange.class));
    }

    @Test
    public void testTheDictionaryIsBuiltOffTheRedisIoThreads() {
        final Scheduler redisIo = Schedulers.newParallel("simulated-redis-io");
        try {
            ReactiveRedisTemplate<String, String> redisTemplate = mock(ReactiveRedisTemplate.class);
            ReactiveSetOperations<String, String> setOperations = mock(ReactiveSetOperations.class);
            when(redisTemplate.opsForSet()).thenReturn(setOperations);
            when(setOperations.members(REDIS_KEY)).thenReturn(Flux.just("forbidden", "banned").subscribeOn(redisIo));
            cacheRedisTemplate(redisTemplate);

            final AtomicReference<String> buildThread = new AtomicReference<>();
            StepVerifier.create(plugin.redisAutomaton(redisTemplate, REDIS_KEY, Collections.emptyList())
                            .doOnNext(automaton -> buildThread.set(Thread.currentThread().getName())))
                    .expectNextCount(1)
                    .verifyComplete();

            assertNotNull(buildThread.get(), "the automaton must still be built");
            assertFalse(buildThread.get().startsWith("simulated-redis-io"),
                    "the automaton must not be built on the redis io threads");
        } finally {
            redisIo.dispose();
        }
    }

    @Test
    public void testTheRuleWordsAutomatonBuildIsDeferred() {
        final AtomicReference<String> buildThread = new AtomicReference<>();
        try (MockedStatic<AhoCorasick> automaton = Mockito.mockStatic(AhoCorasick.class)) {
            final AhoCorasick realEmpty = AhoCorasick.empty();
            automaton.when(AhoCorasick::empty).thenReturn(realEmpty);
            automaton.when(() -> AhoCorasick.of(any())).thenAnswer(invocation -> {
                buildThread.set(Thread.currentThread().getName());
                return realEmpty;
            });
            // assembly only: the cpu bound build must not run on the calling thread
            plugin.ruleWordsAutomaton(Arrays.asList("forbidden", "banned"));
            assertNull(buildThread.get(), "the fallback build must be deferred off the assembly thread");
            // and the deferred build still works on subscription
            StepVerifier.create(plugin.ruleWordsAutomaton(Collections.singletonList("forbidden"))).expectNextCount(1).verifyComplete();
        }
    }

    @Test
    public void testCacheHitDoesNotParseTheRuleWords() {
        mockRedisDictionary("forbidden");
        cacheHandle(handle(customized -> customized.setWords("rule-only")));
        // warm the cache with one miss
        StepVerifier.create(plugin.doExecute(exchange("a clean request"), chain, null, ruleData)).verifyComplete();

        final SensitiveWordPlugin spyPlugin = Mockito.spy(plugin);
        StepVerifier.create(spyPlugin.doExecute(exchange("a clean request"), chain, null, ruleData)).verifyComplete();
        verify(spyPlugin, never()).parseWords(anyString());
    }

    @Test
    public void testCacheMissStillParsesTheRuleWords() {
        final SensitiveWordPlugin spyPlugin = Mockito.spy(plugin);
        cacheHandle(handle(customized -> customized.setWords("banned")));
        ReactiveRedisTemplate<String, String> redisTemplate = mock(ReactiveRedisTemplate.class);
        ReactiveSetOperations<String, String> setOperations = mock(ReactiveSetOperations.class);
        when(redisTemplate.opsForSet()).thenReturn(setOperations);
        when(setOperations.members(REDIS_KEY)).thenReturn(Flux.empty());
        cacheRedisTemplate(redisTemplate);

        // the miss path must still parse and enforce the rule words
        StepVerifier.create(spyPlugin.doExecute(exchange("this request is banned"), chain, null, ruleData)).verifyComplete();
        verify(spyPlugin).parseWords("banned");
        verify(chain, never()).execute(any(ServerWebExchange.class));
    }

    @SuppressWarnings("unchecked")
    private void mockRedisDictionary(final String... words) {
        ReactiveRedisTemplate<String, String> redisTemplate = mock(ReactiveRedisTemplate.class);
        ReactiveSetOperations<String, String> setOperations = mock(ReactiveSetOperations.class);
        when(redisTemplate.opsForSet()).thenReturn(setOperations);
        when(setOperations.members(REDIS_KEY)).thenReturn(Flux.fromArray(words));
        cacheRedisTemplate(redisTemplate);
    }

    @SuppressWarnings("unchecked")
    private void cacheRedisTemplate(final ReactiveRedisTemplate<String, String> redisTemplate) {
        SensitiveWordPluginDataHandler.REDIS_TEMPLATES.get()
                .cachedHandle(SensitiveWordPluginDataHandler.PLUGIN_NAME, redisTemplate);
    }

    private SensitiveWordHandle failClosedHandle() {
        SensitiveWordHandle handle = SensitiveWordHandle.newDefaultInstance();
        handle.setRedisKey(REDIS_KEY);
        handle.setRefreshIntervalSeconds(0L);
        handle.setFailClosed(true);
        return handle;
    }

    private SensitiveWordHandle handle(final Consumer<SensitiveWordHandle> customizer) {
        SensitiveWordHandle handle = SensitiveWordHandle.newDefaultInstance();
        handle.setRedisKey(REDIS_KEY);
        customizer.accept(handle);
        return handle;
    }

    private void cacheHandle(final SensitiveWordHandle handle) {
        SensitiveWordPluginDataHandler.CACHED_HANDLE.get()
                .cachedHandle(CacheKeyUtils.INST.getKey(ruleData), handle);
    }

    private MockServerWebExchange exchange(final String body) {
        return MockServerWebExchange.from(MockServerHttpRequest.post("/ai/chat")
                .contentType(MediaType.TEXT_PLAIN)
                .body(body));
    }

    private MockServerWebExchange exchangeWithBody(final byte[] body, final Charset charset, final boolean declaredLength) {
        return exchangeWithBuffers(List.of(new DefaultDataBufferFactory().wrap(body)), charset, declaredLength);
    }

    private MockServerWebExchange exchangeWithBuffers(final List<DataBuffer> buffers, final Charset charset,
                                                     final boolean declaredLength) {
        MockServerHttpRequest.BodyBuilder builder = MockServerHttpRequest.post("/ai/chat")
                .contentType(new MediaType(MediaType.TEXT_PLAIN, charset));
        if (declaredLength) {
            builder.header(HttpHeaders.CONTENT_LENGTH, String.valueOf(buffers.stream().mapToInt(DataBuffer::readableByteCount).sum()));
        }
        return MockServerWebExchange.from(builder.body(Flux.fromIterable(buffers)));
    }

    private List<DataBuffer> splitEachByte(final byte[] body) {
        List<DataBuffer> buffers = new ArrayList<>(body.length);
        for (byte value : body) {
            buffers.add(new DefaultDataBufferFactory().wrap(new byte[]{value}));
        }
        return buffers;
    }

    private MockServerWebExchange jsonExchange(final String body) {
        return MockServerWebExchange.from(MockServerHttpRequest.post("/ai/chat")
                .contentType(MediaType.APPLICATION_JSON)
                .body(body));
    }

    private String chatBody(final String content) {
        return "{\"messages\":[{\"role\":\"user\",\"content\":\"" + content + "\"}]}";
    }
}

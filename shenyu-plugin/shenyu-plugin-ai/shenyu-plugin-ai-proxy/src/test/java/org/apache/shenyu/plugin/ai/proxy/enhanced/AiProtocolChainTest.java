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

package org.apache.shenyu.plugin.ai.proxy.enhanced;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.AiProxyHandle;
import org.apache.shenyu.plugin.ai.pii.PiiDetectionPlugin;
import org.apache.shenyu.plugin.ai.pii.handler.PiiDetectionPluginDataHandler;
import org.apache.shenyu.plugin.ai.prompt.AiPromptPlugin;
import org.apache.shenyu.plugin.ai.prompt.handler.AiPromptPluginDataHandler;
import org.apache.shenyu.plugin.ai.protocol.AiProtocols;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiProxyPluginHandler;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiResponses;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.OpenAi;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyEngine;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.config.AiProxyConfigService;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.NullSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.http.codec.ServerCodecConfigurer;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import static org.apache.shenyu.plugin.ai.proxy.enhanced.AiProxyTestUtils.protocolRouteResolver;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Request processing through the plugins and the proxy's actual decoder.
 */
class AiProtocolChainTest {

    private static final String SELECTOR = "protocol-chain";

    private static final String CHAT_BODY = "{\"messages\":[{\"role\":\"user\",\"content\":\"sample\"}]}";

    private static final String RESPONSES_BODY = "{\"input\":\"sample\"}";

    private static final String MIXED_BODY = "{\"input\":\"sample\",\"messages\":[{\"role\":\"user\",\"content\":\"sample\"}]}";

    private final AiProxyPluginHandler handler = new AiProxyPluginHandler();

    private final AiProxyHandle handle = new AiProxyHandle();

    private final RuleData piiRule = RuleData.builder().selectorId(SELECTOR).id("scan").build();

    private final RuleData promptRule = RuleData.builder().selectorId(SELECTOR).id("decorate")
            .handle("{\"prepend\":\"prefix\",\"preRole\":\"system\"}").build();

    private final List<AiUpstreamRequest> requests = new ArrayList<>();

    @AfterEach
    void cleanup() {
        handler.getSelectorCachedHandle().removeHandle(CacheKeyUtils.INST.getKey(SELECTOR, Constants.DEFAULT_RULE));
        new PiiDetectionPluginDataHandler().removeRule(piiRule);
        new AiPromptPluginDataHandler().removeRule(promptRule);
    }

    @ParameterizedTest
    @NullSource
    @ValueSource(strings = {AiProtocols.OPENAI_CHAT, "custom"})
    void strictScanCannotBeConsumedByAnotherDecoder(final String protocol) {
        if (Objects.nonNull(protocol)) {
            handle.setProtocol(protocol);
        }
        MockServerWebExchange exchange = request(MIXED_BODY);
        StepVerifier.create(scan(exchange, true)).verifyComplete();
        assertEquals(HttpStatus.FORBIDDEN, exchange.getResponse().getStatusCode());
        assertTrue(requests.isEmpty());
    }

    @Test
    void failOpenKeepsTheConfiguredDecoder() {
        handle.setProtocol(AiProtocols.OPENAI_CHAT);
        MockServerWebExchange exchange = request(MIXED_BODY);
        StepVerifier.create(scan(exchange, false)).verifyComplete();
        assertEquals(HttpStatus.OK, exchange.getResponse().getStatusCode());
        assertEquals(1, requests.size());
        assertEquals("/v1/chat/completions", requests.get(0).getUri().getPath());
    }

    @ParameterizedTest
    @ValueSource(strings = {"", AiProtocols.OPENAI_RESPONSES})
    void promptAndStrictScanApplyToTheForwardedInput(final String protocol) throws Exception {
        handle.setProtocol(protocol);
        MockServerWebExchange exchange = request("{\"input\":\"sample\"}");
        StepVerifier.create(prompt(exchange, current -> scan(current, true))).verifyComplete();

        assertEquals(HttpStatus.OK, exchange.getResponse().getStatusCode());
        assertEquals(1, requests.size());
        assertEquals("/v1/responses", requests.get(0).getUri().getPath());
        JsonNode input = new ObjectMapper().readTree(requests.get(0).getBody()).get("input");
        assertEquals(2, input.size());
        assertEquals("prefix", input.get(0).get("content").asText());
        assertEquals("<EXAMPLE>", input.get(1).get("content").asText());
    }

    @ParameterizedTest
    @CsvSource({
        "openai-chat, /v1/chat/completions, messages",
        "openai-responses, /v1/responses, input"
    })
    void matchingDecoderConsumesThePromptOnce(final String protocol, final String path, final String field) throws Exception {
        handle.setProtocol(protocol);
        String body = AiProtocols.OPENAI_CHAT.equals(protocol) ? CHAT_BODY : RESPONSES_BODY;
        MockServerWebExchange exchange = request(path, body);
        StepVerifier.create(prompt(exchange, this::proxy)).verifyComplete();

        assertEquals(HttpStatus.OK, exchange.getResponse().getStatusCode());
        assertEquals(1, requests.size());
        JsonNode items = new ObjectMapper().readTree(requests.get(0).getBody()).get(field);
        assertEquals(2, items.size());
        assertEquals("prefix", items.get(0).get("content").asText());
        assertEquals("sample", items.get(1).get("content").asText());
    }

    @ParameterizedTest
    @ValueSource(strings = {AiProtocols.OPENAI_CHAT, AiProtocols.OPENAI_RESPONSES, "custom"})
    void promptRejectsAConflictingDecoderBeforeForwarding(final String protocol) {
        handle.setProtocol(protocol);
        MockServerWebExchange exchange = AiProtocols.OPENAI_RESPONSES.equals(protocol)
                ? request("/v1/chat/completions", RESPONSES_BODY) : request(CHAT_BODY);
        StepVerifier.create(prompt(exchange, this::proxy)).verifyComplete();

        assertEquals(HttpStatus.FORBIDDEN, exchange.getResponse().getStatusCode());
        assertTrue(requests.isEmpty());
    }

    @Test
    void failOpenScanKeepsThePromptProtocolRequirement() {
        MockServerWebExchange exchange = request(CHAT_BODY);
        StepVerifier.create(prompt(exchange, current -> scan(current, false))).verifyComplete();

        assertEquals(HttpStatus.FORBIDDEN, exchange.getResponse().getStatusCode());
        assertTrue(requests.isEmpty());
    }

    @Test
    void incompleteSuffixDoesNotAddAnEmptyChatMessage() throws Exception {
        promptRule.setHandle("{\"prepend\":\"  prefix  \",\"preRole\":\"system\",\"append\":null,\"postRole\":null}");
        MockServerWebExchange exchange = request("/v1/chat/completions", CHAT_BODY);
        StepVerifier.create(prompt(exchange, this::proxy)).verifyComplete();

        assertEquals(HttpStatus.OK, exchange.getResponse().getStatusCode());
        assertEquals(1, requests.size());
        JsonNode messages = new ObjectMapper().readTree(requests.get(0).getBody()).get("messages");
        assertEquals(2, messages.size());
        assertEquals("  prefix  ", messages.get(0).get("content").asText());
        assertEquals("sample", messages.get(1).get("content").asText());
    }

    @Test
    void appendOnlyPromptRejectsAConflictingDefaultEvenAfterDecoration() {
        promptRule.setHandle("{\"append\":\"suffix\",\"postRole\":\"assistant\"}");
        MockServerWebExchange exchange = request(MIXED_BODY);
        StepVerifier.create(prompt(exchange, this::proxy)).verifyComplete();

        assertEquals(HttpStatus.FORBIDDEN, exchange.getResponse().getStatusCode());
        assertTrue(requests.isEmpty());
    }

    @ParameterizedTest
    @ValueSource(strings = {"{}", "{\"prepend\":\"prefix\"}", "{\"prepend\":\"prefix\",\"preRole\":null}",
            "{\"append\":\"  \",\"postRole\":\"assistant\"}"})
    void incompletePromptDoesNotRestrictTheConfiguredDecoder(final String rule) throws Exception {
        promptRule.setHandle(rule);
        MockServerWebExchange exchange = request(CHAT_BODY);
        StepVerifier.create(prompt(exchange, this::proxy)).verifyComplete();
        assertEquals(HttpStatus.OK, exchange.getResponse().getStatusCode());
        assertEquals(1, requests.size());
        JsonNode messages = new ObjectMapper().readTree(requests.get(0).getBody()).get("messages");
        assertEquals(1, messages.size());
        assertEquals("sample", messages.get(0).get("content").asText());
    }

    @ParameterizedTest
    @ValueSource(strings = {"{\"input\":\"a\",\"input\":\"b\"}", "{\"input\":\"x\",\"model\":\"a\",\"model\":\"b\"}",
            "{'input':'x'}", "{\"input\":\"a\"} {}", "{\"input\":"})
    void promptCannotMakeInvalidJsonAcceptableToProxy(final String body) {
        handle.setProtocol("");
        MockServerWebExchange exchange = request(body);
        StepVerifier.create(prompt(exchange, this::proxy)).verifyComplete();
        assertEquals(HttpStatus.BAD_REQUEST, exchange.getResponse().getStatusCode());
        assertTrue(requests.isEmpty());
    }

    private MockServerWebExchange request(final String body) {
        return request("/v1/responses", body);
    }

    private MockServerWebExchange request(final String path, final String body) {
        return MockServerWebExchange.from(MockServerHttpRequest.post(path).contentType(MediaType.APPLICATION_JSON).body(body));
    }

    private Mono<Void> prompt(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
        new AiPromptPluginDataHandler().handlerRule(promptRule);
        return new AiPromptPlugin(ServerCodecConfigurer.create().getReaders()) {
            Mono<Void> run() {
                return doExecute(exchange, chain, null, promptRule);
            }
        }.run();
    }

    private Mono<Void> scan(final ServerWebExchange exchange, final boolean failClosed) {
        piiRule.setHandle("{\"customPatterns\":\"EXAMPLE=sample\",\"failClosed\":" + failClosed + "}");
        new PiiDetectionPluginDataHandler().handlerRule(piiRule);
        ShenyuPluginChain chain = this::proxy;
        return new PiiDetectionPlugin(ServerCodecConfigurer.create().getReaders(), audit -> { }) {
            Mono<Void> run() {
                return doExecute(exchange, chain, null, piiRule);
            }
        }.run();
    }

    private Mono<Void> proxy(final ServerWebExchange exchange) {
        SelectorData selector = new SelectorData();
        selector.setId(SELECTOR);
        handle.setProvider("OpenAI");
        handle.setBaseUrl("https://main.example");
        handle.setApiKey("test-key");
        handle.setModel("test-model");
        handler.getSelectorCachedHandle().cachedHandle(CacheKeyUtils.INST.getKey(SELECTOR, Constants.DEFAULT_RULE), handle);
        AiProxyEngine engine = AiProxyEngine.builder(new AiProxyProtocolFactory(List.of(new OpenAiChat(), new OpenAiResponses())),
                new AiProxyProviderFactory(List.of(new OpenAi())), protocolRouteResolver(), request -> {
                    requests.add(request);
                    return Mono.just(new AiUpstreamResponse(200, Map.of(), Flux.empty()));
                }).build();
        return new AiProxyPlugin(new AiProxyConfigService(handler), engine, handler)
                .doExecute(exchange, current -> Mono.empty(), selector, new RuleData());
    }
}

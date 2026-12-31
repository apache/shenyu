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

package org.apache.shenyu.plugin.ai.prompt;

import com.google.gson.JsonArray;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.ai.AiNormalizedRequestView;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.convert.plugin.AiPromptConfig;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.Singleton;
import org.apache.shenyu.plugin.ai.common.view.AiRequestViewOperations;
import org.apache.shenyu.plugin.ai.prompt.handler.AiPromptPluginDataHandler;
import org.apache.shenyu.plugin.ai.protocol.AiProtocols;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.core.io.buffer.DefaultDataBufferFactory;
import org.springframework.http.MediaType;
import org.springframework.http.codec.ServerCodecConfigurer;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.reactive.function.server.ServerRequest;
import reactor.core.publisher.Flux;
import reactor.test.StepVerifier;

import java.lang.reflect.Field;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * The prompt plugin publishes the wire view once and, when decoration really changes
 * the body, the effective view with a bumped generation; a consumer that inspected an
 * older generation is observable as superseded.
 */
class AiPromptPluginViewTest {

    private static final String BODY = "{\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}";

    private static final String RESPONSES_BODY = "{\"input\": \"{}\"}";

    private AiPromptPlugin plugin;

    private AiPromptConfig previousConfig;

    @BeforeEach
    void setUp() {
        plugin = new AiPromptPlugin(ServerCodecConfigurer.create().getReaders());
        previousConfig = Singleton.INST.get(AiPromptConfig.class);
    }

    @AfterEach
    void tearDown() throws Exception {
        Field singlesField = Singleton.class.getDeclaredField("SINGLES");
        singlesField.setAccessible(true);
        Map<?, ?> singles = (Map<?, ?>) singlesField.get(null);
        if (Objects.isNull(previousConfig)) {
            singles.remove(AiPromptConfig.class.getName());
        } else {
            Singleton.INST.single(AiPromptConfig.class, previousConfig);
        }
    }

    @Test
    void decorationPublishesTheWireAndEffectiveGenerations() {
        MockServerWebExchange exchange = promptExchange();
        Singleton.INST.single(AiPromptConfig.class, config("system", "be brief", null, null));

        StepVerifier.create(plugin.doExecute(exchange, passthroughChain(), null, rule())).verifyComplete();

        AiNormalizedRequestView view = AiRequestViewOperations.snapshot(exchange).orElseThrow();
        assertEquals(2L, view.generation());
        assertEquals(AiNormalizedRequestView.ViewKind.EFFECTIVE, view.viewKind());
        assertEquals(PluginEnum.AI_PROMPT.getName(), view.mutator());
        assertEquals(2, view.messages().size());
        assertEquals("system", view.messages().get(0).role());
        assertEquals("be brief", view.messages().get(0).textPrefix());
        assertEquals("user", view.messages().get(1).role());
    }

    @Test
    void invalidResponsesBodyKeepsOnlyTheUnsupportedWireView() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/v1/responses")
                .contentType(MediaType.APPLICATION_JSON)
                .body("{\"input\":\"first\",\"input\":\"second\"}"));
        Singleton.INST.single(AiPromptConfig.class, config("system", "be brief", null, null));

        StepVerifier.create(plugin.doExecute(exchange, passthroughChain(), null, rule())).verifyComplete();

        AiNormalizedRequestView view = AiRequestViewOperations.snapshot(exchange).orElseThrow();
        assertEquals(1L, view.generation());
        assertEquals(AiNormalizedRequestView.ViewKind.WIRE, view.viewKind());
        assertEquals(AiProtocols.OPENAI_RESPONSES, view.protocol());
        assertTrue(view.unsupported());
    }

    @ParameterizedTest
    @CsvSource(delimiter = '|', value = {
        "false|{\"prepend\":\"prefix\"}",
        "true|{\"postRole\":\"assistant\"}",
        "false|{\"prepend\":\"prefix\",\"preRole\":null}",
        "true|{\"append\":null,\"postRole\":\"assistant\"}",
        "false|{\"prepend\":\"  \",\"preRole\":\"system\"}",
        "true|{\"append\":\"suffix\",\"postRole\":\"  \"}",
        "false|{\"append\":\"suffix\",\"postRole\":\"\"}",
        "true|{\"prepend\":\"\",\"preRole\":\"system\"}"
    })
    void incompletePromptKeepsOriginalResponsesBody(final boolean ruleLevel, final String json) {
        assertEquals(RESPONSES_BODY, forwardResponses(ruleLevel, json));
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void responsesInjectsOnlyTheCompletePrefix(final boolean ruleLevel) {
        String json = "{\"prepend\":\"prefix\",\"preRole\":\"system\",\"append\":null,\"postRole\":null}";
        String expected = "{\"input\":[{\"role\":\"system\",\"content\":\"prefix\"},{\"role\":\"user\",\"content\":\"{}\"}]}";
        assertEquals(JsonParser.parseString(expected), JsonParser.parseString(forwardResponses(ruleLevel, json)));
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void responsesInjectsOnlyTheCompleteSuffix(final boolean ruleLevel) {
        String json = "{\"prepend\":\"prefix\",\"preRole\":null,\"append\":\"suffix\",\"postRole\":\"assistant\"}";
        String expected = "{\"input\":[{\"role\":\"user\",\"content\":\"{}\"},{\"role\":\"assistant\",\"content\":\"suffix\"}]}";
        assertEquals(JsonParser.parseString(expected), JsonParser.parseString(forwardResponses(ruleLevel, json)));
    }

    @Test
    void passThroughWithoutDecorationKeepsTheWireGeneration() {
        MockServerWebExchange exchange = promptExchange();
        Singleton.INST.single(AiPromptConfig.class, new AiPromptConfig());

        StepVerifier.create(plugin.doExecute(exchange, passthroughChain(), null, rule())).verifyComplete();

        AiNormalizedRequestView view = AiRequestViewOperations.snapshot(exchange).orElseThrow();
        assertEquals(1L, view.generation());
        assertEquals(AiNormalizedRequestView.ViewKind.WIRE, view.viewKind());
        assertEquals(1, view.messages().size());
        assertEquals("user", view.messages().get(0).role());
        assertEquals("hello", view.messages().get(0).textPrefix());
    }

    @Test
    void aConsumerOfThePreDecorationGenerationIsSuperseded() {
        MockServerWebExchange exchange = promptExchange();
        AiRequestViewOperations.ensurePublished(exchange, BODY, null);
        AiRequestViewOperations.snapshotAndRecordInspection(exchange, "preTemplateConsumer");
        Singleton.INST.single(AiPromptConfig.class, config("system", "be brief", null, null));

        StepVerifier.create(plugin.doExecute(exchange, passthroughChain(), null, rule())).verifyComplete();
        AiRequestViewOperations.snapshotAndRecordInspection(exchange, PluginEnum.AI_TOKEN_LIMITER.getName());

        List<AiRequestViewOperations.Inspection> report = AiRequestViewOperations.inspectionReport(exchange);
        assertEquals(2, report.size());
        assertEquals("preTemplateConsumer", report.get(0).consumer());
        assertFalse(report.get(0).current());
        assertEquals(PluginEnum.AI_TOKEN_LIMITER.getName(), report.get(1).consumer());
        assertTrue(report.get(1).current());
    }

    @ParameterizedTest
    @CsvSource({"true, false", "false, true", "true, true", "false, false"})
    void chatDecorationPreservesStructuredMessagesAndToolArguments(final boolean prepend, final boolean append) {
        String body = """
                {
                  "tools": [{"type":"function","function":{"name":"weather","parameters":{"type":"object"}}}],
                  "messages": [
                    {"role":"user","content":[{"type":"text","text":"weather?"}]},
                    {"role":"assistant","content":null,"tool_calls":[{"id":"call1","type":"function",
                      "function":{"name":"weather","arguments":"{\\"city\\":\\"Paris\\"}"}}]},
                    {"role":"tool","tool_call_id":"call1","content":"{\\"temperature\\":16}"}
                  ]
                }""";
        Singleton.INST.single(AiPromptConfig.class, config("system", prepend ? "prefix" : null, "user", append ? "suffix" : null));
        JsonObject expected = JsonParser.parseString(body).getAsJsonObject();
        JsonArray messages = new JsonArray();
        if (prepend) {
            messages.add(JsonParser.parseString("{\"role\":\"system\",\"content\":\"prefix\"}"));
        }
        messages.addAll(expected.getAsJsonArray("messages"));
        if (append) {
            messages.add(JsonParser.parseString("{\"role\":\"user\",\"content\":\"suffix\"}"));
        }
        expected.add("messages", messages);

        String forwarded = forwardedBody(body);
        assertEquals(expected, JsonParser.parseString(forwarded));
        if (!prepend && !append) {
            assertEquals(body, forwarded);
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void responsesDecorationPreservesInstructionsAndToolOutput(final boolean decorate) {
        String body = """
                {"instructions":"summarize","input":[
                  {"type":"function_call_output","call_id":"call1","output":"{\\"temperature\\":16}"}
                ]}""";
        Singleton.INST.single(AiPromptConfig.class, decorate ? config("system", "prefix", "user", "suffix") : new AiPromptConfig());
        String forwarded = forwardedBody(body);
        if (!decorate) {
            assertEquals(body, forwarded);
            return;
        }
        JsonObject expected = JsonParser.parseString(body).getAsJsonObject();
        JsonArray input = new JsonArray();
        input.add(JsonParser.parseString("{\"role\":\"system\",\"content\":\"prefix\"}"));
        input.addAll(expected.getAsJsonArray("input"));
        input.add(JsonParser.parseString("{\"role\":\"user\",\"content\":\"suffix\"}"));
        expected.add("input", input);
        assertEquals(expected, JsonParser.parseString(forwarded));
    }

    @Test
    void aBodyStreamedInSplitsStillYieldsOneView() {
        DefaultDataBufferFactory buffers = DefaultDataBufferFactory.sharedInstance;
        String firstPart = BODY.substring(0, 30);
        String secondPart = BODY.substring(30);
        MockServerHttpRequest request = MockServerHttpRequest.post("/ai/prompt")
                .contentType(MediaType.APPLICATION_JSON)
                .body(Flux.just(buffers.wrap(firstPart.getBytes()), buffers.wrap(secondPart.getBytes())));
        MockServerWebExchange exchange = MockServerWebExchange.from(request);
        Singleton.INST.single(AiPromptConfig.class, new AiPromptConfig());

        StepVerifier.create(plugin.doExecute(exchange, passthroughChain(), null, rule())).verifyComplete();

        AiNormalizedRequestView view = AiRequestViewOperations.snapshot(exchange).orElseThrow();
        assertEquals(1L, view.generation());
        assertEquals(1, view.messages().size());
        assertEquals("hello", view.messages().get(0).textPrefix());
    }

    private String forwardedBody(final String body) {
        AtomicReference<String> received = new AtomicReference<>();
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/ai/prompt")
                .contentType(MediaType.APPLICATION_JSON).body(body));
        ShenyuPluginChain chain = forwarded -> ServerRequest.create(forwarded, ServerCodecConfigurer.create().getReaders())
                .bodyToMono(String.class).doOnNext(received::set).then();
        StepVerifier.create(plugin.doExecute(exchange, chain, null, rule())).verifyComplete();
        return received.get();
    }

    private String forwardResponses(final boolean ruleLevel, final String json) {
        final AiPromptPluginDataHandler handler = new AiPromptPluginDataHandler();
        final RuleData rule = rule();
        final MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post("/v1/responses")
                .contentType(MediaType.APPLICATION_JSON).body(RESPONSES_BODY));
        AtomicReference<String> forwarded = new AtomicReference<>();
        final ShenyuPluginChain chain = current -> ServerRequest.create(current, ServerCodecConfigurer.create().getReaders())
                .bodyToMono(String.class).doOnNext(forwarded::set).then();
        try {
            if (ruleLevel) {
                rule.setHandle(json);
                handler.handlerRule(rule);
            } else {
                handler.handlerPlugin(PluginData.builder().enabled(true).config(json).build());
            }
            StepVerifier.create(plugin.doExecute(exchange, chain, null, rule)).verifyComplete();
            assertEquals(RESPONSES_BODY.equals(forwarded.get()) ? 1L : 2L, AiRequestViewOperations.currentGeneration(exchange));
            return forwarded.get();
        } finally {
            handler.removeRule(rule);
        }
    }

    private MockServerWebExchange promptExchange() {
        return MockServerWebExchange.from(MockServerHttpRequest.post("/ai/prompt")
                .contentType(MediaType.APPLICATION_JSON)
                .body(BODY));
    }

    private AiPromptConfig config(final String preRole, final String prepend, final String postRole, final String append) {
        AiPromptConfig config = new AiPromptConfig();
        config.setPreRole(preRole);
        config.setPrepend(prepend);
        config.setPostRole(postRole);
        config.setAppend(append);
        return config;
    }

    private RuleData rule() {
        return RuleData.builder().selectorId("prompt-view").id("view-rule").build();
    }

    private ShenyuPluginChain passthroughChain() {
        return exchange -> ServerRequest.create(exchange, ServerCodecConfigurer.create().getReaders())
                .bodyToMono(String.class).then();
    }
}

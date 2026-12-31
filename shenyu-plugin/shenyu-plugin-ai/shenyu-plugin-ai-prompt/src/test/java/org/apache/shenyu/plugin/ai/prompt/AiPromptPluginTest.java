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
import com.google.gson.JsonPrimitive;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.convert.plugin.AiPromptConfig;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.Singleton;
import org.apache.shenyu.plugin.ai.prompt.handler.AiPromptPluginDataHandler;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.base.utils.AiPassthroughPolicy;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.http.MediaType;
import org.springframework.http.codec.HttpMessageReader;
import org.springframework.http.codec.ServerCodecConfigurer;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.reactive.function.server.ServerRequest;
import reactor.test.StepVerifier;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;

class AiPromptPluginTest {

    private AiPromptPlugin plugin;

    private List<HttpMessageReader<?>> messageReaders;

    @BeforeEach
    void setUp() {
        messageReaders = List.of(mock(HttpMessageReader.class));
        plugin = new AiPromptPlugin(messageReaders);
    }

    @Test
    void testNamed() {

        assertEquals(PluginEnum.AI_PROMPT.getName(), plugin.named());
    }

    @Test
    void testGetOrder() {

        assertEquals(PluginEnum.AI_PROMPT.getCode(), plugin.getOrder());
    }

    @Test
    void testRuleConfigDoesNotMutatePluginConfig() throws Exception {
        Field singlesField = Singleton.class.getDeclaredField("SINGLES");
        singlesField.setAccessible(true);
        Map<?, ?> singles = (Map<?, ?>) singlesField.get(null);
        AiPromptConfig previousConfig = Singleton.INST.get(AiPromptConfig.class);
        String baseConfigJson = "{\"prepend\":\"base prefix\",\"preRole\":\"system\","
                + "\"append\":\"base suffix\",\"postRole\":\"assistant\"}";
        AiPromptConfig baseConfig = GsonUtils.getInstance().fromJson(baseConfigJson, AiPromptConfig.class);
        RuleData ruleA = RuleData.builder().selectorId("prompt-isolation").id("a")
                .handle("{\"prepend\":\"rule-A\",\"preRole\":\"developer\"}").build();
        RuleData ruleB = RuleData.builder().selectorId("prompt-isolation").id("b").build();
        AiPromptPluginDataHandler handler = new AiPromptPluginDataHandler();
        List<HttpMessageReader<?>> readers = ServerCodecConfigurer.create().getReaders();
        AiPromptPlugin requestPlugin = new AiPromptPlugin(readers);
        List<Object> results = new ArrayList<>();
        ShenyuPluginChain chain = exchange -> {
            assertTrue(AiPassthroughPolicy.isIncompatible(exchange));
            return ServerRequest.create(exchange, readers).bodyToMono(String.class)
                    .doOnNext(body -> results.add(GsonUtils.getInstance().convertToMap(body).get("messages"))).then();
        };
        try {
            Singleton.INST.single(AiPromptConfig.class, baseConfig);
            handler.handlerRule(ruleA);
            Map<String, String> originalMessage = Map.of("role", "user", "content", "hello");
            StepVerifier.create(requestPlugin.doExecute(promptExchange(), chain, null, ruleA)).verifyComplete();
            assertEquals(List.of(Map.of("role", "developer", "content", "rule-A"), originalMessage), results.get(0));
            assertEquals(GsonUtils.getInstance().fromJson(baseConfigJson, AiPromptConfig.class), Singleton.INST.get(AiPromptConfig.class));
            StepVerifier.create(requestPlugin.doExecute(promptExchange(), chain, null, ruleB)).verifyComplete();
            assertEquals(List.of(Map.of("role", "system", "content", "base prefix"), originalMessage,
                    Map.of("role", "assistant", "content", "base suffix")), results.get(1));
        } finally {
            AiPromptPluginDataHandler.CACHED_HANDLE.get().removeHandle(CacheKeyUtils.INST.getKey(ruleA));
            if (Objects.isNull(previousConfig)) {
                singles.remove(AiPromptConfig.class.getName());
            } else {
                Singleton.INST.single(AiPromptConfig.class, previousConfig);
            }
        }
    }

    @Test
    void testDecorateBodyReturnsOriginalWhenNoMessages() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        String body = "{\"model\":\"gpt-4\"}";
        String result = invokeDecorateBody(body, config);
        assertEquals(body, result);
    }

    @Test
    void testDecorateBodyReturnsOriginalWhenMessagesEmpty() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        String body = "{\"messages\":[]}";
        String result = invokeDecorateBody(body, config);
        assertEquals(body, result);
    }

    @SuppressWarnings("unchecked")
    @Test
    void testDecorateBodyWithPrependAndAppend() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("system instruction");
        config.setPreRole("system");
        config.setAppend("post instruction");
        config.setPostRole("assistant");

        String body = "{\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}";
        String result = invokeDecorateBody(body, config);

        Map<String, Object> resultMap = GsonUtils.getInstance().convertToMap(result);
        List<Map<String, Object>> messages = (List<Map<String, Object>>) resultMap.get("messages");

        assertEquals(3, messages.size());
        assertEquals("system instruction", messages.get(0).get("content"));
        assertEquals("system", messages.get(0).get("role"));
        assertEquals("hello", messages.get(1).get("content"));
        assertEquals("user", messages.get(1).get("role"));
        assertEquals("post instruction", messages.get(2).get("content"));
        assertEquals("assistant", messages.get(2).get("role"));
    }

    @SuppressWarnings("unchecked")
    @Test
    void testDecorateBodyWithOnlyPrepend() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("system instruction");
        config.setPreRole("system");

        String body = "{\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}";
        String result = invokeDecorateBody(body, config);

        Map<String, Object> resultMap = GsonUtils.getInstance().convertToMap(result);
        List<Map<String, Object>> messages = (List<Map<String, Object>>) resultMap.get("messages");

        assertEquals(2, messages.size());
        assertEquals("system instruction", messages.get(0).get("content"));
        assertEquals("hello", messages.get(1).get("content"));
    }

    @SuppressWarnings("unchecked")
    @Test
    void testDecorateBodyPreservesAllOriginalMessages() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("system prompt");
        config.setPreRole("system");
        config.setAppend("footer");
        config.setPostRole("assistant");

        String body = "{\"messages\":["
                + "{\"role\":\"system\",\"content\":\"sys\"},"
                + "{\"role\":\"user\",\"content\":\"hi\"},"
                + "{\"role\":\"assistant\",\"content\":\"hello\"},"
                + "{\"role\":\"user\",\"content\":\"how are you\"}"
                + "]}";
        String result = invokeDecorateBody(body, config);

        Map<String, Object> resultMap = GsonUtils.getInstance().convertToMap(result);
        List<Map<String, Object>> messages = (List<Map<String, Object>>) resultMap.get("messages");

        assertEquals(6, messages.size());
        assertEquals("system prompt", messages.get(0).get("content"));
        assertEquals("sys", messages.get(1).get("content"));
        assertEquals("hi", messages.get(2).get("content"));
        assertEquals("hello", messages.get(3).get("content"));
        assertEquals("how are you", messages.get(4).get("content"));
        assertEquals("footer", messages.get(5).get("content"));
    }

    @SuppressWarnings("unchecked")
    @Test
    void testDecorateBodyNoPrependOrAppend() throws Exception {
        AiPromptConfig config = new AiPromptConfig();

        String body = "{\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}";
        String result = invokeDecorateBody(body, config);

        Map<String, Object> resultMap = GsonUtils.getInstance().convertToMap(result);
        List<Map<String, Object>> messages = (List<Map<String, Object>>) resultMap.get("messages");

        assertEquals(1, messages.size());
        assertEquals("hello", messages.get(0).get("content"));
    }

    @SuppressWarnings("unchecked")
    @Test
    void testDecorateBodyPrependWithoutRoleIgnored() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("system instruction");

        String body = "{\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}";
        String result = invokeDecorateBody(body, config);

        Map<String, Object> resultMap = GsonUtils.getInstance().convertToMap(result);
        List<Map<String, Object>> messages = (List<Map<String, Object>>) resultMap.get("messages");

        assertEquals(1, messages.size());
        assertEquals("hello", messages.get(0).get("content"));
    }

    @SuppressWarnings("unchecked")
    @Test
    void testDecorateBodyPreservesOtherFields() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("prefix");
        config.setPreRole("system");

        String body = "{\"model\":\"gpt-4\",\"temperature\":0.7,\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}]}";
        String result = invokeDecorateBody(body, config);

        Map<String, Object> resultMap = GsonUtils.getInstance().convertToMap(result);
        assertEquals("gpt-4", resultMap.get("model"));
        assertEquals(0.7, ((Number) resultMap.get("temperature")).doubleValue(), 0.001);

        List<Map<String, Object>> messages = (List<Map<String, Object>>) resultMap.get("messages");
        assertEquals(2, messages.size());
    }

    @Test
    void testResponsesStringInputConvertedToItemsArray() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("X");
        config.setPreRole("system");
        Map<String, Object> result = GsonUtils.getInstance().convertToMap(
                forwardThroughPlugin(config, "/v1/responses", "{\"input\":\"hi\",\"stream\":false}"));
        assertEquals(List.of(Map.of("role", "system", "content", "X"), Map.of("role", "user", "content", "hi")), result.get("input"));
        assertEquals(Boolean.FALSE, result.get("stream"));
    }

    @ParameterizedTest
    @ValueSource(strings = {"{}", "{\"key\":1}"})
    void testResponsesJsonTextRemainsUserContent(final String input) throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("X");
        config.setPreRole("system");
        JsonObject body = new JsonObject();
        body.addProperty("input", input);

        String forwarded = forwardThroughPlugin(config, "/v1/responses", body.toString());
        JsonObject result = JsonParser.parseString(forwarded).getAsJsonObject();
        assertTrue(result.get("input").isJsonArray());
        JsonArray items = result.getAsJsonArray("input");
        assertEquals(2, items.size());
        assertEquals(JsonParser.parseString("{\"role\":\"system\",\"content\":\"X\"}"), items.get(0));
        assertEquals("user", items.get(1).getAsJsonObject().get("role").getAsString());
        assertEquals(new JsonPrimitive(input), items.get(1).getAsJsonObject().get("content"));
    }

    @Test
    void testResponsesInjectionPreservesInputItemsAndOtherFields() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setAppend("Y");
        config.setPostRole("assistant");
        String body = "{\"input\":[{\"type\":\"function_call\",\"arguments\":\"{}\"}],"
                + "\"instructions\":\"{}\",\"stream\":false,\"metadata\":null,\"max_output_tokens\":42}";
        JsonObject expected = JsonParser.parseString(body).getAsJsonObject();
        expected.getAsJsonArray("input").add(JsonParser.parseString("{\"role\":\"assistant\",\"content\":\"Y\"}"));

        assertEquals(expected, JsonParser.parseString(forwardThroughPlugin(config, "/v1/responses", body)));
    }

    @Test
    void testResponsesArrayInputInjectedAtHeadAndTail() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("X");
        config.setPreRole("system");
        config.setAppend("Y");
        config.setPostRole("assistant");
        Map<String, Object> result = GsonUtils.getInstance().convertToMap(
                forwardThroughPlugin(config, "/generate", "{\"model\":\"gpt-5\",\"input\":[{\"role\":\"user\",\"content\":\"hi\"}]}"));
        assertEquals(List.of(Map.of("role", "system", "content", "X"), Map.of("role", "user", "content", "hi"),
                Map.of("role", "assistant", "content", "Y")), result.get("input"));
        assertEquals("gpt-5", result.get("model"));
    }

    @Test
    void testResponsesBodyWithoutInjectionIsForwardedUnchanged() throws Exception {
        String body = "{\"input\":\"hi\"}";
        assertEquals(body, forwardThroughPlugin(new AiPromptConfig(), "/v1/responses", body));
    }

    @ParameterizedTest
    @ValueSource(strings = {"{}", "false", "42", "null"})
    void testResponsesUnsupportedInputIsForwardedUnchanged(final String input) throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("X");
        config.setPreRole("system");
        String body = "{\"input\": " + input + "}";
        assertEquals(body, forwardThroughPlugin(config, "/v1/responses", body));
    }

    @Test
    void testResponsesNonObjectBodyIsForwardedUnchanged() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("X");
        config.setPreRole("system");
        assertEquals("[]", forwardThroughPlugin(config, "/v1/responses", "[]"));
    }

    @ParameterizedTest
    @ValueSource(strings = {
            "{\"input\":\"hi\",\"model\":\"a\",\"model\":\"b\"}",
            "{\"input\":\"a\",\"input\":\"b\"}",
            "{'input':'hi'}",
            "{\"input\":\"hi\"} {}",
            "{\"input\":\"hi\""
    })
    void testResponsesInvalidJsonIsForwardedVerbatim(final String body) throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("X");
        config.setPreRole("system");
        assertEquals(body, forwardThroughPlugin(config, "/v1/responses", body));
    }

    @ParameterizedTest
    @ValueSource(strings = {
            "{\"messages\":[{\"role\":\"user\",\"content\":\"first\",\"content\":\"second\"}]}",
            "{\"messages\":\"invalid\"}"
    })
    void testChatInvalidRequestsAreForwardedVerbatim(final String body) throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("X");
        config.setPreRole("system");
        assertEquals(body, forwardThroughPlugin(config, "/v1/chat/completions", body));
    }

    @Test
    void testResponsesInjectionPreservesDecimalPrecision() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("X");
        config.setPreRole("system");
        String body = "{\"input\":\"hi\",\"temperature\":0.1234567890123456789}";
        JsonObject result = JsonParser.parseString(forwardThroughPlugin(config, "/v1/responses", body)).getAsJsonObject();
        assertEquals(2, result.getAsJsonArray("input").size());
        assertEquals("0.1234567890123456789", result.get("temperature").getAsString());
    }

    @Test
    void testChatInjectionPreservesDecimalPrecision() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("X");
        config.setPreRole("system");
        String body = "{\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}],\"temperature\":0.1234567890123456789}";
        JsonObject result = JsonParser.parseString(forwardThroughPlugin(config, "/v1/chat/completions", body))
                .getAsJsonObject();
        assertEquals(2, result.getAsJsonArray("messages").size());
        JsonPrimitive temperature = result.getAsJsonPrimitive("temperature");
        assertTrue(temperature.isNumber(), "temperature must remain a JSON number");
        assertEquals("0.1234567890123456789", temperature.getAsString());
    }

    @Test
    void testChatJsonLookingContentRemainsString() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("X");
        config.setPreRole("system");
        String jsonContent = "{\"orderId\":42}";
        String body = "{\"model\":\"gpt-4\",\"messages\":[{\"role\":\"user\",\"content\":"
                + new JsonPrimitive(jsonContent) + "},"
                + "{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":"
                + new JsonPrimitive(jsonContent) + "}]}]}";

        JsonObject result = JsonParser.parseString(forwardThroughPlugin(config, "/v1/chat/completions", body))
                .getAsJsonObject();
        JsonArray messages = result.getAsJsonArray("messages");
        assertEquals(3, messages.size());
        assertEquals("system", messages.get(0).getAsJsonObject().get("role").getAsString());
        JsonObject userMessage = messages.get(1).getAsJsonObject();
        assertTrue(userMessage.get("content").isJsonPrimitive()
                && userMessage.get("content").getAsJsonPrimitive().isString(),
                "a JSON-looking chat content must remain a string");
        assertEquals(jsonContent, userMessage.get("content").getAsString());
        JsonObject contentPart = messages.get(2).getAsJsonObject().getAsJsonArray("content").get(0).getAsJsonObject();
        assertTrue(contentPart.get("text").isJsonPrimitive()
                && contentPart.get("text").getAsJsonPrimitive().isString(),
                "a JSON-looking multimodal text must remain a string");
        assertEquals(jsonContent, contentPart.get("text").getAsString());
    }

    @Test
    void testChatToolCallArgumentsRemainJsonString() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("X");
        config.setPreRole("system");
        String arguments = "{\"city\":\"Paris\"}";
        String body = "{\"model\":\"gpt-4\",\"messages\":[{\"role\":\"assistant\",\"content\":null,"
                + "\"tool_calls\":[{\"id\":\"call_1\",\"type\":\"function\","
                + "\"function\":{\"name\":\"lookup\",\"arguments\":" + new JsonPrimitive(arguments) + "}}]}]}";

        JsonObject result = JsonParser.parseString(forwardThroughPlugin(config, "/v1/chat/completions", body))
                .getAsJsonObject();
        JsonObject assistant = result.getAsJsonArray("messages").get(1).getAsJsonObject();
        assertTrue(assistant.has("content") && assistant.get("content").isJsonNull(),
                "explicit null content must be preserved");
        JsonObject function = assistant.getAsJsonArray("tool_calls").get(0).getAsJsonObject()
                .getAsJsonObject("function");
        assertTrue(function.get("arguments").isJsonPrimitive()
                && function.get("arguments").getAsJsonPrimitive().isString(),
                "tool_calls arguments must remain a JSON string");
        assertEquals(arguments, function.get("arguments").getAsString());
    }

    @ParameterizedTest
    @ValueSource(strings = {"{not json}", "{name}", "{}", "[1, 2]"})
    void testChatJsonLookingStringsAreForwardedUnchanged(final String content) throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("X");
        config.setPreRole("system");
        String body = "{\"model\":\"gpt-4\",\"messages\":[{\"role\":\"user\",\"content\":"
                + new JsonPrimitive(content) + "}]}";

        JsonObject result = JsonParser.parseString(forwardThroughPlugin(config, "/v1/chat/completions", body))
                .getAsJsonObject();
        JsonArray messages = result.getAsJsonArray("messages");
        assertEquals(2, messages.size());
        assertTrue(messages.get(1).getAsJsonObject().get("content").isJsonPrimitive()
                && messages.get(1).getAsJsonObject().get("content").getAsJsonPrimitive().isString(),
                "a JSON-looking chat content must remain a string");
        assertEquals(content, messages.get(1).getAsJsonObject().get("content").getAsString());
    }

    @Test
    void testUnknownProtocolForwardsBodyUnchanged() throws Exception {
        AiPromptConfig config = new AiPromptConfig();
        config.setPrepend("X");
        config.setPreRole("system");
        String body = "{\"prompt\":\"x\"}";
        assertEquals(body, forwardThroughPlugin(config, "/generate", body));
    }

    private String forwardThroughPlugin(final AiPromptConfig config, final String path, final String body) throws Exception {
        AiPromptConfig previousConfig = Singleton.INST.get(AiPromptConfig.class);
        List<HttpMessageReader<?>> readers = ServerCodecConfigurer.create().getReaders();
        AiPromptPlugin requestPlugin = new AiPromptPlugin(readers);
        List<String> bodies = new ArrayList<>();
        ShenyuPluginChain chain = exchange -> ServerRequest.create(exchange, readers).bodyToMono(String.class)
                .doOnNext(bodies::add).then();
        RuleData rule = RuleData.builder().selectorId("prompt-protocol").id("protocol-rule").build();
        try {
            Singleton.INST.single(AiPromptConfig.class, config);
            MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.post(path)
                    .contentType(MediaType.APPLICATION_JSON)
                    .body(body));
            StepVerifier.create(requestPlugin.doExecute(exchange, chain, null, rule)).verifyComplete();
        } finally {
            Field singlesField = Singleton.class.getDeclaredField("SINGLES");
            singlesField.setAccessible(true);
            Map<?, ?> singles = (Map<?, ?>) singlesField.get(null);
            if (Objects.isNull(previousConfig)) {
                singles.remove(AiPromptConfig.class.getName());
            } else {
                Singleton.INST.single(AiPromptConfig.class, previousConfig);
            }
        }
        assertEquals(1, bodies.size());
        return bodies.get(0);
    }

    private MockServerWebExchange promptExchange() {
        return MockServerWebExchange.from(MockServerHttpRequest.post("/ai/prompt")
                .contentType(MediaType.APPLICATION_JSON)
                .body("{\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}"));
    }

    private String invokeDecorateBody(final String body, final AiPromptConfig config) throws Exception {
        Method method = AiPromptPlugin.class.getDeclaredMethod("decorateBody", String.class, AiPromptConfig.class);
        method.setAccessible(true);
        return (String) method.invoke(plugin, body, config);
    }
}

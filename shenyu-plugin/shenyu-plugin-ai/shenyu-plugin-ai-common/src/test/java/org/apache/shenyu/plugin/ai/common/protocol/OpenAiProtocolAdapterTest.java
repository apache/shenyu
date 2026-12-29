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

package org.apache.shenyu.plugin.ai.common.protocol;

import com.openai.core.ObjectMappers;
import com.openai.models.chat.completions.ChatCompletionCreateParams;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

public final class OpenAiProtocolAdapterTest {

    private static final String BASE_BODY = "{\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}";

    @Test
    void testNullRequestBody() {
        assertThrows(ShenyuException.class,
                () -> OpenAiProtocolAdapter.toChatCompletionRequest(null, false));
    }

    @Test
    void testEmptyRequestBody() {
        assertThrows(ShenyuException.class,
                () -> OpenAiProtocolAdapter.toChatCompletionRequest("", false));
    }

    @Test
    void testStreamFlagSet() {
        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(BASE_BODY, true);
        assertNotNull(req);
        assertEquals(Boolean.TRUE, req._additionalProperties().get("stream").asBoolean().orElseThrow());
    }

    @Test
    void testResolveStreamClientTrueOverridesFallbackFalse() {
        final String body = "{\"model\":\"m\",\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}],\"stream\":true}";
        assertTrue(OpenAiProtocolAdapter.resolveStream(body, false));
    }

    @Test
    void testResolveStreamClientFalseOverridesFallbackTrue() {
        final String body = "{\"model\":\"m\",\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}],\"stream\":false}";
        assertFalse(OpenAiProtocolAdapter.resolveStream(body, true));
    }

    @Test
    void testResolveStreamFallbackWhenClientMissing() {
        assertTrue(OpenAiProtocolAdapter.resolveStream(BASE_BODY, true));
        assertFalse(OpenAiProtocolAdapter.resolveStream(BASE_BODY, false));
    }

    @Test
    void testResolveStreamFallbackWhenClientMissingAndConfigNull() {
        assertFalse(OpenAiProtocolAdapter.resolveStream(BASE_BODY, null));
    }

    @Test
    void testResolveStreamFallbackWhenBodyEmpty() {
        assertTrue(OpenAiProtocolAdapter.resolveStream("", true));
        assertFalse(OpenAiProtocolAdapter.resolveStream("", false));
    }

    @Test
    void testStreamFlagUnset() {
        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(BASE_BODY, false);
        assertNotNull(req);
        assertEquals(Boolean.FALSE, req._additionalProperties().get("stream").asBoolean().orElseThrow());
    }

    @Test
    void testMaxCompletionTokensPreservedAsIs() {
        final String body = "{\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}],\"max_completion_tokens\":100}";
        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(body, false);
        assertNotNull(req);
        assertEquals(100, req.maxCompletionTokens().orElseThrow().intValue());
    }

    @Test
    void testFallbackModelOverridesClientModel() {
        final String body = "{\"model\":\"client-model\",\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}]}";
        final AiCommonConfig config = new AiCommonConfig();
        config.setModel("fallback-model");

        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(body, false, config);
        assertEquals("fallback-model", req.model().asString());
    }

    @Test
    void testFallbackModelWhenClientMissing() {
        final AiCommonConfig config = new AiCommonConfig();
        config.setModel("admin-model");

        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(BASE_BODY, false, config);
        assertEquals("admin-model", req.model().asString());
    }

    @Test
    void testNoFallbackModelWhenConfigIsNull() {
        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(BASE_BODY, false, null);
        assertNotNull(req);
    }

    @Test
    void testNoFallbackWhenConfigModelIsNull() {
        final AiCommonConfig config = new AiCommonConfig();
        config.setModel(null);

        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(BASE_BODY, false, config);
        assertNotNull(req);
    }

    @Test
    void testNoFallbackWhenConfigModelIsEmpty() {
        final AiCommonConfig config = new AiCommonConfig();
        config.setModel("");

        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(BASE_BODY, false, config);
        assertNotNull(req);
    }

    @Test
    void testFallbackTemperatureOverridesClient() {
        final String body = "{\"model\":\"m\",\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}],\"temperature\":0.5}";
        final AiCommonConfig config = new AiCommonConfig();
        config.setTemperature(0.9);

        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(body, false, config);
        assertEquals(0.9, req.temperature().orElseThrow(), 0.001);
    }

    @Test
    void testFallbackTemperatureWhenClientMissing() {
        final AiCommonConfig config = new AiCommonConfig();
        config.setTemperature(0.7);

        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(BASE_BODY, false, config);
        assertEquals(0.7, req.temperature().orElseThrow(), 0.001);
    }

    @Test
    void testNoFallbackWhenConfigTemperatureIsNull() {
        final AiCommonConfig config = new AiCommonConfig();
        config.setTemperature(null);

        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(BASE_BODY, false, config);
        assertNotNull(req);
    }

    @Test
    void testFallbackMaxTokensOverridesClient() {
        final String body = "{\"model\":\"m\",\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}],\"max_tokens\":200}";
        final AiCommonConfig config = new AiCommonConfig();
        config.setMaxTokens(500);

        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(body, false, config);
        assertEquals(500, req.maxTokens().orElseThrow().intValue());
    }

    @Test
    void testFallbackMaxTokensWhenClientMissing() {
        final AiCommonConfig config = new AiCommonConfig();
        config.setMaxTokens(500);

        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(BASE_BODY, false, config);
        assertEquals(500, req.maxTokens().orElseThrow().intValue());
    }

    @Test
    void testNoFallbackMaxTokensWhenConfigNull() {
        final AiCommonConfig config = new AiCommonConfig();
        config.setMaxTokens(null);

        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(BASE_BODY, false, config);
        assertNotNull(req);
    }

    @Test
    void testAllFallbackFieldsAppliedWhenClientMissingAll() {
        final AiCommonConfig config = new AiCommonConfig();
        config.setModel("admin-model");
        config.setTemperature(0.3);
        config.setMaxTokens(1024);

        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(BASE_BODY, true, config);
        assertEquals("admin-model", req.model().asString());
        assertEquals(0.3, req.temperature().orElseThrow(), 0.001);
        assertEquals(1024, req.maxTokens().orElseThrow().intValue());
        assertEquals(Boolean.TRUE, req._additionalProperties().get("stream").asBoolean().orElseThrow());
    }

    @Test
    void testAllFallbackFieldsOverrideClient() {
        final String body = "{\"model\":\"client-model\",\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}],"
                + "\"temperature\":0.1,\"max_tokens\":50}";
        final AiCommonConfig config = new AiCommonConfig();
        config.setModel("fallback-model");
        config.setTemperature(0.9);
        config.setMaxTokens(9999);

        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(body, false, config);
        assertEquals("fallback-model", req.model().asString());
        assertEquals(0.9, req.temperature().orElseThrow(), 0.001);
        assertEquals(9999, req.maxTokens().orElseThrow().intValue());
    }

    @Test
    void testPartialFallbackOverrideWithPartialClient() {
        final String body = "{\"model\":\"client-model\",\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}],\"temperature\":0.1}";
        final AiCommonConfig config = new AiCommonConfig();
        config.setModel("fallback-model");
        config.setTemperature(0.9);
        config.setMaxTokens(2048);

        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(body, false, config);
        assertEquals("fallback-model", req.model().asString());
        assertEquals(0.9, req.temperature().orElseThrow(), 0.001);
        assertEquals(2048, req.maxTokens().orElseThrow().intValue());
    }

    @Test
    void testMalformedJsonThrows() {
        assertThrows(ShenyuException.class,
                () -> OpenAiProtocolAdapter.toChatCompletionRequest("not valid json{{{", false));
    }

    @Test
    void testMaxCompletionTokensNonNumberThrows() {
        final String body = "{\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}],\"max_completion_tokens\":\"abc\"}";
        assertThrows(ShenyuException.class,
                () -> OpenAiProtocolAdapter.toChatCompletionRequest(body, false));
    }

    @Test
    void testResolveStreamMalformedJsonFallsBack() {
        assertFalse(OpenAiProtocolAdapter.resolveStream("not json{{{", false));
        assertTrue(OpenAiProtocolAdapter.resolveStream("not json{{{", true));
    }

    @Test
    void testAnnotationsRoundTrip() throws Exception {
        final com.fasterxml.jackson.databind.ObjectMapper mapper = ObjectMappers.jsonMapper();
        final String body = "{\"messages\":["
                + "{\"role\":\"user\",\"content\":\"hello\"},"
                + "{\"role\":\"assistant\",\"content\":\"see link\","
                + "\"annotations\":[{\"type\":\"url_citation\","
                + "\"url_citation\":{\"url\":\"https://example.com\",\"title\":\"Example\",\"start_index\":0,\"end_index\":8}}]}"
                + "]}";
        final ChatCompletionCreateParams.Body req = OpenAiProtocolAdapter.toChatCompletionRequest(body, false);
        assertNotNull(req);

        final String serialized = mapper.writeValueAsString(req);
        final com.fasterxml.jackson.databind.JsonNode root = mapper.readTree(serialized);
        final com.fasterxml.jackson.databind.JsonNode assistantMsg = root.get("messages").get(1);
        assertTrue(assistantMsg.has("annotations"));
        final com.fasterxml.jackson.databind.JsonNode annotations = assistantMsg.get("annotations");
        assertEquals(1, annotations.size());
        assertEquals("url_citation", annotations.get(0).get("type").asText());
        assertEquals("https://example.com", annotations.get(0).get("url_citation").get("url").asText());
    }
}

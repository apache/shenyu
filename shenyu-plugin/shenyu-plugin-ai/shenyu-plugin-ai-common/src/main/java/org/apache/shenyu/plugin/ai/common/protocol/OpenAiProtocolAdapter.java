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

import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.node.ObjectNode;
import com.openai.core.ObjectMappers;
import com.openai.models.chat.completions.ChatCompletionCreateParams;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.Objects;

/**
 * Adapts between OpenAI Chat Completions wire format and internal representations.
 *
 * <p>The OpenAI SDK retains the stream flag and provider extensions as additional properties.
 */
public final class OpenAiProtocolAdapter {

    private static final Logger LOG = LoggerFactory.getLogger(OpenAiProtocolAdapter.class);

    private static final com.fasterxml.jackson.databind.ObjectMapper MAPPER = ObjectMappers.jsonMapper();

    /**
     * OpenAI API field name constants.
     */
    private static final String FIELD_MODEL = "model";

    private static final String FIELD_TEMPERATURE = "temperature";

    private static final String FIELD_STREAM = "stream";

    private static final String FIELD_MAX_COMPLETION_TOKENS = "max_completion_tokens";

    private static final String FIELD_MAX_TOKENS = "max_tokens";

    private OpenAiProtocolAdapter() {
    }

    /**
     * Resolve the stream flag: client request body takes priority,
     * falls back to the provided default value.
     *
     * @param requestBody    the raw JSON request body
     * @param fallbackStream the default stream value from admin config
     * @return true if streaming, false otherwise
     */
    public static boolean resolveStream(final String requestBody, final Boolean fallbackStream) {
        if (Objects.isNull(requestBody) || requestBody.isEmpty()) {
            return Boolean.TRUE.equals(fallbackStream);
        }
        final JsonNode root = parseStrict(requestBody);
        if (Objects.isNull(root)) {
            return Boolean.TRUE.equals(fallbackStream);
        }
        if (root.hasNonNull(FIELD_STREAM)) {
            return root.get(FIELD_STREAM).asBoolean();
        }
        return Boolean.TRUE.equals(fallbackStream);
    }

    /**
     * Parse the raw request directly so assistant annotations and provider extensions survive.
     *
     * @param requestBody the raw JSON request body in OpenAI Chat Completions format
     * @param stream whether this is a streaming request (sets the stream field)
     * @return the OpenAI request body
     */
    public static ChatCompletionCreateParams.Body toChatCompletionRequest(final String requestBody, final boolean stream) {
        return toChatCompletionRequest(requestBody, stream, null);
    }

    /**
     * Parse the request body and apply the configured overrides.
     * When fallbackConfig is provided, its non-null fields (model, temperature, maxTokens)
     * override the client request values, matching the original ChatModel-based fallback behavior
     * where the fallback ChatModel's config takes precedence.
     *
     * @param requestBody     the raw JSON request body in OpenAI Chat Completions format
     * @param stream          whether this is a streaming request
     * @param fallbackConfig  the fallback config whose non-null fields override client values
     * @return the OpenAI request body
     */
    public static ChatCompletionCreateParams.Body toChatCompletionRequest(final String requestBody,
            final boolean stream, final AiCommonConfig fallbackConfig) {
        if (Objects.isNull(requestBody) || requestBody.isEmpty()) {
            throw new ShenyuException("Request body must not be empty");
        }
        final JsonNode root = parseStrict(requestBody);
        if (Objects.isNull(root) || !root.isObject()) {
            throw new ShenyuException("Invalid request body: expected a JSON object");
        }
        final ObjectNode mutableRoot = (ObjectNode) root;

        applyOverrides(mutableRoot, fallbackConfig);
        mutableRoot.put(FIELD_STREAM, stream);

        try {
            ChatCompletionCreateParams.Body body = MAPPER.treeToValue(mutableRoot, ChatCompletionCreateParams.Body.class);
            if ((mutableRoot.hasNonNull(FIELD_MAX_COMPLETION_TOKENS) && body.maxCompletionTokens().isEmpty())
                    || (mutableRoot.hasNonNull(FIELD_MAX_TOKENS) && body.maxTokens().isEmpty())) {
                throw new IllegalArgumentException("Invalid token limit");
            }
            return body;
        } catch (Exception e) {
            LOG.error("[AiProxy] Failed to parse request body into an OpenAI request", e);
            throw new ShenyuException("Failed to parse request body into an OpenAI request", e);
        }
    }

    private static void applyOverrides(final ObjectNode mutableRoot, final AiCommonConfig fallbackConfig) {
        if (Objects.nonNull(fallbackConfig)) {
            if (Objects.nonNull(fallbackConfig.getModel()) && !fallbackConfig.getModel().isEmpty()) {
                mutableRoot.put(FIELD_MODEL, fallbackConfig.getModel());
            }
            if (Objects.nonNull(fallbackConfig.getTemperature())) {
                mutableRoot.put(FIELD_TEMPERATURE, fallbackConfig.getTemperature());
            }
            if (Objects.nonNull(fallbackConfig.getMaxTokens())) {
                mutableRoot.put(FIELD_MAX_TOKENS, fallbackConfig.getMaxTokens());
                mutableRoot.put(FIELD_MAX_COMPLETION_TOKENS, fallbackConfig.getMaxTokens());
            }
        }
    }

    private static JsonNode parseStrict(final String json) {
        try {
            return MAPPER.readTree(json);
        } catch (JsonProcessingException e) {
            return null;
        }
    }
}

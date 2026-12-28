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

package org.apache.shenyu.plugin.ai.proxy.enhanced.routing;

import com.fasterxml.jackson.databind.JsonNode;
import org.apache.shenyu.common.ai.AiPromptRequestFacts;
import org.apache.shenyu.common.dto.convert.rule.AiModelRoutingPolicy.Target;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiResponses;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProviderCapabilities;

import java.util.HashSet;
import java.util.Objects;
import java.util.Set;

/**
 * Protocol and model features required before a virtual alias can choose a real target.
 *
 * @param protocol client protocol
 * @param capabilities all features which must survive forwarding
 * @param compatibleModels exact models allowed by the selected prompt manifest, or null without a manifest
 */
public record AiModelRequirements(String protocol, Set<String> capabilities, Set<String> compatibleModels) {

    private static final String TEXT = "text";

    private static final String TEXT_INPUT = "TEXT_INPUT";

    private static final String TEXT_OUTPUT = "TEXT_OUTPUT";

    private static final String TOOL_CALLING = "TOOL_CALLING";

    private static final String CUSTOM_TOOLS = "CUSTOM_TOOLS";

    private static final String JSON_SCHEMA_FIELD = "json_schema";

    private static final String JSON_SCHEMA = "JSON_SCHEMA";

    private static final String PROPERTIES = "properties";

    private static final String ADDITIONAL_PROPERTIES = "additionalProperties";

    private static final String ITEMS = "items";

    private static final Set<String> SCHEMA_FIELDS = Set.of("type", PROPERTIES, "required", ADDITIONAL_PROPERTIES, ITEMS, "enum", "description", "title");

    private static final Set<String> SCHEMA_TYPES = Set.of("object", "array", "string", "integer", "number", "boolean", "null");

    private static final int MAX_SCHEMA_DEPTH = 16;

    private static final String TYPE = "type";

    private static final String CONTENT = "content";

    public AiModelRequirements {
        capabilities = Set.copyOf(capabilities);
        compatibleModels = Objects.isNull(compatibleModels) ? null : Set.copyOf(compatibleModels);
    }

    public AiModelRequirements(final String protocol, final Set<String> capabilities) {
        this(protocol, capabilities, null);
    }

    /**
     * Minimum capabilities for a text request when listing available models.
     *
     * @param protocol client protocol
     * @param stream selector streaming default
     * @return text input and output requirements
     */
    public static AiModelRequirements forText(final String protocol, final boolean stream) {
        return new AiModelRequirements(protocol, stream ? Set.of(TEXT_INPUT, TEXT_OUTPUT, "STREAMING") : Set.of(TEXT_INPUT, TEXT_OUTPUT));
    }

    /**
     * Intersect this call with the prompt release admitted for its tenant.
     *
     * @param prompt trusted upstream plugin facts, or null for an ordinary request
     * @return requirements constrained by the release's actual model names
     */
    public AiModelRequirements forPrompt(final AiPromptRequestFacts prompt) {
        return Objects.isNull(prompt) ? this : new AiModelRequirements(protocol, capabilities, prompt.compatibleModels());
    }

    /**
     * Inspect caller input before model and provider-specific overrides.
     *
     * @param protocol client protocol
     * @param body decoded request
     * @param effectiveStream streaming decision for the request
     * @return required capabilities
     */
    public static AiModelRequirements from(final String protocol, final JsonNode body, final boolean effectiveStream) {
        final Set<String> required = new HashSet<>();
        if (effectiveStream || body.path("stream").asBoolean()) {
            required.add("STREAMING");
        }
        AiProviderCapabilities.inspectPayloadFeatures(body, feature -> required.add(feature.name()));
        checkTools(body.path("tools"), required);
        checkOutput(body, required);
        if (OpenAiChat.NAME.equals(protocol)) {
            checkMessages(body.path("messages"), required);
            checkFormat(body.path("response_format"), required);
        } else if (OpenAiResponses.NAME.equals(protocol)) {
            checkInput(body.path("input"), required, true);
            checkFormat(body.path(TEXT).path("format"), required);
        } else {
            throw unsupported();
        }
        return new AiModelRequirements(protocol, required);
    }

    /**
     * Check the model's explicit declaration. Missing declarations do not grant a feature.
     *
     * @param target configured target
     * @return whether every requirement was declared
     */
    public boolean supportedBy(final Target target) {
        return target.protocols().contains(protocol) && target.capabilities().containsAll(capabilities)
                && (Objects.isNull(compatibleModels) || compatibleModels.contains(target.model()));
    }

    private static void checkTools(final JsonNode tools, final Set<String> required) {
        if (!tools.isMissingNode() && !tools.isArray()) {
            throw unsupported();
        }
        for (JsonNode tool : tools) {
            switch (tool.path(TYPE).asText()) {
                case "function" -> required.add(TOOL_CALLING);
                case "custom" -> required.add(CUSTOM_TOOLS);
                default -> throw unsupported();
            }
        }
    }

    private static void checkOutput(final JsonNode body, final Set<String> required) {
        final JsonNode modalities = body.path("modalities");
        if (modalities.isMissingNode()) {
            required.add(TEXT_OUTPUT);
            return;
        }
        if (!modalities.isArray() || modalities.isEmpty()) {
            throw unsupported();
        }
        for (JsonNode modality : modalities) {
            switch (modality.asText()) {
                case TEXT -> required.add(TEXT_OUTPUT);
                case "audio" -> required.add("AUDIO_OUTPUT");
                default -> throw unsupported();
            }
        }
    }

    private static void checkMessages(final JsonNode messages, final Set<String> required) {
        for (JsonNode message : messages) {
            if ("tool".equals(message.path("role").asText()) || message.has("tool_calls") || message.has("function_call")) {
                required.add(TOOL_CALLING);
            }
            if (message.hasNonNull("audio")) {
                required.add("AUDIO_INPUT");
            }
            checkInput(message.path(CONTENT), required, false);
        }
    }

    private static void checkInput(final JsonNode input, final Set<String> required, final boolean acceptMessages) {
        if (input.isTextual()) {
            required.add(TEXT_INPUT);
        } else if (input.isArray()) {
            input.forEach(item -> {
                if (acceptMessages && item.has("role") && item.has(CONTENT)) {
                    checkInput(item.path(CONTENT), required, false);
                } else {
                    checkPart(item, required);
                }
            });
        } else if (!input.isMissingNode() && !input.isNull()) {
            throw unsupported();
        }
    }

    private static void checkPart(final JsonNode item, final Set<String> required) {
        final String type = item.path(TYPE).asText();
        switch (type) {
            case TEXT, "input_text", "output_text", "refusal" -> required.add(TEXT_INPUT);
            case "image_url", "input_image" -> required.add("IMAGE_INPUT");
            case "input_audio" -> required.add("AUDIO_INPUT");
            case "function_call", "function_call_output" -> required.add(TOOL_CALLING);
            case "custom_tool_call", "custom_tool_call_output" -> required.addAll(Set.of(TOOL_CALLING, CUSTOM_TOOLS));
            default -> throw unsupported();
        }
    }

    private static void checkFormat(final JsonNode format, final Set<String> required) {
        if (format.isMissingNode() || format.isNull()) {
            return;
        }
        switch (format.path(TYPE).asText()) {
            case TEXT -> required.add(TEXT_OUTPUT);
            case "json_object" -> required.add("JSON_MODE");
            case JSON_SCHEMA_FIELD -> {
                final JsonNode schema = format.has(JSON_SCHEMA_FIELD) ? format.path(JSON_SCHEMA_FIELD).path("schema") : format.path("schema");
                checkSchema(schema, 0);
                required.add(JSON_SCHEMA);
            }
            default -> throw unsupported();
        }
    }

    private static void checkSchema(final JsonNode schema, final int depth) {
        if (depth > MAX_SCHEMA_DEPTH || !schema.isObject() || !SCHEMA_TYPES.contains(schema.path(TYPE).asText())) {
            throw unsupported();
        }
        schema.fieldNames().forEachRemaining(name -> {
            if (!SCHEMA_FIELDS.contains(name)) {
                throw unsupported();
            }
        });
        if (schema.has(ADDITIONAL_PROPERTIES) && !schema.path(ADDITIONAL_PROPERTIES).isBoolean()) {
            throw unsupported();
        }
        if (schema.has(PROPERTIES)) {
            final JsonNode properties = schema.path(PROPERTIES);
            if (!properties.isObject()) {
                throw unsupported();
            }
            properties.elements().forEachRemaining(property -> checkSchema(property, depth + 1));
        }
        if (schema.has(ITEMS)) {
            checkSchema(schema.path(ITEMS), depth + 1);
        }
    }

    private static AiProxyException unsupported() {
        return new AiProxyException(AiProxyException.Kind.REQUEST, "Unsupported model routing request feature", null);
    }
}

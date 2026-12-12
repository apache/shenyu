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

package org.apache.shenyu.plugin.ai.proxy.enhanced.provider;

import com.fasterxml.jackson.databind.JsonNode;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.ShenyuAiRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.OpenAiChat;

import java.util.EnumSet;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.function.Consumer;

/**
 * Declared provider capabilities and behavior for each native protocol.
 *
 * @param protocolBindings behavior for each protocol accepted natively by the provider
 * @param operations supported AI operations
 * @param features supported request features
 * @param replaySafety explicitly declared replay-safe operations
 */
public record AiProviderCapabilities(Map<String, AiProviderProtocolBinding> protocolBindings,
                                     Set<ShenyuAiRequest.Operation> operations,
                                     Set<Feature> features, Set<ReplaySafety> replaySafety) {

    /**
     * Compatibility constructor for capability declarations that do not claim replay safety.
     *
     * @param protocolBindings supported protocol bindings
     * @param operations supported operations
     * @param features supported features
     */
    public AiProviderCapabilities(final Map<String, AiProviderProtocolBinding> protocolBindings,
                                  final Set<ShenyuAiRequest.Operation> operations,
                                  final Set<Feature> features) {
        this(protocolBindings, operations, features, Set.of());
    }

    /**
     * Copy declarations so request handling never mutates provider configuration.
     */
    public AiProviderCapabilities {
        Objects.requireNonNull(protocolBindings, "AI provider protocol bindings are required");
        protocolBindings.forEach((protocol, binding) -> {
            if (Objects.isNull(protocol) || protocol.isBlank()) {
                throw new IllegalArgumentException("AI provider protocol names must not be empty");
            }
            if (Objects.isNull(binding)) {
                throw new IllegalArgumentException("AI provider protocol binding must not be null: " + protocol);
            }
        });
        protocolBindings = Map.copyOf(protocolBindings);
        operations = Set.copyOf(operations);
        features = Set.copyOf(features);
        replaySafety = Set.copyOf(replaySafety);
    }

    /**
     * Get protocols accepted natively by this provider.
     *
     * @return native protocol identifiers
     */
    public Set<String> protocols() {
        return protocolBindings.keySet();
    }

    /**
     * Get provider behavior for one native target protocol.
     *
     * @param protocol target protocol
     * @return provider protocol binding
     */
    public AiProviderProtocolBinding protocolBinding(final String protocol) {
        AiProviderProtocolBinding binding = protocolBindings.get(protocol);
        if (Objects.isNull(binding)) {
            throw new IllegalArgumentException("Unsupported AI provider protocol: " + protocol);
        }
        return binding;
    }

    /**
     * Replace native protocol bindings while retaining operation and feature declarations.
     *
     * @param bindings native protocol bindings
     * @return updated capabilities
     */
    public AiProviderCapabilities withProtocolBindings(final Map<String, AiProviderProtocolBinding> bindings) {
        return new AiProviderCapabilities(bindings, operations, features, replaySafety);
    }

    /**
     * General OpenAI Chat upstream capabilities.
     *
     * @return general capabilities
     */
    public static AiProviderCapabilities chat() {
        return new AiProviderCapabilities(Map.of(OpenAiChat.NAME,
                new AiProviderProtocolBinding("/v1/chat/completions", AiProviderRequestTransformer.identity())),
                EnumSet.of(ShenyuAiRequest.Operation.CHAT_COMPLETION),
                EnumSet.of(Feature.STREAMING, Feature.TOOL_CALLING, Feature.CUSTOM_TOOLS, Feature.JSON_MODE,
                        Feature.JSON_SCHEMA, Feature.STREAM_USAGE, Feature.AUDIO_OUTPUT),
                EnumSet.of(ReplaySafety.SAFE));
    }

    /**
     * Validate the decoded request and effective gateway streaming setting.
     *
     * @param request decoded request
     * @param stream effective streaming setting
     */
    public void validate(final ShenyuAiRequest request, final boolean stream) {
        if (!protocolBindings.containsKey(request.getProtocol())) {
            reject("protocol " + request.getProtocol());
        }
        if (Objects.isNull(request.getOperation()) || !operations.contains(request.getOperation())) {
            reject("operation " + request.getOperation());
        }
        if (stream) {
            require(Feature.STREAMING);
        }
    }

    /**
     * Validate features in the final Chat payload, after conversion and defaults.
     *
     * @param payload final provider payload
     */
    public void validatePayload(final JsonNode payload) {
        inspectPayloadFeatures(payload, this::require);
    }

    /**
     * Identify features shared by model routing and final provider validation.
     *
     * @param payload effective request payload
     * @param required consumer of requested features
     */
    public static void inspectPayloadFeatures(final JsonNode payload, final Consumer<Feature> required) {
        if (nonempty(payload.get("tools")) || nonempty(payload.get("functions"))) {
            required.accept(Feature.TOOL_CALLING);
        }
        inspectToolChoice(payload, required);
        inspectCustomTools(payload.path("tools"), required);
        String format = payload.path("response_format").path("type").asText();
        if ("json_object".equals(format)) {
            required.accept(Feature.JSON_MODE);
        } else if ("json_schema".equals(format)) {
            required.accept(Feature.JSON_SCHEMA);
        }
        if (payload.path("stream_options").path("include_usage").asBoolean()) {
            required.accept(Feature.STREAM_USAGE);
        }
        if (requestsAudioOutput(payload.path("modalities"))) {
            required.accept(Feature.AUDIO_OUTPUT);
        }
    }

    private static boolean requestsAudioOutput(final JsonNode modalities) {
        if (modalities.isArray()) {
            for (JsonNode modality : modalities) {
                if ("audio".equals(modality.asText())) {
                    return true;
                }
            }
        }
        return false;
    }

    private static void inspectToolChoice(final JsonNode payload, final Consumer<Feature> required) {
        for (String field : new String[] {"tool_choice", "function_call"}) {
            JsonNode choice = payload.get(field);
            if (Objects.nonNull(choice) && !choice.isNull() && !(choice.isTextual() && "none".equals(choice.asText()))) {
                required.accept(Feature.TOOL_CALLING);
            }
        }
    }

    private static void inspectCustomTools(final JsonNode tools, final Consumer<Feature> required) {
        if (tools.isArray()) {
            for (JsonNode tool : tools) {
                if ("custom".equals(tool.path("type").asText())) {
                    required.accept(Feature.CUSTOM_TOOLS);
                }
            }
        }
    }

    /**
     * Check an explicit operation replay-safety declaration.
     *
     * @param operation requested AI operation
     * @return whether the provider declared the operation replay-safe
     */
    public boolean isReplaySafe(final ShenyuAiRequest.Operation operation) {
        return operations.contains(operation) && replaySafety.contains(ReplaySafety.SAFE);
    }

    private static boolean nonempty(final JsonNode node) {
        return Objects.nonNull(node) && !node.isNull() && !node.isEmpty();
    }

    private void require(final Feature feature) {
        if (!features.contains(feature)) {
            reject("feature " + feature);
        }
    }

    private void reject(final String capability) {
        throw new AiProxyException(AiProxyException.Kind.REQUEST, "AI provider does not support " + capability, null);
    }

    /**
     * Features checked when ShenYu constructs the final upstream request.
     */
    public enum Feature {
        STREAMING, TOOL_CALLING, CUSTOM_TOOLS, JSON_MODE, JSON_SCHEMA, STREAM_USAGE, AUDIO_OUTPUT
    }

    /**
     * Explicit replay-safety declarations. The gateway never infers application
     * idempotency from a tool-bearing payload.
     */
    public enum ReplaySafety {
        SAFE
    }
}

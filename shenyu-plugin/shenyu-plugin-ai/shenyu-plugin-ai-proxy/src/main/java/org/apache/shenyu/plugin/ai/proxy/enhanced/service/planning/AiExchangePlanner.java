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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning;


import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ObjectNode;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.ai.AiPromptRequestFacts;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiModelTargetCredentials;
import org.apache.shenyu.plugin.ai.proxy.enhanced.conversion.AiResponseAdapter;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.PreparedAiRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.ShenyuAiRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProtocolRequestOverrides;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocol;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProviderCapabilities;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProvider;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiProtocolRoute;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiProtocolRouteResolver;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiModelRequirements;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiRoutedCall;
import org.apache.shenyu.plugin.ai.proxy.enhanced.routing.AiVirtualModelPool;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyConfigValidator;

import java.util.Objects;

/**
 * Plans an AI upstream exchange from the client request and resolved configuration.
 */
public final class AiExchangePlanner {

    private static final ObjectMapper OBJECT_MAPPER =
            new ObjectMapper().enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS);

    private static final ObjectMapper ROUTING_MAPPER = OBJECT_MAPPER.copy().enable(JsonParser.Feature.STRICT_DUPLICATE_DETECTION);

    private static final String MODEL = "model";

    private static final String FALLBACK_CONFIG = "fallbackConfig";

    private final AiProxyProtocolFactory protocolFactory;

    private final AiProxyProviderFactory providerFactory;

    private final AiProtocolRouteResolver routeResolver;

    public AiExchangePlanner(final AiProxyProtocolFactory protocolFactory,
                      final AiProxyProviderFactory providerFactory,
                      final AiProtocolRouteResolver routeResolver) {
        this.protocolFactory = Objects.requireNonNull(protocolFactory, "protocolFactory must not be null");
        this.providerFactory = Objects.requireNonNull(providerFactory, "providerFactory must not be null");
        this.routeResolver = Objects.requireNonNull(routeResolver, "routeResolver must not be null");
    }

    /**
     * Apply the common access checks before listing or invoking a virtual model.
     * @param config resolved selector settings
     * @param identity trusted subscription context
     * @param prompt optional prompt constraints
     */
    public static void validateRouting(final AiCommonConfig config, final AgentRequestContext identity, final AiPromptRequestFacts prompt) {
        if (Objects.isNull(identity) || StringUtils.isBlank(identity.getTenant()) || StringUtils.isBlank(identity.getSubject())) {
            throw new AiProxyException(AiProxyException.Kind.ACCESS_DENIED, "AI model access denied", null);
        }
        if (Objects.nonNull(prompt) && !prompt.tenant().equals(identity.getTenant())) {
            throw new AiProxyException(AiProxyException.Kind.ACCESS_DENIED, "AI model access denied", null);
        }
        if (Objects.nonNull(config.getRequestBodyOverrides()) && !config.getRequestBodyOverrides().isEmpty()) {
            throw new AiProxyException(AiProxyException.Kind.ROUTE_UNAVAILABLE, "Routed models cannot apply arbitrary request-body overrides", null);
        }
    }

    /**
     * Resolve the logical model from the effective client payload before provider model overrides.
     * @param body bounded client JSON
     * @param config current selector generation settings
     * @param snapshot verified routing policy
     * @param identity trusted subscription context
     * @param prompt registry model restrictions, or null
     * @return subscription-owned selection
     */
    public AiRoutedCall route(final String body, final AiCommonConfig config, final AiModelTargetCredentials snapshot,
                              final AgentRequestContext identity, final AiPromptRequestFacts prompt) {
        validateRouting(config, identity, prompt);
        ObjectNode payload = parseRequestPayload(body, null, ROUTING_MAPPER);
        if (payload.has(FALLBACK_CONFIG) || !payload.path(MODEL).isTextual()) {
            throw new AiProxyException(AiProxyException.Kind.REQUEST, "Invalid virtual-model request", null);
        }
        AiProxyProtocol clientProtocol = resolveClientProtocol(config);
        validateClientProtocol(clientProtocol, payload);
        String alias = payload.get(MODEL).textValue();
        boolean stream = payload.path("stream").asBoolean(Boolean.TRUE.equals(config.getStream()));
        AiModelRequirements requirements = AiModelRequirements.from(clientProtocol.name(), payload, stream).forPrompt(prompt);
        AiVirtualModelPool.Route route = snapshot.pool().route(identity.getTenant(), alias, requirements);
        AiCommonConfig defaults = new AiCommonConfig(config);
        defaults.setProtocol(clientProtocol.name());
        return new AiRoutedCall(snapshot, route, defaults, this, new AiRoutedCall.Identity(identity.getTenant(), alias));
    }

    public AiPreparedExchange prepare(final String requestBody, final AiCommonConfig config) {
        return prepare(requestBody, requestPayload(requestBody, null), config);
    }

    public AiPreparedExchange prepare(final String requestBody, final ObjectNode parsedPayload, final AiCommonConfig config) {
        ObjectNode payload = parsedPayload.deepCopy();
        String upstreamBody = removeFallbackConfig(payload, requestBody);
        AiProxyProtocol clientProtocol = resolveClientProtocol(config);
        validateClientProtocol(clientProtocol, payload);
        ShenyuAiRequest original = clientProtocol.decodeRequest(upstreamBody, payload);
        final String requestedModel = original.getModel();
        ShenyuAiRequest clientRequest = applyModelOverride(original, clientProtocol, config);
        AiProxyProvider provider = resolveProvider(config);
        boolean stream = resolveStreamingMode(clientRequest, config);
        AiProtocolRoute route = resolveUpstreamRoute(clientRequest, provider, stream);
        ShenyuAiRequest providerRequest = route.conversion().request();
        validateProviderRequest(provider, providerRequest, stream);
        validateConfig(config);
        AiProxyProtocol targetProtocol = protocolFactory.getProtocol(route.targetProtocol());
        prepareOutgoingPayload(providerRequest, targetProtocol, provider, config, stream);
        return createPreparedExchange(
                providerRequest, provider, clientProtocol, targetProtocol, route, config, stream, requestedModel);
    }

    public ObjectNode requestPayload(final String requestBody, final JsonNode parsedPayload) {
        return parseRequestPayload(requestBody, parsedPayload, OBJECT_MAPPER);
    }

    private ObjectNode parseRequestPayload(final String requestBody, final JsonNode parsedPayload, final ObjectMapper mapper) {
        if (Objects.isNull(requestBody) || requestBody.isBlank()) {
            throw new AiProxyException(AiProxyException.Kind.REQUEST, "AI request body must not be empty", null);
        }
        final JsonNode root;
        try {
            root = Objects.nonNull(parsedPayload) ? parsedPayload.deepCopy() : mapper.readTree(requestBody);
        } catch (JsonProcessingException error) {
            throw new AiProxyException(AiProxyException.Kind.REQUEST, "AI request body must be valid JSON", error);
        }
        if (!root.isObject()) {
            throw new AiProxyException(AiProxyException.Kind.REQUEST, "AI request body must be a JSON object", null);
        }
        return (ObjectNode) root;
    }

    private String removeFallbackConfig(final ObjectNode payload, final String requestBody) {
        if (payload.has(FALLBACK_CONFIG)) {
            payload.remove(FALLBACK_CONFIG);
            return payload.toString();
        }
        return requestBody;
    }

    private AiProxyProtocol resolveClientProtocol(final AiCommonConfig config) {
        if (Objects.isNull(config.getProtocol()) || config.getProtocol().isBlank()) {
            throw new AiProxyException(AiProxyException.Kind.REQUEST,
                    "AI protocol must be resolved before the request reaches the engine", null);
        }
        return protocolFactory.getProtocol(config.getProtocol());
    }

    private void validateClientProtocol(final AiProxyProtocol protocol, final ObjectNode payload) {
        if (!protocol.matches(payload)) {
            throw new AiProxyException(AiProxyException.Kind.REQUEST,
                    "Request body does not match AI protocol: " + protocol.name(), null);
        }
    }

    private AiProxyProvider resolveProvider(final AiCommonConfig config) {
        return providerFactory.getProvider(providerName(config));
    }

    private boolean resolveStreamingMode(final ShenyuAiRequest request, final AiCommonConfig config) {
        return request.hasStream() ? request.isStream() : Boolean.TRUE.equals(config.getStream());
    }

    private AiProtocolRoute resolveUpstreamRoute(final ShenyuAiRequest request, final AiProxyProvider provider,
                                                 final boolean stream) {
        return routeResolver.resolve(request, provider.capabilities().protocols(), stream);
    }

    private void validateProviderRequest(final AiProxyProvider provider, final ShenyuAiRequest providerRequest,
                                         final boolean stream) {
        if (!provider.supports(providerRequest.getProtocol())) {
            throw new ShenyuException("Unsupported AI upstream protocol/provider combination: "
                    + providerRequest.getProtocol() + " -> " + provider.name());
        }
        provider.capabilities().validate(providerRequest, stream);
    }

    private void validateConfig(final AiCommonConfig config) {
        try {
            AiProxyConfigValidator.validate(config);
        } catch (IllegalArgumentException error) {
            throw new AiProxyException(AiProxyException.Kind.PROVIDER, "Invalid AI provider configuration", error);
        }
    }

    private void prepareOutgoingPayload(final ShenyuAiRequest providerRequest,
                                        final AiProxyProtocol targetProtocol,
                                        final AiProxyProvider provider,
                                        final AiCommonConfig config,
                                        final boolean stream) {
        AiProtocolRequestOverrides requestOverrides = new AiProtocolRequestOverrides(
                config.getTemperature(), config.getMaxTokens(), provider.capabilities().features().contains(
                        AiProviderCapabilities.Feature.STREAM_USAGE));
        ObjectNode originalPayload = providerRequest.getRawPayload();
        ObjectNode payloadToPrepare = originalPayload.deepCopy();
        if (!providerRequest.hasStream() && Objects.nonNull(config.getStream())) {
            payloadToPrepare.put("stream", stream);
        }
        ObjectNode outgoingPayload = Objects.requireNonNull(
                targetProtocol.prepareOutgoingRequest(payloadToPrepare, requestOverrides),
                "AI protocol prepared payload is required");
        if (!originalPayload.equals(outgoingPayload)) {
            providerRequest.setRawPayload(outgoingPayload);
            providerRequest.setRawBody(outgoingPayload.toString());
        }
        providerRequest.setStream(stream);
    }

    private AiPreparedExchange createPreparedExchange(final ShenyuAiRequest providerRequest,
                                                       final AiProxyProvider provider,
                                                       final AiProxyProtocol clientProtocol,
                                                       final AiProxyProtocol targetProtocol,
                                                       final AiProtocolRoute route,
                                                       final AiCommonConfig config,
                                                       final boolean stream, final String requestedModel) {
        try {
            PreparedAiRequest preparedRequest = provider.prepareRequest(providerRequest, config);
            AiResponseAdapter clientResponseAdapter = response -> clientProtocol.encodeResponse(
                    route.conversion().responseAdapter().adapt(
                            preparedRequest.responseAdapter().adapt(response)), stream);
            boolean providerDeclaredReplaySafe = provider.capabilities()
                    .isReplaySafe(providerRequest.getOperation());
            return new AiPreparedExchange(preparedRequest.request(), clientResponseAdapter,
                    targetProtocol.responseInspector(),
                    route.clientProtocol(), route.targetProtocol(), stream,
                    conservativeReplaySafe(providerRequest), providerRequest.getOperation(),
                    providerDeclaredReplaySafe, provider.name(), requestedModel, selectedModel(preparedRequest.request()),
                    clientProtocol.isExactResponseCacheCompatible()
                            && targetProtocol.isExactResponseCacheCompatible()
                            && provider.isExactResponseCacheCompatible(route.targetProtocol()),
                    config.getModel());
        } catch (IllegalArgumentException error) {
            throw new AiProxyException(AiProxyException.Kind.PROVIDER, "Invalid AI provider configuration", error);
        }
    }

    private String selectedModel(final AiUpstreamRequest request) {
        try {
            JsonNode payload = OBJECT_MAPPER.readTree(request.getBody());
            JsonNode model = Objects.isNull(payload) ? null : payload.get(MODEL);
            return Objects.nonNull(model) && model.isTextual() ? model.textValue() : null;
        } catch (Exception ignored) {
            // A custom Provider may use a non-JSON body, so no model is inferred.
            return null;
        }
    }

    private boolean conservativeReplaySafe(final ShenyuAiRequest request) {
        return request.getRawPayload().path("tools").isEmpty()
                && request.getRawPayload().path("functions").isEmpty()
                && !"required".equalsIgnoreCase(request.getRawPayload().path("tool_choice").asText())
                && !"auto".equalsIgnoreCase(request.getRawPayload().path("tool_choice").asText())
                && !"required".equalsIgnoreCase(request.getRawPayload().path("function_call").asText())
                && !"auto".equalsIgnoreCase(request.getRawPayload().path("function_call").asText());
    }

    public boolean providerDeclaredReplaySafe(final AiCommonConfig config,
                                       final ShenyuAiRequest.Operation operation) {
        return providerFactory.getProvider(providerName(config))
                .capabilities()
                .isReplaySafe(operation);
    }

    private ShenyuAiRequest applyModelOverride(final ShenyuAiRequest request,
                                               final AiProxyProtocol protocol,
                                               final AiCommonConfig config) {
        String configuredModel = config.getModel();
        if (Objects.isNull(configuredModel) || configuredModel.isBlank()
                || configuredModel.equals(request.getModel())) {
            return request;
        }
        ObjectNode effectivePayload = request.getRawPayload().deepCopy();
        effectivePayload.put(MODEL, configuredModel);
        return protocol.decodeRequest(effectivePayload.toString(), effectivePayload);
    }

    private String providerName(final AiCommonConfig config) {
        return Objects.isNull(config.getProvider()) || config.getProvider().isBlank()
                ? "openai" : config.getProvider();
    }
}

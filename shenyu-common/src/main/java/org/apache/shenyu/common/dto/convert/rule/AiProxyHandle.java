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

package org.apache.shenyu.common.dto.convert.rule;

import com.google.gson.JsonParseException;
import org.apache.shenyu.common.enums.AiModelProviderEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.UriUtils;

import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.Objects;
import java.util.regex.Pattern;

/**
 * this is Ai Proxy plugin handle.
 */
public class AiProxyHandle {

    private static final Pattern PATH_PREFIX = Pattern.compile("(?:/(?!\\.{1,2}(?:/|$))[a-zA-Z0-9._~-]++)++");

    private String mode;

    private String stripPrefix;

    private transient String selectorSource;

    /**
     * provider.
     */
    private String provider;

    /**
     * base url.
     */
    private String baseUrl;

    /**
     * api key.
     */
    private String apiKey;

    /**
     * Enable the OpenAI-compatible model discovery endpoint for routed selectors.
     */
    private boolean modelDiscoveryEnabled;

    private AiModelRoutingPolicy modelRouting;

    private String credentialRef;

    private String credentialVersion;

    /**
     * model.
     */
    private String model;

    /**
     * temperature.
     */
    private Double temperature = 0.8;

    /**
     * max tokens.
     */
    private Integer maxTokens;

    /**
     * stream.
     */
    private Boolean stream = false;

    /**
     * fallback config.
     */
    private FallbackConfig fallbackConfig;

    /**
     * Explicit opt-in for request-selected, administrator-managed fallback targets.
     */
    private Boolean dynamicFallbackEnabled = false;

    /**
     * Selector-local targets that requests may select by name.
     */
    private Map<String, FallbackConfig> fallbackTargets = Collections.emptyMap();

    /**
     * AI protocol identifier. The canonical identifiers live in
     * {@code org.apache.shenyu.plugin.ai.protocol.AiProtocols} (module {@code shenyu-plugin-ai-protocol});
     * the default literal is kept here to avoid the reverse dependency.
     */
    private String protocol = "openai-chat";

    private Map<String, Map<String, Object>> requestBodyOverrides;

    private Boolean requestBodyForceOverride;

    /**
     * Opt-in structured output policy (issue #8257); absent or schema-less means
     * fully disabled and responses pass through byte for byte.
     */
    private AiStructuredOutputConfig structuredOutput;

    /**
     * Opt-in evaluation sample export for this selector (issue #8256); absent means
     * the route produces no samples and holds no state.
     */
    private AiEvaluationRouteConfig evaluation;

    // flat fallback fields (to fit dashboard flat handle capability)
    private String fallbackEnabled;

    private String fallbackProvider;

    private String fallbackBaseUrl;

    private String fallbackApiKey;

    private String fallbackModel;

    private Double fallbackTemperature;

    private Integer fallbackMaxTokens;

    /**
     * Enable proxy key authentication using X-API-KEY by default.
     */
    private String proxyEnabled;

    private boolean proxyBearerEnabled;

    /**
     * Read and validate an AI Proxy selector handle without including secrets in parse failures.
     *
     * @param source serialized selector handle
     * @return validated handle bound to this exact selector update
     */
    public static AiProxyHandle fromSelectorHandle(final String source) {
        final AiProxyHandle handle;
        try {
            handle = GsonUtils.getInstance().fromJson(source, AiProxyHandle.class);
        } catch (JsonParseException | NumberFormatException e) {
            throw new IllegalArgumentException("selector.invalidHandle");
        }
        if (Objects.isNull(handle)) {
            throw new IllegalArgumentException("selector.invalidHandle");
        }
        handle.validateMode();
        if (handle.modelDiscoveryEnabled && Objects.isNull(handle.modelRouting)) {
            throw new IllegalArgumentException("modelDiscoveryEnabled.requiresModelRouting");
        }
        handle.selectorSource = source;
        return handle;
    }

    /**
     * Whether this cached handle belongs to the selector version matched for this request.
     *
     * @param source serialized handle of the matched selector
     * @return true if the cached handle has the same source
     */
    public boolean matchesSelectorHandle(final String source) {
        return Objects.equals(selectorSource, source);
    }

    /**
     * Check the opt-in and fields used to route caller credentials.
     */
    public void validateMode() {
        if (proxyBearerEnabled && (isPassthrough() || !Boolean.parseBoolean(proxyEnabled))) {
            throw new IllegalArgumentException("proxyBearerEnabled.requiresConvertedProxy");
        }
        if (Objects.isNull(mode) || "converted".equals(mode)) {
            if (hasProxyKeyIdentities() && !Boolean.parseBoolean(proxyEnabled)) {
                throw new IllegalArgumentException("proxyKeyIdentities.requiresConvertedProxy");
            }
            return;
        }
        if (!isPassthrough()) {
            throw new IllegalArgumentException("mode.unsupported");
        }
        if (Objects.nonNull(modelRouting)) {
            throw new IllegalArgumentException("mode.passthroughModelRouting");
        }
        if (Objects.nonNull(credentialRef) || Objects.nonNull(credentialVersion)) {
            throw new IllegalArgumentException("mode.passthroughManagedCredential");
        }
        UriUtils.parseHttpEndpoint(baseUrl);
        if (Objects.nonNull(stripPrefix) && !stripPrefix.isEmpty() && !PATH_PREFIX.matcher(stripPrefix).matches()) {
            throw new IllegalArgumentException("stripPrefix.invalidPath");
        }
    }

    /**
     * Check the explicit vendor-native opt-in.
     *
     * @return whether this selector forwards native requests
     */
    public boolean isPassthrough() {
        return "passthrough".equals(mode);
    }

    /**
     * Get the configured request mode.
     *
     * @return selector mode, or null for legacy conversion
     */
    public String getMode() {
        return mode;
    }

    /**
     * Set the selector request mode.
     *
     * @param mode request mode
     */
    public void setMode(final String mode) {
        this.mode = mode;
    }

    /**
     * Get the literal gateway prefix removed from the raw request path.
     *
     * @return optional path prefix
     */
    public String getStripPrefix() {
        return stripPrefix;
    }

    /**
     * Set the literal gateway prefix removed from the raw request path.
     *
     * @param stripPrefix optional path prefix
     */
    public void setStripPrefix(final String stripPrefix) {
        this.stripPrefix = stripPrefix;
    }

    /**
     * new default instance.
     *
     * @return AiProxyHandle
     */
    public static AiProxyHandle newDefaultInstance() {
        AiProxyHandle aiProxyHandle = new AiProxyHandle();
        aiProxyHandle.setProvider(AiModelProviderEnum.OPEN_AI.getName());
        aiProxyHandle.setBaseUrl("https://api.openai.com");
        aiProxyHandle.setApiKey("your-api-key");
        aiProxyHandle.setModel("gpt-4o-mini");
        aiProxyHandle.setTemperature(0.8);
        aiProxyHandle.setStream(false);
        aiProxyHandle.setFallbackConfig(new FallbackConfig());
        return aiProxyHandle;
    }

    /**
     * Whether this selector exposes its authorized virtual-model aliases.
     *
     * @return true when model discovery is enabled
     */
    public boolean isModelDiscoveryEnabled() {
        return modelDiscoveryEnabled;
    }

    /**
     * Enable the selector-local model discovery endpoint.
     *
     * @param modelDiscoveryEnabled whether to expose authorized model aliases
     */
    public void setModelDiscoveryEnabled(final boolean modelDiscoveryEnabled) {
        this.modelDiscoveryEnabled = modelDiscoveryEnabled;
    }

    /**
     * Get the optional selector-scoped model routing policy.
     * @return validated model routing policy
     */
    public AiModelRoutingPolicy getModelRouting() {
        return modelRouting;
    }

    /**
     * Check whether this routed selector binds authenticated proxy keys to identities.
     * @return true when at least one binding is configured
     */
    public boolean hasProxyKeyIdentities() {
        return Objects.nonNull(modelRouting) && !modelRouting.proxyKeyIdentities().isEmpty();
    }

    /**
     * Set the selector-scoped model routing policy.
     * @param modelRouting validated policy
     */
    public void setModelRouting(final AiModelRoutingPolicy modelRouting) {
        this.modelRouting = modelRouting;
    }

    /**
     * get provider.
     *
     * @return provider
     */
    public String getProvider() {
        return provider;
    }

    /**
     * set provider.
     *
     * @param provider provider
     */
    public void setProvider(final String provider) {
        this.provider = provider;
    }

    /**
     * get base url.
     *
     * @return base url
     */
    public String getBaseUrl() {
        return baseUrl;
    }

    /**
     * set base url.
     *
     * @param baseUrl base url
     */
    public void setBaseUrl(final String baseUrl) {
        this.baseUrl = baseUrl;
    }

    /**
     * get api key.
     *
     * @return api key
     */
    public String getApiKey() {
        return apiKey;
    }

    /**
     * set api key.
     *
     * @param apiKey api key
     */
    public void setApiKey(final String apiKey) {
        this.apiKey = apiKey;
    }

    /**
     * Get the optional gateway-mounted credential reference.
     * @return credential reference
     */
    public String getCredentialRef() {
        return credentialRef;
    }

    /**
     * Configure the gateway-mounted credential reference.
     * @param credentialRef credential reference
     */
    public void setCredentialRef(final String credentialRef) {
        this.credentialRef = credentialRef;
    }

    /**
     * Get the optional version selected by the trusted configuration.
     * @return credential version
     */
    public String getCredentialVersion() {
        return credentialVersion;
    }

    /**
     * Set the version of the referenced outbound credential.
     * @param credentialVersion immutable source version
     */
    public void setCredentialVersion(final String credentialVersion) {
        this.credentialVersion = credentialVersion;
    }

    /**
     * get model.
     *
     * @return model
     */
    public String getModel() {
        return model;
    }

    /**
     * set model.
     *
     * @param model model
     */
    public void setModel(final String model) {
        this.model = model;
    }

    /**
     * get temperature.
     *
     * @return temperature
     */
    public Double getTemperature() {
        return temperature;
    }

    /**
     * set temperature.
     *
     * @param temperature temperature
     */
    public void setTemperature(final Double temperature) {
        this.temperature = temperature;
    }

    /**
     * get max tokens.
     *
     * @return max tokens
     */
    public Integer getMaxTokens() {
        return maxTokens;
    }

    /**
     * set max tokens.
     *
     * @param maxTokens max tokens
     */
    public void setMaxTokens(final Integer maxTokens) {
        this.maxTokens = maxTokens;
    }

    /**
     * get stream.
     *
     * @return stream
     */
    public Boolean getStream() {
        return stream;
    }

    /**
     * set stream.
     *
     * @param stream stream
     */
    public void setStream(final Boolean stream) {
        this.stream = stream;
    }

    /**
     * get fallback config.
     *
     * @return fallback config
     */
    public FallbackConfig getFallbackConfig() {
        return fallbackConfig;
    }

    /**
     * set fallback config.
     *
     * @param fallbackConfig fallback config
     */
    public void setFallbackConfig(final FallbackConfig fallbackConfig) {
        this.fallbackConfig = fallbackConfig;
    }

    /**
     * Get AI protocol identifier.
     *
     * @return AI protocol identifier
     */
    public String getProtocol() {
        return protocol;
    }

    /**
     * Set AI protocol identifier.
     *
     * @param protocol AI protocol identifier
     */
    public void setProtocol(final String protocol) {
        this.protocol = protocol;
    }

    /**
     * Get request-body patches keyed by native target protocol.
     *
     * @return request-body patches
     */
    public Map<String, Map<String, Object>> getRequestBodyOverrides() {
        return requestBodyOverrides;
    }

    /**
     * Set request-body patches keyed by native target protocol.
     *
     * @param requestBodyOverrides request-body patches
     */
    public void setRequestBodyOverrides(final Map<String, Map<String, Object>> requestBodyOverrides) {
        this.requestBodyOverrides = requestBodyOverrides;
    }

    /**
     * Get whether configured request-body values overwrite existing values.
     *
     * @return force-override flag
     */
    public Boolean getRequestBodyForceOverride() {
        return requestBodyForceOverride;
    }

    /**
     * Set whether configured request-body values overwrite existing values.
     *
     * @param requestBodyForceOverride force-override flag
     */
    public void setRequestBodyForceOverride(final Boolean requestBodyForceOverride) {
        this.requestBodyForceOverride = requestBodyForceOverride;
    }

    /**
     * Get the opt-in structured output policy.
     *
     * @return structured output config, or {@code null} when disabled
     */
    public AiStructuredOutputConfig getStructuredOutput() {
        return structuredOutput;
    }

    /**
     * Set the opt-in structured output policy.
     *
     * @param structuredOutput structured output config
     */
    public void setStructuredOutput(final AiStructuredOutputConfig structuredOutput) {
        this.structuredOutput = structuredOutput;
    }

    /**
     * Get the opt-in evaluation sample export policy of this selector.
     *
     * @return evaluation route config, or {@code null} when disabled
     */
    public AiEvaluationRouteConfig getEvaluation() {
        return evaluation;
    }

    /**
     * Set the opt-in evaluation sample export policy of this selector.
     *
     * @param evaluation evaluation route config
     */
    public void setEvaluation(final AiEvaluationRouteConfig evaluation) {
        this.evaluation = evaluation;
    }

    /**
     * Normalize this handle by assembling nested FallbackConfig from flat fields when enabled.
     *
     * @return this handle after normalization
     */
    public AiProxyHandle normalize() {
        boolean enabled = "true".equalsIgnoreCase(String.valueOf(fallbackEnabled));
        if (!enabled) {
            this.fallbackConfig = null;
            return this;
        }
        FallbackConfig cfg = Objects.nonNull(this.fallbackConfig) ? this.fallbackConfig : new FallbackConfig();
        if (Objects.nonNull(fallbackProvider) && !fallbackProvider.isEmpty()) {
            cfg.setProvider(fallbackProvider);
        }
        if (Objects.nonNull(fallbackBaseUrl) && !fallbackBaseUrl.isEmpty()) {
            cfg.setBaseUrl(fallbackBaseUrl);
        }
        if (Objects.nonNull(fallbackApiKey) && !fallbackApiKey.isEmpty()) {
            cfg.setApiKey(fallbackApiKey);
        }
        if (Objects.nonNull(fallbackModel) && !fallbackModel.isEmpty()) {
            cfg.setModel(fallbackModel);
        }
        if (Objects.nonNull(fallbackTemperature)) {
            cfg.setTemperature(fallbackTemperature);
        }
        if (Objects.nonNull(fallbackMaxTokens)) {
            cfg.setMaxTokens(fallbackMaxTokens);
        }
        this.fallbackConfig = cfg;
        return this;
    }

    /**
     * Get the request-selected fallback opt-in.
     *
     * @return whether managed fallback selection is enabled
     */
    public Boolean getDynamicFallbackEnabled() {
        return dynamicFallbackEnabled;
    }

    /**
     * Set the request-selected fallback opt-in.
     *
     * @param dynamicFallbackEnabled whether managed fallback selection is enabled
     */
    public void setDynamicFallbackEnabled(final Boolean dynamicFallbackEnabled) {
        this.dynamicFallbackEnabled = dynamicFallbackEnabled;
    }

    /**
     * Get selector-local managed fallback targets.
     *
     * @return managed target definitions
     */
    public Map<String, FallbackConfig> getFallbackTargets() {
        return fallbackTargets;
    }

    /**
     * Set selector-local managed fallback targets.
     *
     * @param fallbackTargets managed target definitions
     */
    public void setFallbackTargets(final Map<String, FallbackConfig> fallbackTargets) {
        this.fallbackTargets = Objects.isNull(fallbackTargets) ? Collections.emptyMap() : new LinkedHashMap<>(fallbackTargets);
    }

    /**
     * get proxyEnabled.
     *
     * @return proxyEnabled
     */
    public String getProxyEnabled() {
        return proxyEnabled;
    }

    /**
     * set proxyEnabled.
     *
     * @param proxyEnabled proxyEnabled flag string
     */
    public void setProxyEnabled(final String proxyEnabled) {
        this.proxyEnabled = proxyEnabled;
    }

    /**
     * Whether this selector also accepts proxy keys as Bearer tokens.
     *
     * @return true when Bearer admission is enabled
     */
    public boolean isProxyBearerEnabled() {
        return proxyBearerEnabled;
    }

    /**
     * Allow a converted selector to accept proxy keys as Bearer tokens.
     *
     * @param proxyBearerEnabled whether to accept Bearer tokens
     */
    public void setProxyBearerEnabled(final boolean proxyBearerEnabled) {
        this.proxyBearerEnabled = proxyBearerEnabled;
    }

    @Override
    public boolean equals(final Object o) {
        if (this == o) {
            return true;
        }
        if (Objects.isNull(o) || getClass() != o.getClass()) {
            return false;
        }
        AiProxyHandle that = (AiProxyHandle) o;
        return Objects.equals(provider, that.provider)
                && modelDiscoveryEnabled == that.modelDiscoveryEnabled
                && Objects.equals(modelRouting, that.modelRouting)
                && Objects.equals(mode, that.mode)
                && Objects.equals(stripPrefix, that.stripPrefix)
                && Objects.equals(baseUrl, that.baseUrl)
                && Objects.equals(apiKey, that.apiKey)
                && Objects.equals(credentialRef, that.credentialRef)
                && Objects.equals(credentialVersion, that.credentialVersion)
                && Objects.equals(model, that.model)
                && Objects.equals(temperature, that.temperature)
                && Objects.equals(maxTokens, that.maxTokens)
                && Objects.equals(stream, that.stream)
                && Objects.equals(fallbackConfig, that.fallbackConfig)
                && Objects.equals(dynamicFallbackEnabled, that.dynamicFallbackEnabled)
                && Objects.equals(fallbackTargets, that.fallbackTargets)
                && Objects.equals(requestBodyOverrides, that.requestBodyOverrides)
                && Objects.equals(requestBodyForceOverride, that.requestBodyForceOverride)
                && Objects.equals(proxyEnabled, that.proxyEnabled)
                && proxyBearerEnabled == that.proxyBearerEnabled;
    }

    @Override
    public int hashCode() {
        return Objects.hash(provider, modelDiscoveryEnabled, modelRouting, mode, stripPrefix, baseUrl, apiKey, credentialRef, credentialVersion,
                model, temperature, maxTokens, stream, fallbackConfig, dynamicFallbackEnabled, fallbackTargets, requestBodyOverrides, requestBodyForceOverride,
                proxyEnabled, proxyBearerEnabled);
    }

    @Override
    public String toString() {
        return "AiProxyHandle{"
                + "provider='" + provider + '\''
                + ", baseUrl='" + baseUrl + '\''
                + ", apiKey='" + maskApiKey(apiKey) + '\''
                + ", model='" + model + '\''
                + ", temperature=" + temperature
                + ", maxTokens=" + maxTokens
                + ", stream=" + stream
                + ", fallbackConfig=" + fallbackConfig
                + ", dynamicFallbackEnabled=" + dynamicFallbackEnabled
                + ", fallbackTargetCount=" + (Objects.isNull(fallbackTargets) ? 0 : fallbackTargets.size())
                + ", requestBodyOverrideProtocols="
                + (Objects.isNull(requestBodyOverrides) ? null : requestBodyOverrides.keySet())
                + ", requestBodyForceOverride=" + requestBodyForceOverride
                + ", proxyEnabled=" + proxyEnabled
                + ", proxyBearerEnabled=" + proxyBearerEnabled
                + '}';
    }

    public static String maskApiKey(final String apiKey) {
        if (Objects.isNull(apiKey) || apiKey.isEmpty()) {
            return apiKey;
        }
        int len = apiKey.length();
        if (len <= 4) {
            // Show only the first character, mask the rest
            return apiKey.substring(0, 1) + "***";
        } else if (len <= 7) {
            // Show first and last character, mask the middle
            return apiKey.substring(0, 1) + "***" + apiKey.substring(len - 1);
        } else {
            // Show first 3 and last 4 characters, mask the middle
            return apiKey.substring(0, 3) + "****" + apiKey.substring(len - 4);
        }
    }

    /**
     * The type Fallback config.
     */
    public static class FallbackConfig {

        private String provider;

        private String baseUrl;

        private String apiKey;

        private String model;

        private Double temperature;

        private Integer maxTokens;

        /**
         * Gets provider.
         *
         * @return the provider
         */
        public String getProvider() {
            return provider;
        }

        /**
         * Sets provider.
         *
         * @param provider the provider
         */
        public void setProvider(final String provider) {
            this.provider = provider;
        }

        /**
         * Gets base url.
         *
         * @return the base url
         */
        public String getBaseUrl() {
            return baseUrl;
        }

        /**
         * Sets base url.
         *
         * @param baseUrl the base url
         */
        public void setBaseUrl(final String baseUrl) {
            this.baseUrl = baseUrl;
        }

        /**
         * Gets api key.
         *
         * @return the api key
         */
        public String getApiKey() {
            return apiKey;
        }

        /**
         * Sets api key.
         *
         * @param apiKey the api key
         */
        public void setApiKey(final String apiKey) {
            this.apiKey = apiKey;
        }

        /**
         * Gets model.
         *
         * @return the model
         */
        public String getModel() {
            return model;
        }

        /**
         * Sets model.
         *
         * @param model the model
         */
        public void setModel(final String model) {
            this.model = model;
        }

        /**
         * Gets temperature.
         *
         * @return the temperature
         */
        public Double getTemperature() {
            return temperature;
        }

        /**
         * Sets temperature.
         *
         * @param temperature the temperature
         */
        public void setTemperature(final Double temperature) {
            this.temperature = temperature;
        }

        /**
         * Gets max tokens.
         *
         * @return the max tokens
         */
        public Integer getMaxTokens() {
            return maxTokens;
        }

        /**
         * Sets max tokens.
         *
         * @param maxTokens the max tokens
         */
        public void setMaxTokens(final Integer maxTokens) {
            this.maxTokens = maxTokens;
        }

        @Override
        public boolean equals(final Object o) {
            if (this == o) {
                return true;
            }
            if (Objects.isNull(o) || getClass() != o.getClass()) {
                return false;
            }
            FallbackConfig that = (FallbackConfig) o;
            return Objects.equals(provider, that.provider)
                    && Objects.equals(baseUrl, that.baseUrl)
                    && Objects.equals(apiKey, that.apiKey)
                    && Objects.equals(model, that.model)
                    && Objects.equals(temperature, that.temperature)
                    && Objects.equals(maxTokens, that.maxTokens);
        }

        @Override
        public int hashCode() {
            return Objects.hash(provider, baseUrl, apiKey, model, temperature, maxTokens);
        }

        @Override
        public String toString() {
            return "FallbackConfig{"
                    + "provider='"
                    + provider + '\''
                    + ", baseUrl='"
                    + baseUrl + '\''
                    + ", apiKey='"
                    + maskApiKey(apiKey) + '\''
                    + ", model='"
                    + model + '\''
                    + ", temperature="
                    + temperature
                    + ", maxTokens="
                    + maxTokens
                    + '}';
        }
    }
}

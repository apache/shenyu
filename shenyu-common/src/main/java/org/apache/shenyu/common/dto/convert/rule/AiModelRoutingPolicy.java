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

import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.MapperFeature;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.json.JsonMapper;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.regex.Pattern;

/**
 * Immutable selector snapshot. Memberships map tenant, logical alias and target ID to a positive weight.
 *
 * @param revision monotonically increasing operator revision
 * @param targets target definitions owned by this selector
 * @param tenants explicit per-tenant alias grants
 */
public record AiModelRoutingPolicy(long revision, Map<String, Target> targets, Map<String, Map<String, Map<String, Integer>>> tenants) {

    public static final long MAX_COOLDOWN_MILLIS = 300000L;

    private static final int MAX_HANDLE_BYTES = 4000;

    private static final int MAX_WEIGHT = 10000;

    private static final Pattern IDENTIFIER = Pattern.compile("[A-Za-z0-9_./:-]{1,128}");

    private static final Pattern TARGET_ID = Pattern.compile("[A-Za-z0-9_-]{1,48}");

    private static final Pattern REFERENCE = Pattern.compile("[A-Za-z0-9_./-]{1,96}");

    private static final Set<String> PROTOCOLS = Set.of("openai-chat", "openai-responses");

    private static final Set<String> FEATURES = Set.of("STREAMING", "TOOL_CALLING", "CUSTOM_TOOLS", "JSON_MODE", "JSON_SCHEMA", "STREAM_USAGE",
            "TEXT_INPUT", "IMAGE_INPUT", "AUDIO_INPUT", "TEXT_OUTPUT", "AUDIO_OUTPUT");

    private static final Set<String> DEEPSEEK_FEATURES = Set.of("STREAMING", "TOOL_CALLING", "JSON_MODE", "STREAM_USAGE", "TEXT_INPUT", "TEXT_OUTPUT");

    private static final ObjectMapper MAPPER = JsonMapper.builder()
            .disable(MapperFeature.ALLOW_COERCION_OF_SCALARS)
            .disable(DeserializationFeature.ACCEPT_FLOAT_AS_INT)
            .enable(DeserializationFeature.FAIL_ON_NULL_FOR_PRIMITIVES, DeserializationFeature.FAIL_ON_READING_DUP_TREE_KEY,
                    DeserializationFeature.FAIL_ON_MISSING_CREATOR_PROPERTIES, DeserializationFeature.FAIL_ON_TRAILING_TOKENS)
            .build();

    public AiModelRoutingPolicy {
        require(revision > 0 && Objects.nonNull(targets) && Objects.nonNull(tenants));
        targets = Map.copyOf(targets);
        targets.keySet().forEach(id -> require(matches(TARGET_ID, id)));
        tenants = copyGrants(tenants, targets);
    }

    /**
     * Parse an optional virtual-model policy using the same strict wire contract at both boundaries.
     *
     * @param handle raw selector handle
     * @return the validated policy, or null for an ordinary selector
     */
    public static AiModelRoutingPolicy fromHandle(final String handle) {
        if (Objects.isNull(handle) || handle.isBlank()) {
            return null;
        }
        try {
            JsonNode root = MAPPER.readTree(handle);
            JsonNode policy = root.get("modelRouting");
            if (Objects.isNull(policy)) {
                return null;
            }
            require(policy.isObject() && handle.getBytes(StandardCharsets.UTF_8).length <= MAX_HANDLE_BYTES);
            validateRouteOptions(root);
            return MAPPER.treeToValue(policy, AiModelRoutingPolicy.class);
        } catch (JsonProcessingException | RuntimeException invalid) {
            throw invalidPolicy();
        }
    }

    private static void validateRouteOptions(final JsonNode root) {
        for (String field : Set.of("apiKey", "credentialRef", "credentialVersion", "fallbackApiKey", "fallbackProvider", "fallbackBaseUrl", "fallbackModel")) {
            require(root.path(field).asText("").isBlank());
        }
        for (String field : Set.of("fallbackConfig", "fallbackTargets", "requestBodyOverrides")) {
            JsonNode option = root.path(field);
            require(option.isMissingNode() || option.isNull() || option.isObject() && option.isEmpty());
        }
        require(!root.path("fallbackEnabled").asBoolean() && !root.path("dynamicFallbackEnabled").asBoolean());
    }

    private static Map<String, Map<String, Map<String, Integer>>> copyGrants(
            final Map<String, Map<String, Map<String, Integer>>> tenants, final Map<String, Target> targets) {
        Map<String, Map<String, Map<String, Integer>>> grants = new HashMap<>();
        tenants.forEach((tenant, aliases) -> {
            require(matches(IDENTIFIER, tenant) && Objects.nonNull(aliases));
            Map<String, Map<String, Integer>> copy = new HashMap<>();
            aliases.forEach((alias, members) -> {
                require(matches(IDENTIFIER, alias) && Objects.nonNull(members) && !members.isEmpty());
                members.forEach((id, weight) -> require(targets.containsKey(id) && validWeight(weight)));
                copy.put(alias, Map.copyOf(members));
            });
            grants.put(tenant, Map.copyOf(copy));
        });
        return Map.copyOf(grants);
    }

    private static boolean validWeight(final Integer weight) {
        return Objects.nonNull(weight) && weight > 0 && weight <= MAX_WEIGHT;
    }

    private static boolean matches(final Pattern pattern, final String value) {
        return Objects.nonNull(value) && pattern.matcher(value).matches();
    }

    private static void require(final boolean valid) {
        if (!valid) {
            throw invalidPolicy();
        }
    }

    private static IllegalArgumentException invalidPolicy() {
        return new IllegalArgumentException("Invalid AI virtual-model policy");
    }

    @Override
    public String toString() {
        return "AiModelRoutingPolicy[revision=" + revision + "]";
    }

    /**
     * Operator-owned model and credential binding; the declared model features restrict adapter support.
     *
     * @param provider registered provider
     * @param baseUrl server endpoint
     * @param model provider-side model identifier
     * @param credentialRef local credential reference
     * @param credentialVersion immutable version
     * @param enabled whether this target admits calls
     * @param cooldownMillis exclusion period after throttling
     * @param protocols supported entry protocols
     * @param capabilities declared model capabilities
     */
    public record Target(String provider, String baseUrl, String model, String credentialRef, String credentialVersion, boolean enabled,
                         long cooldownMillis, Set<String> protocols, Set<String> capabilities) {

        public Target {
            require(Objects.nonNull(provider) && validEndpoint(baseUrl));
            provider = provider.toLowerCase(Locale.ROOT);
            require(Set.of("openai", "deepseek").contains(provider) && matches(IDENTIFIER, model));
            require(matches(REFERENCE, credentialRef) && matches(TARGET_ID, credentialVersion));
            require(cooldownMillis > 0 && cooldownMillis <= MAX_COOLDOWN_MILLIS);
            protocols = Set.copyOf(protocols);
            capabilities = Set.copyOf(capabilities);
            require(!protocols.isEmpty() && PROTOCOLS.containsAll(protocols) && FEATURES.containsAll(capabilities));
            if ("deepseek".equals(provider)) {
                require(protocols.equals(Set.of("openai-chat")) && DEEPSEEK_FEATURES.containsAll(capabilities));
            }
        }

        private static boolean validEndpoint(final String baseUrl) {
            if (Objects.isNull(baseUrl)) {
                return false;
            }
            URI uri = URI.create(baseUrl);
            boolean http = "http".equalsIgnoreCase(uri.getScheme()) || "https".equalsIgnoreCase(uri.getScheme());
            boolean authority = Objects.nonNull(uri.getHost()) && Objects.isNull(uri.getRawUserInfo());
            return http && authority && Objects.isNull(uri.getRawQuery()) && Objects.isNull(uri.getRawFragment());
        }

        @Override
        public String toString() {
            return "AiModelRoutingPolicy.Target[provider=" + provider + "]";
        }
    }
}

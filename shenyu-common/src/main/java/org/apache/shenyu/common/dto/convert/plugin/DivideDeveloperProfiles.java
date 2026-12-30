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

package org.apache.shenyu.common.dto.convert.plugin;

import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.google.gson.Strictness;
import com.google.gson.stream.JsonReader;
import com.google.gson.stream.JsonToken;
import org.apache.commons.lang3.StringUtils;

import java.io.IOException;
import java.io.StringReader;
import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.HashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/** Compiled namespace-local authorizations for Divide discovery label subsets. */
public final class DivideDeveloperProfiles {

    private static final String PROFILES = "developerProfiles";

    private static final String SELECTORS = "selectors";

    private static final String PRINCIPALS = "principals";

    private static final String LABEL_KEY = "labelKey";

    private static final String SHARED_VALUE = "sharedValue";

    private static final String FALLBACK = "fallback";

    private static final String LABEL_VALUE = "labelValue";

    private static final int MAX_CONFIG_BYTES = 64_000;

    private static final int MAX_SELECTORS = 64;

    private static final int MAX_PRINCIPALS = 128;

    private static final int MAX_TEXT_LENGTH = 128;

    private static final ObjectMapper JSON = new ObjectMapper().enable(JsonParser.Feature.STRICT_DUPLICATE_DETECTION)
            .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS);

    private final Map<String, SelectorPolicy> selectors;

    private DivideDeveloperProfiles(final Map<String, SelectorPolicy> selectors) {
        this.selectors = Map.copyOf(selectors);
    }

    /**
     * Parse a namespace Divide plugin config on publication or receipt.
     *
     * @param config serialized plugin configuration
     * @return immutable policies or null when the operator omitted the profile block
     */
    public static DivideDeveloperProfiles parse(final String config) {
        JsonNode profiles = readProfiles(config);
        if (Objects.isNull(profiles)) {
            return null;
        }
        fields(profiles, Set.of(SELECTORS, PRINCIPALS));
        Map<String, SelectorPolicy> policies = parseSelectors(profiles.get(SELECTORS));
        JsonNode principals = profiles.get(PRINCIPALS);
        requireObject(principals, MAX_PRINCIPALS);
        principals.fields().forEachRemaining(entry -> authorize(text(entry.getKey()), entry.getValue(), policies));
        return new DivideDeveloperProfiles(policies);
    }

    /**
     * Get the participating services, keyed by the existing selector ID.
     * @return immutable service policies
     */
    public Map<String, SelectorPolicy> getSelectors() {
        return selectors;
    }

    private static JsonNode readProfiles(final String config) {
        if (StringUtils.isBlank(config)) {
            return null;
        }
        if (config.length() > MAX_CONFIG_BYTES || config.getBytes(StandardCharsets.UTF_8).length > MAX_CONFIG_BYTES) {
            if (isLegacyConfig(config)) {
                return null;
            }
            throw new IllegalArgumentException("Divide developer profile configuration exceeds the byte limit");
        }
        JsonNode root;
        try {
            root = JSON.readTree(config);
        } catch (JsonProcessingException ex) {
            // Existing Kubernetes Divide configs use unquoted legacy field names.
            if (isLegacyConfig(config)) {
                return null;
            }
            throw new IllegalArgumentException("Invalid Divide plugin configuration JSON");
        }
        if (root.isNull()) {
            return null;
        }
        if (!root.isObject()) {
            throw new IllegalArgumentException("Expected a Divide plugin configuration object");
        }
        return root.get(PROFILES);
    }

    private static boolean isLegacyConfig(final String config) {
        try (JsonReader reader = new JsonReader(new StringReader(config))) {
            reader.setStrictness(Strictness.LENIENT);
            reader.beginObject();
            while (reader.hasNext()) {
                if (PROFILES.equals(reader.nextName())) {
                    return false;
                }
                reader.skipValue();
            }
            reader.endObject();
            return reader.peek() == JsonToken.END_DOCUMENT;
        } catch (IOException | IllegalStateException ex) {
            return false;
        }
    }

    private static Map<String, SelectorPolicy> parseSelectors(final JsonNode selectors) {
        requireObject(selectors, MAX_SELECTORS);
        if (selectors.isEmpty()) {
            throw new IllegalArgumentException("At least one Divide profile selector is required");
        }
        Map<String, SelectorPolicy> policies = new HashMap<>();
        selectors.fields().forEachRemaining(entry -> {
            JsonNode policy = entry.getValue();
            fields(policy, Set.of(LABEL_KEY, SHARED_VALUE, FALLBACK));
            String fallback = text(policy.get(FALLBACK).textValue());
            if (!Set.of("strict", "shared").contains(fallback)) {
                throw new IllegalArgumentException("Divide profile fallback must be strict or shared");
            }
            policies.put(text(entry.getKey()), new SelectorPolicy(text(policy.get(LABEL_KEY).textValue()),
                    text(policy.get(SHARED_VALUE).textValue()), "shared".equals(fallback)));
        });
        return policies;
    }

    private static void authorize(final String name, final JsonNode profile, final Map<String, SelectorPolicy> policies) {
        fields(profile, Set.of(LABEL_VALUE, SELECTORS));
        String value = text(profile.get(LABEL_VALUE).textValue());
        JsonNode services = profile.get(SELECTORS);
        if (!services.isArray() || services.isEmpty() || services.size() > MAX_SELECTORS) {
            throw new IllegalArgumentException("Expected a bounded nonempty list of Divide profile selectors");
        }
        for (JsonNode service : services) {
            SelectorPolicy policy = policies.get(text(service.textValue()));
            if (Objects.isNull(policy)) {
                throw new IllegalArgumentException("Developer profile references an unconfigured selector");
            }
            if (policy.sharedValue.equals(value) || policy.personalLabels.containsValue(value)) {
                throw new IllegalArgumentException("Divide profile labels must be distinct within a selector");
            }
            policy.personalLabels.put(name, value);
        }
    }

    private static void fields(final JsonNode object, final Set<String> names) {
        requireObject(object, names.size());
        if (!names.stream().allMatch(object::has)) {
            throw new IllegalArgumentException("Unknown or missing Divide developer profile configuration field");
        }
    }

    private static void requireObject(final JsonNode value, final int limit) {
        if (!value.isObject() || value.size() > limit) {
            throw new IllegalArgumentException("Expected a bounded Divide developer profile configuration object");
        }
    }

    private static String text(final String value) {
        if (StringUtils.isBlank(value) || value.length() > MAX_TEXT_LENGTH || !value.equals(value.strip())) {
            throw new IllegalArgumentException("Expected a nonblank bounded Divide profile string with no surrounding whitespace");
        }
        return value;
    }

    /** Policy and authorized personal labels for one existing selector. */
    public static final class SelectorPolicy {

        private final String labelKey;

        private final String sharedValue;

        private final boolean sharedFallback;

        private final Map<String, String> personalLabels = new HashMap<>();

        private final Map<String, String> authorizedLabels = Collections.unmodifiableMap(personalLabels);

        private SelectorPolicy(final String labelKey, final String sharedValue, final boolean sharedFallback) {
            this.labelKey = labelKey;
            this.sharedValue = sharedValue;
            this.sharedFallback = sharedFallback;
        }

        /**
         * Get the discovery label key used to partition this service.
         * @return label key
         */
        public String getLabelKey() {
            return labelKey;
        }

        /**
         * Get the only label value eligible for shared selection.
         * @return reserved shared value
         */
        public String getSharedValue() {
            return sharedValue;
        }

        /**
         * Determine whether a personal miss can select shared before dispatch.
         * @return true for shared fallback
         */
        public boolean isSharedFallback() {
            return sharedFallback;
        }

        /**
         * Get the allowed personal label for each trusted principal.
         * @return immutable principal to discovery label value mapping
         */
        public Map<String, String> getPersonalLabels() {
            return authorizedLabels;
        }

        @Override
        public boolean equals(final Object other) {
            if (!(other instanceof SelectorPolicy policy)) {
                return false;
            }
            return sharedFallback == policy.sharedFallback && labelKey.equals(policy.labelKey)
                    && sharedValue.equals(policy.sharedValue) && personalLabels.equals(policy.personalLabels);
        }

        @Override
        public int hashCode() {
            return Objects.hash(labelKey, sharedValue, sharedFallback, personalLabels);
        }
    }
}

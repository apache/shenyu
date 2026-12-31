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
import com.google.gson.JsonElement;
import com.google.gson.JsonParseException;
import org.apache.shenyu.common.enums.RedisModeEnum;
import org.apache.shenyu.common.utils.GsonUtils;

import java.net.URI;
import java.util.Objects;
import java.util.Set;
import java.util.regex.Pattern;

/** Settings shared by the Admin configuration validator and Redis cache resource owner. */
public final class CacheResourceLeaseConfig {

    private static final String LEASE = "resourceLease";

    private static final String SCOPE = "securityScope";

    private static final String VERSION = "credentialVersion";

    private static final String REVOKE = "revokePrevious";

    private static final String READ_TIMEOUT = "readTimeoutMillis";

    private static final int MAX_PORT = 65535;

    private static final Pattern IDENTIFIER = Pattern.compile("[A-Za-z0-9_.:-]{1,128}");

    private static final ObjectMapper STRICT_JSON = new ObjectMapper().enable(JsonParser.Feature.STRICT_DUPLICATE_DETECTION)
            .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS);

    private final String securityScope;

    private final String credentialVersion;

    private final boolean revokePrevious;

    private CacheResourceLeaseConfig(final JsonNode settings) {
        checkFields(settings, Set.of(SCOPE, VERSION, REVOKE));
        this.securityScope = identifier(settings, SCOPE);
        this.credentialVersion = identifier(settings, VERSION);
        if (settings.has(REVOKE) && !settings.path(REVOKE).isBoolean()) {
            throw invalid();
        }
        this.revokePrevious = settings.path(REVOKE).asBoolean(false);
    }

    /**
     * Read a plugin-level cache configuration. Diagnostics never include supplied values.
     * @param pluginConfig original synchronized configuration
     * @return lease settings, or null for a legacy cache
     */
    public static CacheResourceLeaseConfig parse(final String pluginConfig) {
        if (Objects.isNull(pluginConfig) || pluginConfig.isBlank()) {
            return null;
        }
        CacheResourceLeaseConfig lease = parseLease(pluginConfig);
        if (Objects.isNull(lease) && !hasValidReadTimeout(pluginConfig)) {
            throw new IllegalArgumentException("The readTimeoutMillis of the cache plugin must be a positive integer");
        }
        return lease;
    }

    /**
     * Whether the read timeout, an option of leased and legacy caches, is absent or a positive JSON integer.
     * @param pluginConfig original synchronized configuration
     * @return false only when the configuration contains another value for it
     */
    public static boolean hasValidReadTimeout(final String pluginConfig) {
        final JsonElement root;
        try {
            root = GsonUtils.getGson().fromJson(pluginConfig, JsonElement.class);
        } catch (JsonParseException ex) {
            return true;
        }
        if (Objects.isNull(root) || !root.isJsonObject() || !root.getAsJsonObject().has(READ_TIMEOUT)) {
            return true;
        }
        JsonElement value = root.getAsJsonObject().get(READ_TIMEOUT);
        return value.isJsonPrimitive() && value.getAsJsonPrimitive().isNumber() && value.getAsString().matches("[0-9]{1,10}")
                && value.getAsLong() > 0 && value.getAsLong() <= Integer.MAX_VALUE;
    }

    private static CacheResourceLeaseConfig parseLease(final String pluginConfig) {
        try {
            JsonElement legacy = GsonUtils.getGson().fromJson(pluginConfig, JsonElement.class);
            if (Objects.isNull(legacy) || !legacy.isJsonObject() || !legacy.getAsJsonObject().has(LEASE)) {
                return null;
            }
            JsonNode root = STRICT_JSON.readTree(pluginConfig);
            validateOptionTypes(root);
            validateRedis(root);
            return new CacheResourceLeaseConfig(root.path(LEASE));
        } catch (JsonProcessingException | JsonParseException | IllegalArgumentException ex) {
            throw invalid();
        }
    }

    private static void validateRedis(final JsonNode root) {
        if (!"redis".equals(root.path("cacheType").textValue())) {
            throw invalid();
        }
        String mode = root.path("mode").asText(RedisModeEnum.STANDALONE.getName());
        RedisModeEnum redisMode = RedisModeEnum.acquireByName(mode);
        if (!redisMode.getName().equals(mode) || redisMode == RedisModeEnum.SENTINEL && root.path("master").asText("").isBlank()) {
            throw invalid();
        }
        String[] nodes = root.path("url").asText("").split(";", -1);
        if (redisMode == RedisModeEnum.STANDALONE && nodes.length != 1) {
            throw invalid();
        }
        for (String node : nodes) {
            validateNode(node.trim());
        }
    }

    private static void validateOptionTypes(final JsonNode root) {
        root.fields().forEachRemaining(field -> {
            if (!supportedOption(field.getKey(), field.getValue())) {
                throw invalid();
            }
        });
    }

    private static boolean supportedOption(final String name, final JsonNode value) {
        return switch (name) {
            case LEASE -> value.isObject();
            case "mode", "password", "master", "url", "cacheType" -> value.isTextual();
            case "database", "maxActive", "maxIdle", "minIdle", "maxWait", "singleFlightMaxKeys", "singleFlightMaxWaiters"
                    -> value.isIntegralNumber() && value.canConvertToInt();
            case "singleFlightWaitTimeoutMillis", "singleFlightFillTimeoutMillis", "singleFlightMaxResponseBytes"
                    -> value.isIntegralNumber() && value.canConvertToLong();
            case READ_TIMEOUT -> value.isIntegralNumber() && value.canConvertToInt() && value.intValue() > 0;
            case "singleFlightEnabled" -> value.isBoolean();
            default -> false;
        };
    }

    private static void validateNode(final String node) {
        URI uri = URI.create("redis://" + node);
        if (Objects.isNull(uri.getHost()) || !node.equals(uri.getRawAuthority()) || Objects.nonNull(uri.getRawUserInfo())) {
            throw invalid();
        }
        if (node.endsWith(":") || uri.getPort() == 0 || uri.getPort() > MAX_PORT) {
            throw invalid();
        }
    }

    private static void checkFields(final JsonNode node, final Set<String> allowed) {
        if (!node.isObject()) {
            throw invalid();
        }
        node.fieldNames().forEachRemaining(name -> {
            if (!allowed.contains(name)) {
                throw invalid();
            }
        });
    }

    private static String identifier(final JsonNode settings, final String name) {
        String value = settings.path(name).textValue();
        if (Objects.isNull(value) || !IDENTIFIER.matcher(value).matches()) {
            throw invalid();
        }
        return value;
    }

    private static IllegalArgumentException invalid() {
        return new IllegalArgumentException("Invalid Redis cache resource lease configuration");
    }

    /**
     * Get the isolation scope.
     * @return scope identifier
     */
    public String getSecurityScope() {
        return securityScope;
    }

    /**
     * Get the version of the credential.
     * @return version identifier
     */
    public String getCredentialVersion() {
        return credentialVersion;
    }

    /**
     * Whether to revoke the replaced resource and cancel its subscriptions.
     * @return explicit revocation policy
     */
    public boolean isRevokePrevious() {
        return revokePrevious;
    }
}

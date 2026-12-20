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

package org.apache.shenyu.common.dto;

import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;

/** Strict, secret-free configuration shared by Admin and gateway. */
public record AgentGatewayAggregationConfig(String revision,
                                            List<Server> servers,
                                            int refreshConcurrency,
                                            AgentGatewayRefreshPolicy refreshPolicy,
                                            AgentGatewayAdmissionConfig admission) {

    /** Default to serial remote catalog discovery. */
    public static final int DEFAULT_REFRESH_CONCURRENCY = 1;

    /** Minimum supported number of concurrent refresh targets. */
    public static final int MIN_REFRESH_CONCURRENCY = 1;

    /** Hard upper bound on concurrent refresh targets. */
    public static final int MAX_REFRESH_CONCURRENCY = 8;

    private static final String AGGREGATION_FIELD = "aggregation";

    private static final String REVISION_FIELD = "revision";

    private static final String SERVERS_FIELD = "servers";

    private static final String REFRESH_CONCURRENCY_FIELD = "refreshConcurrency";

    private static final String REFRESH_POLICY_FIELD = "refreshPolicy";

    private static final String SERVER_NAME_PATTERN = "[A-Za-z0-9_-]{1,48}";

    private static final String ADMISSION_FIELD = "admission";

    private static final String PROTOCOL_PROFILE_FIELD = "protocolProfile";

    private static final String NAME_FIELD = "name";

    private static final String ENDPOINT_FIELD = "endpoint";

    private static final String CREDENTIAL_REF_FIELD = "credentialRef";

    private static final String CREDENTIAL_VERSION_FIELD = "credentialVersion";

    private static final ObjectMapper JSON = new ObjectMapper().enable(JsonParser.Feature.STRICT_DUPLICATE_DETECTION)
            .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS);

    private static final AgentGatewayAdmissionConfig DEFAULT_ADMISSION = AgentGatewayAdmissionConfig.parse(null);

    /**
     * Retain serial refresh for existing callers.
     * @param revision trusted configuration revision
     * @param servers remote server references
     */
    public AgentGatewayAggregationConfig(final String revision,
                                         final List<Server> servers) {
        this(revision, servers, DEFAULT_REFRESH_CONCURRENCY);
    }

    /**
     * Retain default timing for callers configuring only concurrency.
     * @param revision trusted configuration revision
     * @param servers remote server references
     * @param refreshConcurrency bounded concurrent discovery targets
     */
    public AgentGatewayAggregationConfig(final String revision, final List<Server> servers, final int refreshConcurrency) {
        this(revision, servers, refreshConcurrency, AgentGatewayRefreshPolicy.defaults());
    }

    public AgentGatewayAggregationConfig(final String revision, final List<Server> servers,
                                         final int refreshConcurrency, final AgentGatewayRefreshPolicy refreshPolicy) {
        this(revision, servers, refreshConcurrency, refreshPolicy, DEFAULT_ADMISSION);
    }

    public AgentGatewayAggregationConfig(final String revision, final List<Server> servers, final AgentGatewayAdmissionConfig admission) {
        this(revision, servers, DEFAULT_REFRESH_CONCURRENCY, AgentGatewayRefreshPolicy.defaults(), admission);
    }

    public AgentGatewayAggregationConfig {
        if (Objects.isNull(revision) || !revision.matches(SERVER_NAME_PATTERN)) {
            throw new IllegalArgumentException("Invalid aggregation revision");
        }
        servers = List.copyOf(servers);
        if (servers.size() > 8 || servers.stream().map(Server::name).distinct().count() != servers.size()) {
            throw new IllegalArgumentException("Too many or duplicate MCP Servers");
        }
        if (refreshConcurrency < MIN_REFRESH_CONCURRENCY || refreshConcurrency > MAX_REFRESH_CONCURRENCY) {
            throw new IllegalArgumentException("Invalid refresh concurrency");
        }
        if (Objects.isNull(refreshPolicy)) {
            throw new IllegalArgumentException("Missing refresh policy");
        }
    }

    /**
     * Validate the plugin config before persistence or gateway use.
     * @param source entire plugin configuration, never a rule or Agent request
     * @return immutable aggregation configuration
     */
    public static AgentGatewayAggregationConfig parsePluginConfig(final String source) {
        if (Objects.isNull(source) || source.isBlank()) {
            return new AgentGatewayAggregationConfig("empty", List.of(), DEFAULT_ADMISSION);
        }
        if (source.getBytes(StandardCharsets.UTF_8).length > 16384) {
            throw new IllegalArgumentException("Aggregation configuration byte limit");
        }
        try {
            JsonNode root = JSON.readTree(source);
            if (!root.isObject()) {
                throw new IllegalArgumentException("Expected plugin configuration object");
            }
            if (root.isEmpty()) {
                return new AgentGatewayAggregationConfig("empty", List.of(), DEFAULT_ADMISSION);
            }
            boolean hasAggregation = root.has(AGGREGATION_FIELD);
            Set<String> pluginFields = new HashSet<>(hasAggregation ? Set.of(AGGREGATION_FIELD) : Set.of());
            if (root.has(ADMISSION_FIELD)) {
                pluginFields.add(ADMISSION_FIELD);
            }
            fields(root, pluginFields);
            if (!hasAggregation) {
                return new AgentGatewayAggregationConfig("empty", List.of(),
                        AgentGatewayAdmissionConfig.parse(root.get(ADMISSION_FIELD)));
            }
            JsonNode aggregation = root.get(AGGREGATION_FIELD);
            fields(aggregation, Set.of(REVISION_FIELD, SERVERS_FIELD), Set.of(REVISION_FIELD, SERVERS_FIELD,
                    REFRESH_CONCURRENCY_FIELD, REFRESH_POLICY_FIELD));
            if (!aggregation.path(SERVERS_FIELD).isArray()) {
                throw new IllegalArgumentException("Expected MCP Server array");
            }
            List<Server> servers = new ArrayList<>();
            for (JsonNode server : aggregation.get(SERVERS_FIELD)) {
                fields(server, Set.of(NAME_FIELD, ENDPOINT_FIELD, CREDENTIAL_REF_FIELD, CREDENTIAL_VERSION_FIELD),
                        Set.of(NAME_FIELD, ENDPOINT_FIELD, CREDENTIAL_REF_FIELD, CREDENTIAL_VERSION_FIELD, PROTOCOL_PROFILE_FIELD));
                servers.add(new Server(text(server, NAME_FIELD), URI.create(text(server, ENDPOINT_FIELD)),
                        text(server, CREDENTIAL_REF_FIELD), text(server, CREDENTIAL_VERSION_FIELD),
                        server.has(PROTOCOL_PROFILE_FIELD) ? ProtocolProfile.parse(text(server, PROTOCOL_PROFILE_FIELD)) : ProtocolProfile.LEGACY_2025_06_18));
            }
            int concurrency = DEFAULT_REFRESH_CONCURRENCY;
            if (aggregation.has(REFRESH_CONCURRENCY_FIELD)) {
                concurrency = integer(aggregation, REFRESH_CONCURRENCY_FIELD);
            }
            return new AgentGatewayAggregationConfig(text(aggregation, REVISION_FIELD), servers, concurrency, parseRefreshPolicy(aggregation),
                    AgentGatewayAdmissionConfig.parse(root.get(ADMISSION_FIELD)));
        } catch (Exception error) {
            // Do not include raw config or a parse exception which could contain a supplied secret.
            throw new IllegalArgumentException("Invalid Agent Gateway aggregation configuration");
        }
    }

    private static AgentGatewayRefreshPolicy parseRefreshPolicy(final JsonNode aggregation) {
        if (!aggregation.has(REFRESH_POLICY_FIELD)) {
            return AgentGatewayRefreshPolicy.defaults();
        }
        JsonNode policy = aggregation.get(REFRESH_POLICY_FIELD);
        fields(policy, Set.of("refreshIntervalMs", "initialBackoffMs", "maxBackoffMs", "maxRetries"));
        return new AgentGatewayRefreshPolicy(
                Duration.ofMillis(integer(policy, "refreshIntervalMs")),
                Duration.ofMillis(integer(policy, "initialBackoffMs")),
                Duration.ofMillis(integer(policy, "maxBackoffMs")),
                integer(policy, "maxRetries"));
    }

    private static int integer(final JsonNode node, final String field) {
        JsonNode value = node.get(field);
        if (Objects.isNull(value) || !value.isIntegralNumber() || !value.canConvertToInt()) {
            throw new IllegalArgumentException("Expected configuration integer");
        }
        return value.intValue();
    }

    private static void fields(final JsonNode node, final Set<String> expected) {
        fields(node, expected, expected);
    }

    private static void fields(final JsonNode node, final Set<String> required, final Set<String> allowed) {
        if (Objects.isNull(node) || !node.isObject()) {
            throw new IllegalArgumentException("Expected configuration object");
        }
        Set<String> fields = new HashSet<>();
        node.fieldNames().forEachRemaining(fields::add);
        if (!fields.containsAll(required) || !allowed.containsAll(fields)) {
            throw new IllegalArgumentException("Unknown or missing configuration field");
        }
    }

    /**
     * Validate the agreed fixed-IP transport boundary at both Admin and gateway.
     * @param endpoint exact configured endpoint, never an Agent-supplied URL
     */
    public static void validateEndpoint(final URI endpoint) {
        if (Objects.isNull(endpoint) || Objects.isNull(endpoint.getHost()) || !literalIpv4(endpoint.getHost())
                || !("https".equals(endpoint.getScheme()) || "http".equals(endpoint.getScheme()) && "127.0.0.1".equals(endpoint.getHost()))
                || endpoint.getPort() < 1 || endpoint.getPort() > 65535 || Objects.nonNull(endpoint.getRawUserInfo())
                || Objects.nonNull(endpoint.getRawQuery()) || Objects.nonNull(endpoint.getRawFragment())
                || !endpoint.normalize().equals(endpoint) || !endpoint.getRawPath().matches("/(?:[A-Za-z0-9._~-]+/)*[A-Za-z0-9._~-]+")) {
            throw new IllegalArgumentException("Invalid fixed-IP MCP Server endpoint");
        }
        for (String part : endpoint.getRawPath().split("/")) {
            if (Set.of(".", "..").contains(part)) {
                throw new IllegalArgumentException("Ambiguous MCP endpoint");
            }
        }
    }

    private static boolean literalIpv4(final String host) {
        if (!host.matches("(?:0|[1-9][0-9]{0,2})(?:\\.(?:0|[1-9][0-9]{0,2})){3}")) {
            return false;
        }
        String[] parts = host.split("\\.");
        for (String part : parts) {
            if (Integer.parseInt(part) > 255) {
                return false;
            }
        }
        int first = Integer.parseInt(parts[0]);
        return first > 0 && first < 224 && !(first == 169 && "254".equals(parts[1]));
    }

    private static String text(final JsonNode node, final String field) {
        if (!node.path(field).isTextual()) {
            throw new IllegalArgumentException("Expected configuration string");
        }
        return node.get(field).textValue();
    }

    /** Outbound wire contract selected by the operator for one MCP server. */
    public enum ProtocolProfile {
        LEGACY_2025_06_18("legacy-2025-06-18", "2025-06-18"),
        NATIVE_2026_07_28("native-2026-07-28", "2026-07-28");

        private final String id;

        private final String version;

        ProtocolProfile(final String id, final String version) {
            this.id = id;
            this.version = version;
        }

        public String id() {
            return id;
        }

        public String version() {
            return version;
        }

        public static ProtocolProfile parse(final String value) {
            for (ProtocolProfile profile : values()) {
                if (profile.id.equals(value)) {
                    return profile;
                }
            }
            throw new IllegalArgumentException("Unknown MCP protocol profile");
        }
    }

    /** A remote target reference, containing no bearer token. */
    public record Server(String name, URI endpoint, String credentialRef, String credentialVersion, ProtocolProfile protocolProfile) {
        public Server(final String name, final URI endpoint, final String credentialRef, final String credentialVersion) {
            this(name, endpoint, credentialRef, credentialVersion, ProtocolProfile.LEGACY_2025_06_18);
        }

        public Server {
            if (Objects.isNull(protocolProfile) || Objects.isNull(name) || !name.matches(SERVER_NAME_PATTERN)) {
                throw new IllegalArgumentException("Invalid MCP Server target");
            }
            validateEndpoint(endpoint);
            if (Objects.isNull(credentialRef) || !credentialRef.matches("[A-Za-z0-9_./-]{1,96}") || credentialRef.contains("..")
                    || Objects.isNull(credentialVersion) || !credentialVersion.matches(SERVER_NAME_PATTERN)) {
                throw new IllegalArgumentException("Invalid service credential reference");
            }
        }
    }
}

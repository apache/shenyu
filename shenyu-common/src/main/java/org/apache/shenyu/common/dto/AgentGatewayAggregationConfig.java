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

    /** Legacy remote request budget, kept as the default for every existing configuration. */
    public static final int DEFAULT_REMOTE_REQUEST_BYTES = 8192;

    /** Legacy remote response budget, kept as the default for every existing configuration. */
    public static final int DEFAULT_REMOTE_RESPONSE_BYTES = 8192;

    /** Smallest configurable remote budget. */
    public static final int MIN_REMOTE_BYTES = 1024;

    /** Hard maximum for one remote request body, regardless of configuration. */
    public static final int MAX_REMOTE_REQUEST_BYTES = 65536;

    /** Hard maximum for one remote response body, independent of entry limits. */
    public static final int MAX_REMOTE_RESPONSE_BYTES = 1048576;

    /** Default to serial remote catalog discovery. */
    public static final int DEFAULT_REFRESH_CONCURRENCY = 1;

    /** Minimum supported number of concurrent refresh targets. */
    public static final int MIN_REFRESH_CONCURRENCY = 1;

    /** Hard upper bound on concurrent refresh targets. */
    public static final int MAX_REFRESH_CONCURRENCY = 8;

    /** Single rejection message for a remote payload budget, whatever the parsing layer. */
    private static final String INVALID_REMOTE_PAYLOAD_BUDGET = "Remote MCP payload budget outside the supported range";

    private static final int MAX_PORT = 65535;

    private static final int MAX_HOST_LENGTH = 253;

    private static final String UNSAFE_PATH_PATTERN = "/(?:[A-Za-z0-9._~-]+/)*[A-Za-z0-9._~-]+";

    private static final String ADMISSION_FIELD = "admission";

    private static final String PROTOCOL_PROFILE_FIELD = "protocolProfile";

    private static final String NAME_FIELD = "name";

    private static final String ENDPOINT_FIELD = "endpoint";

    private static final String CREDENTIAL_REF_FIELD = "credentialRef";

    private static final String CREDENTIAL_VERSION_FIELD = "credentialVersion";

    private static final String AGGREGATION_FIELD = "aggregation";

    private static final String SERVERS_FIELD = "servers";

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

    /**
     * Use default admission limits with a configured refresh policy.
     * @param revision trusted configuration revision
     * @param servers remote server references
     * @param refreshConcurrency bounded concurrent discovery targets
     * @param refreshPolicy catalog refresh timing
     */
    public AgentGatewayAggregationConfig(final String revision, final List<Server> servers, final int refreshConcurrency,
                                         final AgentGatewayRefreshPolicy refreshPolicy) {
        this(revision, servers, refreshConcurrency, refreshPolicy, DEFAULT_ADMISSION);
    }

    /**
     * Use default refresh settings with configured admission limits.
     * @param revision trusted configuration revision
     * @param servers remote server references
     * @param admission configured admission limits
     */
    public AgentGatewayAggregationConfig(final String revision, final List<Server> servers, final AgentGatewayAdmissionConfig admission) {
        this(revision, servers, DEFAULT_REFRESH_CONCURRENCY, AgentGatewayRefreshPolicy.defaults(), admission);
    }

    public AgentGatewayAggregationConfig {
        Objects.requireNonNull(admission, "admission");
        if (Objects.isNull(revision) || !revision.matches("[A-Za-z0-9_-]{1,48}")) {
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
            fields(aggregation, Set.of("revision", SERVERS_FIELD), Set.of("revision", SERVERS_FIELD, "refreshConcurrency", "refreshPolicy"));
            if (!aggregation.path(SERVERS_FIELD).isArray()) {
                throw new IllegalArgumentException("Expected MCP Server array");
            }
            List<Server> servers = new ArrayList<>();
            for (JsonNode server : aggregation.get(SERVERS_FIELD)) {
                fields(server, Set.of(NAME_FIELD, ENDPOINT_FIELD, CREDENTIAL_REF_FIELD, CREDENTIAL_VERSION_FIELD),
                        Set.of(NAME_FIELD, ENDPOINT_FIELD, CREDENTIAL_REF_FIELD, CREDENTIAL_VERSION_FIELD,
                                PROTOCOL_PROFILE_FIELD, "remoteRequestBytes", "remoteResponseBytes"));
                ProtocolProfile profile = server.has(PROTOCOL_PROFILE_FIELD)
                        ? ProtocolProfile.parse(text(server, PROTOCOL_PROFILE_FIELD)) : ProtocolProfile.LEGACY_2025_06_18;
                servers.add(new Server(text(server, NAME_FIELD), URI.create(text(server, ENDPOINT_FIELD)),
                        text(server, CREDENTIAL_REF_FIELD), text(server, CREDENTIAL_VERSION_FIELD), profile,
                        budget(server, "remoteRequestBytes", DEFAULT_REMOTE_REQUEST_BYTES),
                        budget(server, "remoteResponseBytes", DEFAULT_REMOTE_RESPONSE_BYTES)));
            }
            int concurrency = DEFAULT_REFRESH_CONCURRENCY;
            if (aggregation.has("refreshConcurrency")) {
                concurrency = integer(aggregation, "refreshConcurrency");
            }
            return new AgentGatewayAggregationConfig(text(aggregation, "revision"), servers, concurrency, parseRefreshPolicy(aggregation),
                    AgentGatewayAdmissionConfig.parse(root.get(ADMISSION_FIELD)));
        } catch (Exception error) {
            // Do not include raw config or a parse exception which could contain a supplied secret.
            throw new IllegalArgumentException("Invalid Agent Gateway aggregation configuration");
        }
    }

    private static AgentGatewayRefreshPolicy parseRefreshPolicy(final JsonNode aggregation) {
        if (!aggregation.has("refreshPolicy")) {
            return AgentGatewayRefreshPolicy.defaults();
        }
        JsonNode policy = aggregation.get("refreshPolicy");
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

    private static int budget(final JsonNode server, final String field, final int fallback) {
        JsonNode value = server.get(field);
        if (Objects.isNull(value)) {
            // Absent optional budget keeps the documented legacy default, never a shared maximum.
            return fallback;
        }
        if (!value.isIntegralNumber() || !value.canConvertToInt()) {
            throw new IllegalArgumentException(INVALID_REMOTE_PAYLOAD_BUDGET);
        }
        return value.intValue();
    }

    /**
     * Validate one remote payload budget pair, shared by Admin persistence and the gateway.
     * @param requestBytes configured remote request body budget
     * @param responseBytes configured remote response body budget
     */
    public static void validateRemotePayloadBudget(final int requestBytes, final int responseBytes) {
        if (requestBytes < MIN_REMOTE_BYTES || requestBytes > MAX_REMOTE_REQUEST_BYTES
                || responseBytes < MIN_REMOTE_BYTES || responseBytes > MAX_REMOTE_RESPONSE_BYTES) {
            throw new IllegalArgumentException(INVALID_REMOTE_PAYLOAD_BUDGET);
        }
    }

    /**
     * Validate a fixed IP or an explicitly controlled HTTPS hostname at Admin and gateway.
     * @param endpoint exact configured endpoint, never an Agent-supplied URL
     */
    public static void validateEndpoint(final URI endpoint) {
        if (Objects.isNull(endpoint) || Objects.isNull(endpoint.getHost())) {
            throw new IllegalArgumentException("Invalid MCP Server endpoint");
        }
        if (endpoint.getHost().matches("(?:0|[1-9][0-9]{0,2})(?:\\.(?:0|[1-9][0-9]{0,2})){3}")) {
            validateFixedEndpoint(endpoint);
            return;
        }
        validateHttpsHostnameEndpoint(endpoint);
    }

    /**
     * Validate the historical fixed-IP transport boundary.
     * @param endpoint exact configured endpoint, never an Agent-supplied URL
     */
    public static void validateFixedEndpoint(final URI endpoint) {
        if (missingHost(endpoint)) {
            throw new IllegalArgumentException("Invalid fixed-IP MCP Server endpoint");
        }
        if (!literalIpv4(endpoint.getHost()) || !fixedSchemeAllowed(endpoint) || invalidEndpointShape(endpoint)) {
            throw new IllegalArgumentException("Invalid fixed-IP MCP Server endpoint");
        }
        validatePath(endpoint);
    }

    /**
     * Validate an HTTPS hostname target without resolving or approving its address.
     * @param endpoint exact configured endpoint, never an Agent-supplied URL
     */
    public static void validateHttpsHostnameEndpoint(final URI endpoint) {
        validateHttpsHostnameShape(endpoint);
    }

    private static void validateHttpsHostnameShape(final URI endpoint) {
        if (missingHost(endpoint)) {
            throw new IllegalArgumentException("Invalid controlled HTTPS hostname endpoint");
        }
        if (!endpoint.getHost().matches("(?:[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?\\.){0,5}[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?")
                || endpoint.getHost().length() > MAX_HOST_LENGTH || !"https".equals(endpoint.getScheme()) || invalidEndpointShape(endpoint)) {
            throw new IllegalArgumentException("Invalid controlled HTTPS hostname endpoint");
        }
        validatePath(endpoint);
    }

    private static boolean missingHost(final URI endpoint) {
        return Objects.isNull(endpoint) || Objects.isNull(endpoint.getHost());
    }

    private static boolean fixedSchemeAllowed(final URI endpoint) {
        return "https".equals(endpoint.getScheme()) || "http".equals(endpoint.getScheme()) && "127.0.0.1".equals(endpoint.getHost());
    }

    private static boolean invalidEndpointShape(final URI endpoint) {
        return endpoint.getPort() < 1 || endpoint.getPort() > MAX_PORT || hasUriDecorations(endpoint) || !endpoint.normalize().equals(endpoint);
    }

    private static boolean hasUriDecorations(final URI endpoint) {
        return Objects.nonNull(endpoint.getRawUserInfo()) || Objects.nonNull(endpoint.getRawQuery()) || Objects.nonNull(endpoint.getRawFragment());
    }

    private static void validatePath(final URI endpoint) {
        if (Objects.isNull(endpoint.getRawPath()) || !endpoint.getRawPath().matches(UNSAFE_PATH_PATTERN)) {
            throw new IllegalArgumentException("Invalid MCP Server endpoint path");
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

    /** A remote target reference with immutable payload budgets and wire profile, containing no bearer token. */
    public record Server(String name, URI endpoint, String credentialRef, String credentialVersion,
                         ProtocolProfile protocolProfile, int remoteRequestBytes, int remoteResponseBytes) {

        /**
         * Target with an explicit wire profile and the legacy 8 KiB payload budgets.
         * @param name stable server name
         * @param endpoint exact configured endpoint
         * @param credentialRef service credential reference
         * @param credentialVersion service credential version
         * @param protocolProfile outbound wire contract
         */
        public Server(final String name, final URI endpoint, final String credentialRef, final String credentialVersion,
                      final ProtocolProfile protocolProfile) {
            this(name, endpoint, credentialRef, credentialVersion, protocolProfile,
                    DEFAULT_REMOTE_REQUEST_BYTES, DEFAULT_REMOTE_RESPONSE_BYTES);
        }

        /**
         * Target with explicit payload budgets on the legacy wire profile.
         * @param name stable server name
         * @param endpoint exact configured endpoint
         * @param credentialRef service credential reference
         * @param credentialVersion service credential version
         * @param remoteRequestBytes outbound request budget
         * @param remoteResponseBytes inbound response budget
         */
        public Server(final String name, final URI endpoint, final String credentialRef, final String credentialVersion,
                      final int remoteRequestBytes, final int remoteResponseBytes) {
            this(name, endpoint, credentialRef, credentialVersion, ProtocolProfile.LEGACY_2025_06_18,
                    remoteRequestBytes, remoteResponseBytes);
        }

        public Server {
            if (Objects.isNull(protocolProfile) || Objects.isNull(name) || !name.matches("[A-Za-z0-9_-]{1,48}")) {
                throw new IllegalArgumentException("Invalid MCP Server target");
            }
            validateEndpoint(endpoint);
            if (Objects.isNull(credentialRef) || !credentialRef.matches("[A-Za-z0-9_./-]{1,96}") || credentialRef.contains("..")
                    || Objects.isNull(credentialVersion) || !credentialVersion.matches("[A-Za-z0-9_-]{1,48}")) {
                throw new IllegalArgumentException("Invalid service credential reference");
            }
            validateRemotePayloadBudget(remoteRequestBytes, remoteResponseBytes);
        }

        /**
         * Legacy target without explicit budgets: the fixed 8 KiB transport limit is retained.
         * @param name stable server name
         * @param endpoint exact configured endpoint
         * @param credentialRef service credential reference
         * @param credentialVersion service credential version
         */
        public Server(final String name, final URI endpoint, final String credentialRef, final String credentialVersion) {
            this(name, endpoint, credentialRef, credentialVersion, DEFAULT_REMOTE_REQUEST_BYTES, DEFAULT_REMOTE_RESPONSE_BYTES);
        }
    }
}

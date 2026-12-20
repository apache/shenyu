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
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;

/** Strict, secret-free configuration shared by Admin and gateway. */
public record AgentGatewayAggregationConfig(String revision, List<Server> servers, AgentGatewayAdmissionConfig admission) {

    private static final int MAX_PORT = 65535;

    private static final int MAX_HOST_LENGTH = 253;

    private static final String UNSAFE_PATH_PATTERN = "/(?:[A-Za-z0-9._~-]+/)*[A-Za-z0-9._~-]+";

    private static final ObjectMapper JSON = new ObjectMapper().enable(JsonParser.Feature.STRICT_DUPLICATE_DETECTION)
            .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS);

    private static final AgentGatewayAdmissionConfig DEFAULT_ADMISSION = AgentGatewayAdmissionConfig.parse(null);

    public AgentGatewayAggregationConfig {
        if (Objects.isNull(revision) || !revision.matches("[A-Za-z0-9_-]{1,48}")) {
            throw new IllegalArgumentException("Invalid aggregation revision");
        }
        servers = List.copyOf(servers);
        if (servers.size() > 8 || servers.stream().map(Server::name).distinct().count() != servers.size()) {
            throw new IllegalArgumentException("Too many or duplicate MCP Servers");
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
            boolean hasAggregation = root.has("aggregation");
            Set<String> pluginFields = new HashSet<>(hasAggregation ? Set.of("aggregation") : Set.of());
            if (root.has("admission")) {
                pluginFields.add("admission");
            }
            fields(root, pluginFields);
            if (!hasAggregation) {
                return new AgentGatewayAggregationConfig("empty", List.of(),
                        AgentGatewayAdmissionConfig.parse(root.get("admission")));
            }
            JsonNode aggregation = root.get("aggregation");
            fields(aggregation, Set.of("revision", "servers"));
            if (!aggregation.path("servers").isArray()) {
                throw new IllegalArgumentException("Expected MCP Server array");
            }
            List<Server> servers = new ArrayList<>();
            for (JsonNode server : aggregation.get("servers")) {
                fields(server, server.has("protocolProfile")
                        ? Set.of("name", "endpoint", "credentialRef", "credentialVersion", "protocolProfile")
                        : Set.of("name", "endpoint", "credentialRef", "credentialVersion"));
                ProtocolProfile profile = server.has("protocolProfile")
                        ? ProtocolProfile.parse(text(server, "protocolProfile")) : ProtocolProfile.LEGACY_2025_06_18;
                servers.add(new Server(text(server, "name"), URI.create(text(server, "endpoint")),
                        text(server, "credentialRef"), text(server, "credentialVersion"), profile));
            }
            return new AgentGatewayAggregationConfig(text(aggregation, "revision"), servers,
                    AgentGatewayAdmissionConfig.parse(root.get("admission")));
        } catch (Exception error) {
            // Do not include raw config or a parse exception which could contain a supplied secret.
            throw new IllegalArgumentException("Invalid Agent Gateway aggregation configuration");
        }
    }

    private static void fields(final JsonNode node, final Set<String> expected) {
        if (Objects.isNull(node) || !node.isObject()) {
            throw new IllegalArgumentException("Expected configuration object");
        }
        Set<String> fields = new HashSet<>();
        node.fieldNames().forEachRemaining(fields::add);
        if (!fields.equals(expected)) {
            throw new IllegalArgumentException("Unknown or missing configuration field");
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

    /** A remote target reference, containing no bearer token. */
    public record Server(String name, URI endpoint, String credentialRef, String credentialVersion, ProtocolProfile protocolProfile) {

        public Server(final String name, final URI endpoint, final String credentialRef, final String credentialVersion) {
            this(name, endpoint, credentialRef, credentialVersion, ProtocolProfile.LEGACY_2025_06_18);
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
        }
    }
}

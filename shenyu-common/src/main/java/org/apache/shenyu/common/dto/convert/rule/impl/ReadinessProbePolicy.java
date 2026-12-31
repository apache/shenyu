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

package org.apache.shenyu.common.dto.convert.rule.impl;

import com.fasterxml.jackson.core.JsonParser;
import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.google.common.net.InetAddresses;
import com.google.gson.JsonElement;
import com.google.gson.JsonParseException;
import org.apache.shenyu.common.utils.GsonUtils;

import java.io.IOException;
import java.net.InetAddress;
import java.net.InetSocketAddress;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.regex.Pattern;

/** Operator-owned requirements for one selector's gateway-local readiness checks. */
public record ReadinessProbePolicy(Set<InetSocketAddress> targets, String probe, int intervalMillis, int timeoutMillis,
                                   int successThreshold, int failureThreshold, int concurrency, int maxBackoffMillis, int freshnessMillis) {

    public static final String CAPABILITY = "readinessProbe";

    public static final int SCHEDULER_TICK_MILLIS = 100;

    private static final ObjectMapper JSON = new ObjectMapper().enable(JsonParser.Feature.STRICT_DUPLICATE_DETECTION)
            .enable(DeserializationFeature.FAIL_ON_TRAILING_TOKENS);

    private static final String POLICIES = "readinessProbes";

    private static final Set<String> FIELDS = Set.of("selectorId", "targets", "probe", "intervalMillis", "timeoutMillis",
            "successThreshold", "failureThreshold", "concurrency", "maxBackoffMillis", "freshnessMillis");

    private static final String TYPE = "type";

    private static final Set<String> HTTP_FIELDS = Set.of(TYPE, "method", "path", "expectedStatus");

    private static final Pattern PATH = Pattern.compile("/(?:[a-zA-Z0-9_-]+(?:/[a-zA-Z0-9_-]+)*)?");

    private static final Pattern STATUS = Pattern.compile("2[0-9]{2}");

    private static final int MAX_SELECTORS = 16;

    private static final int MAX_TARGETS = 16;

    private static final int MAX_ID_LENGTH = 128;

    private static final int MAX_PATH_LENGTH = 200;

    private static final int MAX_PORT = 65535;

    private static final int MIN_INTERVAL_MILLIS = 1000;

    private static final int DEFAULT_INTERVAL_MILLIS = 5000;

    private static final int MAX_INTERVAL_MILLIS = 60000;

    private static final int MIN_TIMEOUT_MILLIS = 100;

    private static final int DEFAULT_TIMEOUT_MILLIS = 1000;

    private static final int MAX_TIMEOUT_MILLIS = 5000;

    private static final int MAX_THRESHOLD = 10;

    private static final int DEFAULT_BACKOFF_MILLIS = 30000;

    private static final int MAX_BACKOFF_MILLIS = 300000;

    private static final int DEFAULT_FRESHNESS_MILLIS = 15000;

    private static final int MAX_FRESHNESS_MILLIS = 600000;

    private static final int MAX_CONCURRENCY = 4;

    /**
     * Read the optional operator policy alongside existing Divide settings.
     * @param config plugin configuration JSON
     * @return immutable policies keyed by their selector IDs
     */
    public static Map<String, ReadinessProbePolicy> parse(final String config) {
        if (Objects.isNull(config) || config.isBlank()) {
            return Map.of();
        }
        try {
            if (!hasPolicy(config)) {
                return Map.of();
            }
            JsonNode entries = JSON.readTree(config).get(POLICIES);
            require(entries.isArray() && entries.size() <= MAX_SELECTORS);
            Map<String, ReadinessProbePolicy> parsed = new HashMap<>();
            for (JsonNode entry : entries) {
                require(entry.isObject());
                entry.fieldNames().forEachRemaining(key -> require(FIELDS.contains(key)));
                String selector = entry.path("selectorId").textValue();
                require(Objects.nonNull(selector) && !selector.isBlank() && selector.length() <= MAX_ID_LENGTH);
                require(Objects.isNull(parsed.putIfAbsent(selector, policy(entry))));
            }
            return Map.copyOf(parsed);
        } catch (IOException | JsonParseException | IllegalArgumentException ex) {
            throw new IllegalArgumentException("Invalid Divide readiness policy");
        }
    }

    private static boolean hasPolicy(final String config) {
        // The Kubernetes controllers use Gson's unquoted legacy field names. Apply the
        // strict schema only when the optional operator field is actually present.
        JsonElement root = GsonUtils.getInstance().fromJson(config, JsonElement.class);
        return Objects.nonNull(root) && root.isJsonObject() && root.getAsJsonObject().has(POLICIES);
    }

    private static ReadinessProbePolicy policy(final JsonNode entry) {
        JsonNode targets = entry.path("targets");
        require(targets.isArray() && !targets.isEmpty() && targets.size() <= MAX_TARGETS);
        Set<InetSocketAddress> endpoints = new HashSet<>();
        targets.forEach(node -> require(endpoints.add(address(node.textValue()))));
        JsonNode probe = entry.path("probe");
        require(probe.isObject());
        Map<String, String> fields = new HashMap<>();
        probe.fields().forEachRemaining(e -> fields.put(e.getKey(), e.getValue().textValue()));
        String declaration = descriptor(fields);
        int interval = number(entry, "intervalMillis", DEFAULT_INTERVAL_MILLIS, MIN_INTERVAL_MILLIS, MAX_INTERVAL_MILLIS);
        int timeout = number(entry, "timeoutMillis", DEFAULT_TIMEOUT_MILLIS, MIN_TIMEOUT_MILLIS, Math.min(interval, MAX_TIMEOUT_MILLIS));
        int successes = number(entry, "successThreshold", 2, 1, MAX_THRESHOLD);
        // A result expires at equality. The next probe is scheduled from completion of the previous one.
        int minFreshness = successes == 1 ? interval : interval + SCHEDULER_TICK_MILLIS + timeout + 1;
        return new ReadinessProbePolicy(Set.copyOf(endpoints), declaration, interval, timeout, successes,
                number(entry, "failureThreshold", 2, 1, MAX_THRESHOLD),
                number(entry, "concurrency", 1, 1, MAX_CONCURRENCY),
                number(entry, "maxBackoffMillis", Math.max(interval, DEFAULT_BACKOFF_MILLIS), interval, MAX_BACKOFF_MILLIS),
                number(entry, "freshnessMillis", Math.max(interval * 2, DEFAULT_FRESHNESS_MILLIS), minFreshness, MAX_FRESHNESS_MILLIS));
    }

    private static int number(final JsonNode entry, final String name, final int fallback, final int min, final int max) {
        if (!entry.has(name)) {
            return fallback;
        }
        JsonNode value = entry.get(name);
        require(value.isIntegralNumber() && value.canConvertToInt());
        int number = value.intValue();
        require(number >= min && number <= max);
        return number;
    }

    /**
     * Encode a supported registration capability without accepting credentials or a destination override.
     * @param declaration JSON object or null when the client does not advertise a capability
     * @return canonical scalar for discovery metadata, or null
     */
    public static String descriptor(final Map<String, String> declaration) {
        if (Objects.isNull(declaration)) {
            return null;
        }
        if (declaration.equals(Map.of(TYPE, "TCP"))) {
            return "TCP";
        }
        require(declaration.keySet().equals(HTTP_FIELDS) && "HTTP".equals(declaration.get(TYPE)));
        String method = declaration.get("method");
        String path = declaration.get("path");
        String status = declaration.get("expectedStatus");
        require("GET".equals(method) || "HEAD".equals(method));
        require(Objects.nonNull(path) && path.length() <= MAX_PATH_LENGTH && PATH.matcher(path).matches());
        require(Objects.nonNull(status) && STATUS.matcher(status).matches());
        return method + " " + path + " " + status;
    }

    /**
     * Parse a registered literal endpoint without DNS, accepting the unbracketed IPv6 spelling used in discovery.
     * @param target registered address and port
     * @return directly dialable socket address
     */
    public static InetSocketAddress address(final String target) {
        require(Objects.nonNull(target) && target.length() <= MAX_ID_LENGTH);
        int split = target.lastIndexOf(':');
        require(split > 0);
        String host = target.substring(0, split);
        if (host.startsWith("[") && host.endsWith("]")) {
            host = host.substring(1, host.length() - 1);
        }
        try {
            require(host.indexOf('%') < 0);
            InetAddress ip = InetAddresses.forString(host);
            int port = Integer.parseInt(target.substring(split + 1));
            require(port > 0 && port <= MAX_PORT);
            require(!ip.isAnyLocalAddress() && !ip.isMulticastAddress() && !ip.isLinkLocalAddress());
            return new InetSocketAddress(ip, port);
        } catch (IllegalArgumentException e) {
            throw new IllegalArgumentException("Invalid readiness endpoint");
        }
    }

    private static void require(final boolean valid) {
        if (!valid) {
            throw new IllegalArgumentException("Invalid readiness probe");
        }
    }
}

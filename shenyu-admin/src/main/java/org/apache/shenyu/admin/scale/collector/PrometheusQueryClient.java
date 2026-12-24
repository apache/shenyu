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

package org.apache.shenyu.admin.scale.collector;

import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import okhttp3.FormBody;
import okhttp3.HttpUrl;
import okhttp3.OkHttpClient;
import okhttp3.Request;
import okhttp3.Response;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.scale.config.PrometheusProperties;
import org.apache.shenyu.admin.scale.monitor.RateLimitedWarnLogger;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.IOException;
import java.time.Instant;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;
import java.util.concurrent.TimeUnit;

/**
 * Shared low-level Prometheus instant-query HTTP client, response parser, and RE2-safe matcher helper.
 */
public final class PrometheusQueryClient {

    public static final String RESULT_TYPE_SCALAR = "scalar";

    public static final String RESULT_TYPE_VECTOR = "vector";

    private static final Logger LOG = LoggerFactory.getLogger(PrometheusQueryClient.class);

    private static final int MAX_GET_QUERY_LENGTH = 2048;

    private static final double MILLIS_PER_SECOND = 1000.0;

    private static final String RE2_META_CHARS = ".+*?()|[]{}^$";

    private static final String PROMQL_INVALID_NAME_CHARS = "'\"`\r\n";

    private static final String QUERY_PATH = "api/v1/query";

    private static final String QUERY_PARAM = "query";

    private final PrometheusProperties prometheusProperties;

    private final OkHttpClient httpClient;

    private final ObjectMapper objectMapper;

    /**
     * Create a query client bound to the configured Prometheus endpoint.
     *
     * @param prometheusProperties Prometheus connection settings
     */
    public PrometheusQueryClient(final PrometheusProperties prometheusProperties) {
        this.prometheusProperties = Objects.requireNonNull(prometheusProperties, "prometheusProperties must not be null");
        final long requestCeilingMs = prometheusProperties.effectiveRequestTimeoutMs();
        this.httpClient = new OkHttpClient.Builder()
                .connectTimeout(boundedTimeout(prometheusProperties.effectiveConnectTimeoutMs(), requestCeilingMs), TimeUnit.MILLISECONDS)
                .readTimeout(boundedTimeout(prometheusProperties.effectiveReadTimeoutMs(), requestCeilingMs), TimeUnit.MILLISECONDS)
                .callTimeout(boundedTimeout(prometheusProperties.effectiveCallTimeoutMs(), requestCeilingMs), TimeUnit.MILLISECONDS)
                .build();
        this.objectMapper = new ObjectMapper();
    }

    private static long boundedTimeout(final long phaseTimeoutMs, final long requestCeilingMs) {
        return requestCeilingMs > 0L ? Math.min(phaseTimeoutMs, requestCeilingMs) : phaseTimeoutMs;
    }

    /**
     * Execute a Prometheus instant query, switching from GET to POST when the encoded URL exceeds 2048 characters.
     *
     * @param metricName logical metric name for logging
     * @param query formatted PromQL query
     * @return parsed JSON response body, or {@code null} on invalid URL, HTTP error, or parse failure
     */
    public JsonNode executeInstantQuery(final String metricName, final String query) {
        String rawUrl = prometheusProperties.getUrl();
        if (StringUtils.isBlank(rawUrl)) {
            LOG.warn("Prometheus URL is blank for metric: {}", metricName);
            return null;
        }
        HttpUrl baseUrl = HttpUrl.parse(rawUrl);
        if (Objects.isNull(baseUrl)) {
            LOG.error("Invalid Prometheus URL: {}", rawUrl);
            return null;
        }
        Request request = buildInstantQueryRequest(baseUrl, query);
        try (Response response = httpClient.newCall(request).execute()) {
            if (!response.isSuccessful() || Objects.isNull(response.body())) {
                LOG.error("Failed to fetch metrics from Prometheus for {}: {}", metricName, response.message());
                return null;
            }
            return objectMapper.readTree(response.body().string());
        } catch (IOException e) {
            LOG.error("Failed to get metric data for {}. cause: {}", metricName, e.getMessage());
            return null;
        }
    }

    /**
     * Execute a Prometheus instant query using rate-limited warning diagnostics on failure.
     *
     * @param metricName logical metric name for logging
     * @param query formatted PromQL query
     * @param warnLogger rate-limited warning logger
     * @param warnKey warning deduplication key
     * @return parsed JSON response body, or {@code null} on invalid URL, HTTP error, or parse failure
     */
    public JsonNode executeInstantQuery(final String metricName,
                                        final String query,
                                        final RateLimitedWarnLogger warnLogger,
                                        final String warnKey) {
        String rawUrl = prometheusProperties.getUrl();
        HttpUrl baseUrl = StringUtils.isBlank(rawUrl) ? null : HttpUrl.parse(rawUrl);
        if (Objects.isNull(baseUrl)) {
            warnLogger.warn(warnKey, "Invalid or blank Prometheus URL '{}' for metric {}", rawUrl, metricName);
            return null;
        }
        Request request = buildInstantQueryRequest(baseUrl, query);
        try (Response response = httpClient.newCall(request).execute()) {
            if (!response.isSuccessful() || Objects.isNull(response.body())) {
                warnLogger.warn(warnKey, "Failed to fetch metrics from Prometheus for {}: {}",
                        metricName, response.message());
                return null;
            }
            return objectMapper.readTree(response.body().string());
        } catch (IOException e) {
            warnLogger.warn(warnKey, "Failed to get metric data for {}. cause: {}", metricName, e.getMessage());
            return null;
        }
    }

    /**
     * Check whether a parsed Prometheus JSON envelope reports {@code "status": "success"}.
     *
     * @param jsonNode parsed response envelope
     * @return true when status is success
     */
    public static boolean isSuccessStatus(final JsonNode jsonNode) {
        JsonNode statusNode = Objects.nonNull(jsonNode) ? jsonNode.get("status") : null;
        return Objects.nonNull(statusNode) && "success".equals(statusNode.asText());
    }

    /**
     * Detect non-empty Prometheus {@code warnings} array on a response envelope.
     *
     * @param jsonNode parsed response envelope
     * @return true when at least one warning is present
     */
    public static boolean hasWarnings(final JsonNode jsonNode) {
        JsonNode warningsNode = Objects.nonNull(jsonNode) ? jsonNode.get("warnings") : null;
        return Objects.nonNull(warningsNode) && warningsNode.isArray() && !warningsNode.isEmpty();
    }

    /**
     * Validate and parse a Prometheus {@code [timestamp, value]} sample tuple.
     *
     * @param metricName logical metric name for diagnostics
     * @param valueNode JSON array containing timestamp and value elements
     * @param requireTimestamp whether null or non-finite timestamps must be rejected
     * @param requireNonNegative whether negative values must be rejected
     * @return parsed sample, or {@code null} when malformed or violating constraints
     */
    public static ParsedSample parseSampleTuple(final String metricName,
                                                final JsonNode valueNode,
                                                final boolean requireTimestamp,
                                                final boolean requireNonNegative) {
        if (Objects.isNull(valueNode) || !valueNode.isArray() || valueNode.size() < 2) {
            LOG.error("Invalid metric data format for: {}", metricName);
            return null;
        }
        try {
            Instant sampleTime = parseSampleTime(valueNode.get(0));
            if (Objects.isNull(sampleTime) && requireTimestamp) {
                LOG.warn("Missing Prometheus sample timestamp for metric: {}", metricName);
                return null;
            }
            Double value = parseFiniteValue(metricName, valueNode.get(1), requireNonNegative);
            return Objects.nonNull(value) ? new ParsedSample(sampleTime, value) : null;
        } catch (NumberFormatException e) {
            LOG.error("Failed to parse metric value for: {}", metricName);
            return null;
        }
    }

    /**
     * Check whether a Kubernetes resource name is non-blank and safe to interpolate into single- or double-quoted PromQL.
     *
     * @param name resource name
     * @return true when safe
     */
    public static boolean isSafeResourceName(final String name) {
        if (StringUtils.isBlank(name)) {
            return false;
        }
        for (int i = 0; i < name.length(); i++) {
            if (PROMQL_INVALID_NAME_CHARS.indexOf(name.charAt(i)) >= 0) {
                return false;
            }
        }
        return true;
    }

    /**
     * Escape a literal string for use inside a quoted PromQL RE2 regex matcher.
     *
     * @param literal raw resource name
     * @return RE2-escaped literal
     */
    public static String escapePromQlRegex(final String literal) {
        StringBuilder sb = new StringBuilder(literal.length() * 2);
        for (int i = 0; i < literal.length(); i++) {
            char ch = literal.charAt(i);
            if (ch == '\\') {
                sb.append("\\\\\\\\");
            } else if (RE2_META_CHARS.indexOf(ch) >= 0) {
                sb.append("\\\\").append(ch);
            } else {
                sb.append(ch);
            }
        }
        return sb.toString();
    }

    /**
     * Build a sorted, RE2-escaped alternation matching exactly the supplied Pod names.
     *
     * @param podNames expected Pod names
     * @return alternation string, or {@code null} when {@code podNames} is empty or contains an unsafe name
     */
    public static String joinEscapedPodNames(final Set<String> podNames) {
        if (Objects.isNull(podNames) || podNames.isEmpty()) {
            return null;
        }
        Set<String> sorted = new TreeSet<>();
        for (String podName : podNames) {
            if (!isSafeResourceName(podName)) {
                return null;
            }
            sorted.add(podName);
        }
        List<String> escaped = new ArrayList<>(sorted.size());
        for (String podName : sorted) {
            escaped.add(escapePromQlRegex(podName));
        }
        return String.join("|", escaped);
    }

    private static Request buildInstantQueryRequest(final HttpUrl baseUrl, final String query) {
        HttpUrl endpointUrl = baseUrl.newBuilder()
                .addPathSegments(QUERY_PATH)
                .build();
        HttpUrl getUrl = endpointUrl.newBuilder().setQueryParameter(QUERY_PARAM, query).build();
        if (getUrl.toString().length() > MAX_GET_QUERY_LENGTH) {
            return new Request.Builder()
                    .url(endpointUrl)
                    .post(new FormBody.Builder().add(QUERY_PARAM, query).build())
                    .build();
        }
        return new Request.Builder()
                .url(getUrl)
                .get()
                .build();
    }

    private static Double parseFiniteValue(final String metricName,
                                           final JsonNode rawValueNode,
                                           final boolean requireNonNegative) {
        if (Objects.isNull(rawValueNode) || (!rawValueNode.isNumber() && !rawValueNode.isTextual())) {
            LOG.error("Invalid metric value node for: {}", metricName);
            return null;
        }
        double value = Double.parseDouble(rawValueNode.asText());
        if (!Double.isFinite(value)) {
            LOG.warn("Non-finite metric value {} for: {}", value, metricName);
            return null;
        }
        if (requireNonNegative && value < 0.0D) {
            LOG.warn("Negative metric value {} for: {}", value, metricName);
            return null;
        }
        return value;
    }

    private static Instant parseSampleTime(final JsonNode timestampNode) {
        if (Objects.isNull(timestampNode) || timestampNode.isNull()) {
            return null;
        }
        if (!timestampNode.isNumber() && !timestampNode.isTextual()) {
            throw new NumberFormatException("Invalid Prometheus timestamp node type");
        }
        double epochSeconds = timestampNode.isNumber()
                ? timestampNode.asDouble()
                : Double.parseDouble(timestampNode.asText());
        if (!Double.isFinite(epochSeconds)) {
            return null;
        }
        return Instant.ofEpochMilli(Math.round(epochSeconds * MILLIS_PER_SECOND));
    }

    /**
     * Parsed Prometheus instant-query sample tuple.
     *
     * @param sampleTime sample timestamp, or {@code null} when omitted and allowed
     * @param value finite numeric sample value
     */
    public record ParsedSample(Instant sampleTime, double value) {
    }
}

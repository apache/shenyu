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
import org.apache.shenyu.admin.config.properties.DeploymentProperties;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.collector.provider.MetricsProvider;
import org.apache.shenyu.admin.scale.config.PrometheusProperties;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery.LookupStatus;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery.PodSnapshot;
import org.apache.shenyu.admin.scale.monitor.RateLimitedWarnLogger;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

import java.io.IOException;
import java.time.Clock;
import java.time.Instant;
import java.util.ArrayList;
import java.util.IllegalFormatException;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.regex.Pattern;

/**
 * Fetches and validates scalar/single-series Prometheus instant query results for scaling rules.
 */
@Component
public class PrometheusMetricsProvider implements MetricsProvider {

    private static final Logger LOG = LoggerFactory.getLogger(PrometheusMetricsProvider.class);

    private static final double MILLIS_PER_SECOND = 1000.0;

    private static final int MAX_UNTRUNCATED_DEPLOYMENT_NAME_LENGTH = 46;

    private static final int MAX_GENERATED_POD_PREFIX_LENGTH = 58;

    private static final int MAX_GET_QUERY_LENGTH = 2048;

    private static final String DEPLOYMENT_POD_SUFFIX_REGEX = "-[a-z0-9]{1,10}-[a-z0-9]{5}";

    private static final String RE2_META_CHARS = ".+*?()|[]{}^$";

    private static final String WARN_KEY_TRUNCATION_FALLBACK = "truncation-fallback";

    private static final String WARN_KEY_INVALID_TEMPLATE = "invalid-template";

    private static final String WARN_KEY_INVALID_RESOURCE_NAME = "invalid-resource-name";

    private static final String POD_MATCHER_PLACEHOLDER = "%3$s";

    private static final String PROMQL_INVALID_NAME_CHARS = "'\"`\r\n";

    private static final String RESULT_TYPE_SCALAR = "scalar";

    private static final String RESULT_TYPE_VECTOR = "vector";

    private static final Pattern UNINDEXED_OR_RELATIVE_SPECIFIER_PATTERN = Pattern.compile("%(?!n|\\d+\\$)");

    private final PrometheusProperties prometheusProperties;

    private final DeploymentProperties deploymentProperties;

    private final ScaleProperties scaleProperties;

    private final DeploymentPodDiscovery podDiscovery;

    private final RateLimitedWarnLogger warnLogger;

    private final OkHttpClient httpClient;

    private final ObjectMapper objectMapper;

    @Autowired
    public PrometheusMetricsProvider(final PrometheusProperties prometheusProperties,
                                     final DeploymentProperties deploymentProperties,
                                     final ScaleProperties scaleProperties,
                                     final DeploymentPodDiscovery podDiscovery) {
        this(prometheusProperties, deploymentProperties, scaleProperties, podDiscovery, Clock.systemUTC());
    }

    PrometheusMetricsProvider(final PrometheusProperties prometheusProperties,
                              final DeploymentProperties deploymentProperties,
                              final ScaleProperties scaleProperties,
                              final DeploymentPodDiscovery podDiscovery,
                              final Clock clock) {
        this.prometheusProperties = prometheusProperties;
        this.deploymentProperties = deploymentProperties;
        this.scaleProperties = Objects.requireNonNull(scaleProperties, "scaleProperties must not be null");
        this.podDiscovery = Objects.requireNonNull(podDiscovery, "podDiscovery must not be null");
        this.warnLogger = new RateLimitedWarnLogger(
                LOG, Objects.nonNull(clock) ? clock : Clock.systemUTC(), RateLimitedWarnLogger.DEFAULT_WARN_INTERVAL);
        this.httpClient = new OkHttpClient();
        this.objectMapper = new ObjectMapper();
    }

    @Override
    public MetricData getMetricData(final String metricName) {
        Map<String, String> queries = prometheusProperties.getQueries();
        String queryTemplate = Objects.nonNull(queries) ? queries.get(metricName) : null;
        if (StringUtils.isBlank(queryTemplate) || StringUtils.isBlank(prometheusProperties.getUrl())) {
            LOG.warn("Prometheus URL or query template is blank for metric: {}", metricName);
            return null;
        }
        String query = formatQuery(metricName, queryTemplate);
        if (Objects.isNull(query)) {
            return null;
        }
        HttpUrl baseUrl = HttpUrl.parse(prometheusProperties.getUrl());
        if (Objects.isNull(baseUrl)) {
            LOG.error("Invalid Prometheus URL: {}", prometheusProperties.getUrl());
            return null;
        }
        HttpUrl endpointUrl = baseUrl.newBuilder()
                .addPathSegments("api/v1/query")
                .build();
        HttpUrl getUrl = endpointUrl.newBuilder().setQueryParameter("query", query).build();
        Request request = getUrl.toString().length() > MAX_GET_QUERY_LENGTH
                ? new Request.Builder()
                        .url(endpointUrl)
                        .post(new FormBody.Builder().add("query", query).build())
                        .build()
                : new Request.Builder()
                        .url(getUrl)
                        .get()
                        .build();
        try (Response response = httpClient.newCall(request).execute()) {
            if (!response.isSuccessful() || Objects.isNull(response.body())) {
                LOG.error("Failed to fetch metrics from Prometheus for {}: {}", metricName, response.message());
                return null;
            }
            JsonNode jsonNode = objectMapper.readTree(response.body().string());
            return parseMetricData(metricName, jsonNode);
        } catch (IOException e) {
            LOG.error("Failed to get metric data for {}. cause: {}", metricName, e.getMessage());
            return null;
        }
    }

    private String formatQuery(final String metricName, final String queryTemplate) {
        String namespace = deploymentProperties.getNamespace();
        String deploymentName = deploymentProperties.getName();
        String stripped = queryTemplate.replace("%%", "");
        if (!stripped.contains(POD_MATCHER_PLACEHOLDER)) {
            return applyFormat(metricName, queryTemplate, namespace, deploymentName);
        }
        if (UNINDEXED_OR_RELATIVE_SPECIFIER_PATTERN.matcher(stripped).find()) {
            warnLogger.warn(WARN_KEY_INVALID_TEMPLATE,
                    "PromQL template for metric {} mixes %3$s with unindexed or relative format specifiers; use explicit %1$s/%2$s/%3$s",
                    metricName);
            return null;
        }
        String resolvedPodRegex = resolvePodMatcher(metricName, deploymentName);
        if (Objects.isNull(resolvedPodRegex)) {
            return null;
        }
        return applyFormat(metricName, queryTemplate, namespace, deploymentName, resolvedPodRegex);
    }

    private String resolvePodMatcher(final String metricName, final String deploymentName) {
        if (!isSafeResourceName(deploymentName)) {
            warnLogger.warn(WARN_KEY_INVALID_RESOURCE_NAME,
                    "Invalid Kubernetes Deployment name for metric {}; skipping metric", metricName);
            return null;
        }
        if (deploymentName.length() <= MAX_UNTRUNCATED_DEPLOYMENT_NAME_LENGTH) {
            return escapePromQlRegex(deploymentName) + DEPLOYMENT_POD_SUFFIX_REGEX;
        }
        PodSnapshot snapshot = podDiscovery.listActivePodsForQuery();
        if (snapshot.status() == LookupStatus.OK) {
            warnLogger.clear(WARN_KEY_TRUNCATION_FALLBACK);
            if (snapshot.activePodNames().isEmpty()) {
                LOG.info("Target Deployment {}/{} has zero non-terminal owned Pods; skipping rule metric {}",
                        deploymentProperties.getNamespace(), deploymentName, metricName);
                return null;
            }
            return joinEscapedPodNames(metricName, snapshot.activePodNames());
        }
        warnLogger.warn(WARN_KEY_TRUNCATION_FALLBACK,
                "Deployment name '{}' exceeds {} characters and Pod discovery is unavailable for {}/{} (ensure pods/list RBAC); "
                        + "falling back to prefix PromQL matcher for metric {}",
                deploymentName, MAX_UNTRUNCATED_DEPLOYMENT_NAME_LENGTH,
                deploymentProperties.getNamespace(), deploymentName, metricName);
        String survivingPrefix = deploymentName.length() > MAX_GENERATED_POD_PREFIX_LENGTH
                ? deploymentName.substring(0, MAX_GENERATED_POD_PREFIX_LENGTH)
                : deploymentName;
        return escapePromQlRegex(survivingPrefix) + ".*";
    }

    private String joinEscapedPodNames(final String metricName, final Set<String> podNames) {
        List<String> escaped = new ArrayList<>(podNames.size());
        for (String podName : podNames) {
            if (!isSafeResourceName(podName)) {
                warnLogger.warn(WARN_KEY_INVALID_RESOURCE_NAME,
                        "Invalid Kubernetes Pod name encountered for metric {}; skipping metric", metricName);
                return null;
            }
            escaped.add(escapePromQlRegex(podName));
        }
        return String.join("|", escaped);
    }

    private static boolean isSafeResourceName(final String name) {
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

    private static String escapePromQlRegex(final String literal) {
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

    private String applyFormat(final String metricName, final String template, final Object... args) {
        try {
            return String.format(template, args);
        } catch (IllegalFormatException e) {
            warnLogger.warn(WARN_KEY_INVALID_TEMPLATE,
                    "Invalid PromQL format template for metric {}: {}", metricName, e.getMessage());
            return null;
        }
    }

    private MetricData parseMetricData(final String metricName, final JsonNode jsonNode) {
        JsonNode statusNode = jsonNode.get("status");
        if (Objects.isNull(statusNode) || !"success".equals(statusNode.asText())) {
            LOG.error("Failed to fetch metric: {}", metricName);
            return null;
        }
        JsonNode valueNode = extractSingleValuePair(metricName, jsonNode.path("data"));
        if (Objects.isNull(valueNode) || !valueNode.isArray() || valueNode.size() < 2) {
            LOG.error("Invalid metric data format for: {}", metricName);
            return null;
        }
        boolean warned = hasWarnings(metricName, jsonNode);
        return buildMetricData(metricName, valueNode, warned);
    }

    private static boolean hasWarnings(final String metricName, final JsonNode jsonNode) {
        JsonNode warningsNode = jsonNode.get("warnings");
        if (Objects.nonNull(warningsNode) && warningsNode.isArray() && !warningsNode.isEmpty()) {
            LOG.warn("Prometheus returned warnings for metric {}: {}; treating sample as degraded (blocks scale-down)",
                    metricName, warningsNode);
            return true;
        }
        return false;
    }

    private MetricData buildMetricData(final String metricName, final JsonNode valueNode, final boolean warned) {
        try {
            Instant sampleTime = parseSampleTime(valueNode.get(0));
            if (Objects.isNull(sampleTime) && scaleProperties.getMaxMetricStalenessMs() > 0L) {
                LOG.warn("Missing Prometheus sample timestamp for metric: {}", metricName);
                return null;
            }
            JsonNode rawValueNode = valueNode.get(1);
            if (Objects.isNull(rawValueNode) || (!rawValueNode.isNumber() && !rawValueNode.isTextual())) {
                LOG.error("Invalid metric value node for: {}", metricName);
                return null;
            }
            double value = Double.parseDouble(rawValueNode.asText());
            if (!Double.isFinite(value)) {
                LOG.warn("Non-finite metric value {} for: {}", value, metricName);
                return null;
            }
            return new MetricData(metricName, value, sampleTime, warned);
        } catch (NumberFormatException e) {
            LOG.error("Failed to parse metric value for: {}", metricName);
            return null;
        }
    }

    private static JsonNode extractSingleValuePair(final String metricName, final JsonNode dataObject) {
        JsonNode resultNode = dataObject.path("result");
        if (!resultNode.isArray() || resultNode.isEmpty()) {
            LOG.warn("No data found for metric: {}", metricName);
            return null;
        }
        String resultType = dataObject.path("resultType").asText("");
        if (RESULT_TYPE_SCALAR.equals(resultType)) {
            return resultNode;
        }
        if (!resultType.isEmpty() && !RESULT_TYPE_VECTOR.equals(resultType)) {
            LOG.warn("Unsupported Prometheus resultType '{}' for metric: {}", resultType, metricName);
            return null;
        }
        if (resultNode.size() > 1) {
            LOG.warn("Ambiguous multi-series Prometheus response (size={}) for metric {}; expected a single aggregated series",
                    resultNode.size(), metricName);
            return null;
        }
        return resultNode.get(0).get("value");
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
}

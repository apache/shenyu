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
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.config.properties.DeploymentProperties;
import org.apache.shenyu.admin.scale.collector.PrometheusQueryClient.ParsedSample;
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

import java.time.Clock;
import java.util.IllegalFormatException;
import java.util.Map;
import java.util.Objects;
import java.util.regex.Pattern;

/**
 * Fetches and validates scalar/single-series Prometheus instant query results for scaling rules.
 */
@Component
public class PrometheusMetricsProvider implements MetricsProvider {

    private static final Logger LOG = LoggerFactory.getLogger(PrometheusMetricsProvider.class);

    private static final int MAX_UNTRUNCATED_DEPLOYMENT_NAME_LENGTH = 46;

    private static final int MAX_GENERATED_POD_PREFIX_LENGTH = 58;

    private static final String DEPLOYMENT_POD_SUFFIX_REGEX = "-[a-z0-9]{1,10}-[a-z0-9]{5}";

    private static final String WARN_KEY_TRUNCATION_FALLBACK = "truncation-fallback";

    private static final String WARN_KEY_INVALID_TEMPLATE = "invalid-template";

    private static final String WARN_KEY_INVALID_RESOURCE_NAME = "invalid-resource-name";

    private static final String WARN_KEY_BLANK_URL = "blank-prometheus-url";

    private static final String POD_MATCHER_PLACEHOLDER = "%3$s";

    private static final Pattern UNINDEXED_OR_RELATIVE_SPECIFIER_PATTERN = Pattern.compile("%(?!n|\\d+\\$)");

    private final PrometheusProperties prometheusProperties;

    private final DeploymentProperties deploymentProperties;

    private final ScaleProperties scaleProperties;

    private final DeploymentPodDiscovery podDiscovery;

    private final RateLimitedWarnLogger warnLogger;

    private final PrometheusQueryClient queryClient;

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
        this.queryClient = new PrometheusQueryClient(prometheusProperties);
    }

    @Override
    public MetricData getMetricData(final String metricName) {
        Map<String, String> queries = prometheusProperties.getQueries();
        String queryTemplate = Objects.nonNull(queries) ? queries.get(metricName) : null;
        if (StringUtils.isBlank(queryTemplate) || StringUtils.isBlank(prometheusProperties.getUrl())) {
            LOG.warn("Prometheus URL or query template is blank for metric: {}", metricName);
            return null;
        }
        return executeConfiguredQuery(metricName, queryTemplate, false);
    }

    /**
     * Execute the configured companion source-age probe for {@code metricName}, returning the
     * oldest source sample age in seconds.
     *
     * @param metricName logical rule metric name
     * @return single non-negative probe sample, or {@code null} when unconfigured, blank URL, failed, or invalid
     */
    public MetricData getSourceFreshnessAgeSeconds(final String metricName) {
        Map<String, String> probes = prometheusProperties.getFreshnessQueries();
        String probeTemplate = Objects.nonNull(probes) ? probes.get(metricName) : null;
        if (StringUtils.isBlank(probeTemplate)) {
            return null;
        }
        if (StringUtils.isBlank(prometheusProperties.getUrl())) {
            warnLogger.warn(WARN_KEY_BLANK_URL,
                    "Prometheus URL is blank for freshness probe metric: {}", metricName);
            return null;
        }
        warnLogger.clear(WARN_KEY_BLANK_URL);
        return executeConfiguredQuery(metricName, probeTemplate, true);
    }

    private MetricData executeConfiguredQuery(final String metricName,
                                              final String queryTemplate,
                                              final boolean requireNonNegative) {
        String query = formatQuery(metricName, queryTemplate);
        if (Objects.isNull(query)) {
            return null;
        }
        JsonNode jsonNode = queryClient.executeInstantQuery(metricName, query);
        return Objects.nonNull(jsonNode) ? parseMetricData(metricName, jsonNode, requireNonNegative) : null;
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
        if (!PrometheusQueryClient.isSafeResourceName(deploymentName)) {
            warnLogger.warn(WARN_KEY_INVALID_RESOURCE_NAME,
                    "Invalid Kubernetes Deployment name for metric {}; skipping metric", metricName);
            return null;
        }
        if (deploymentName.length() <= MAX_UNTRUNCATED_DEPLOYMENT_NAME_LENGTH) {
            return PrometheusQueryClient.escapePromQlRegex(deploymentName) + DEPLOYMENT_POD_SUFFIX_REGEX;
        }
        PodSnapshot snapshot = podDiscovery.listActivePodsForQuery();
        if (snapshot.status() == LookupStatus.OK) {
            warnLogger.clear(WARN_KEY_TRUNCATION_FALLBACK);
            if (snapshot.activePodNames().isEmpty()) {
                LOG.info("Target Deployment {}/{} has zero non-terminal owned Pods; skipping rule metric {}",
                        deploymentProperties.getNamespace(), deploymentName, metricName);
                return null;
            }
            String joined = PrometheusQueryClient.joinEscapedPodNames(snapshot.activePodNames());
            if (Objects.isNull(joined)) {
                warnLogger.warn(WARN_KEY_INVALID_RESOURCE_NAME,
                        "Invalid Kubernetes Pod name encountered for metric {}; skipping metric", metricName);
            }
            return joined;
        }
        warnLogger.warn(WARN_KEY_TRUNCATION_FALLBACK,
                "Deployment name '{}' exceeds {} characters and Pod discovery is unavailable for {}/{} (ensure pods/list RBAC); "
                        + "falling back to prefix PromQL matcher for metric {}",
                deploymentName, MAX_UNTRUNCATED_DEPLOYMENT_NAME_LENGTH,
                deploymentProperties.getNamespace(), deploymentName, metricName);
        String survivingPrefix = deploymentName.length() > MAX_GENERATED_POD_PREFIX_LENGTH
                ? deploymentName.substring(0, MAX_GENERATED_POD_PREFIX_LENGTH)
                : deploymentName;
        return PrometheusQueryClient.escapePromQlRegex(survivingPrefix) + ".*";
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

    private MetricData parseMetricData(final String metricName,
                                       final JsonNode jsonNode,
                                       final boolean requireNonNegative) {
        if (!PrometheusQueryClient.isSuccessStatus(jsonNode)) {
            LOG.error("Failed to fetch metric: {}", metricName);
            return null;
        }
        JsonNode valueNode = extractSingleValuePair(metricName, jsonNode.path("data"));
        if (Objects.isNull(valueNode)) {
            LOG.error("Invalid metric data format for: {}", metricName);
            return null;
        }
        boolean warned = PrometheusQueryClient.hasWarnings(jsonNode);
        if (warned) {
            LOG.warn("Prometheus returned warnings for metric {}: {}; treating sample as degraded (blocks scale-down)",
                    metricName, jsonNode.get("warnings"));
        }
        boolean requireTimestamp = scaleProperties.getMaxMetricStalenessMs() > 0L;
        ParsedSample sample = PrometheusQueryClient.parseSampleTuple(
                metricName, valueNode, requireTimestamp, requireNonNegative);
        return Objects.nonNull(sample)
                ? new MetricData(metricName, sample.value(), sample.sampleTime(), warned)
                : null;
    }

    private static JsonNode extractSingleValuePair(final String metricName, final JsonNode dataObject) {
        JsonNode resultNode = dataObject.path("result");
        if (!resultNode.isArray() || resultNode.isEmpty()) {
            LOG.warn("No data found for metric: {}", metricName);
            return null;
        }
        String resultType = dataObject.path("resultType").asText("");
        if (PrometheusQueryClient.RESULT_TYPE_SCALAR.equals(resultType)) {
            return resultNode;
        }
        if (!resultType.isEmpty() && !PrometheusQueryClient.RESULT_TYPE_VECTOR.equals(resultType)) {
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
}

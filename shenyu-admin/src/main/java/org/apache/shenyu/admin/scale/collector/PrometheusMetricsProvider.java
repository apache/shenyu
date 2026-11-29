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
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

import java.io.IOException;
import java.time.Clock;
import java.time.Instant;
import java.util.IllegalFormatException;
import java.util.Map;
import java.util.Objects;

@Component
public class PrometheusMetricsProvider implements MetricsProvider {

    private static final Logger LOG = LoggerFactory.getLogger(PrometheusMetricsProvider.class);

    private static final double MILLIS_PER_SECOND = 1000.0;

    private final PrometheusProperties prometheusProperties;

    private final DeploymentProperties deploymentProperties;

    private final ScaleProperties scaleProperties;

    private final Clock clock;

    private final OkHttpClient httpClient;

    private final ObjectMapper objectMapper;

    public PrometheusMetricsProvider(final PrometheusProperties prometheusProperties,
                                     final DeploymentProperties deploymentProperties) {
        this(prometheusProperties, deploymentProperties, null, Clock.systemUTC());
    }

    @Autowired
    public PrometheusMetricsProvider(final PrometheusProperties prometheusProperties,
                                     final DeploymentProperties deploymentProperties,
                                     final ObjectProvider<ScaleProperties> scalePropertiesProvider) {
        this(prometheusProperties, deploymentProperties, scalePropertiesProvider.getIfAvailable(), Clock.systemUTC());
    }

    PrometheusMetricsProvider(final PrometheusProperties prometheusProperties,
                              final DeploymentProperties deploymentProperties,
                              final ScaleProperties scaleProperties,
                              final Clock clock) {
        this.prometheusProperties = prometheusProperties;
        this.deploymentProperties = deploymentProperties;
        this.scaleProperties = scaleProperties;
        this.clock = Objects.nonNull(clock) ? clock : Clock.systemUTC();
        this.httpClient = new OkHttpClient();
        this.objectMapper = new ObjectMapper();
    }

    @Override
    public MetricData getMetricData(final String metricName) {
        Map<String, String> queries = prometheusProperties.getQueries();
        String queryTemplate = Objects.nonNull(queries) ? queries.get(metricName) : null;
        if (StringUtils.isBlank(queryTemplate)) {
            LOG.error("No query template found for metric: {}", metricName);
            return null;
        }
        return getMetricDataByQuery(metricName, queryTemplate);
    }

    /**
     * Execute an explicit PromQL template (supporting 0, 1, or 2 {@code %s} placeholders
     * for {@code namespace} and {@code deploymentName}) and enforce sample staleness when configured.
     *
     * @param metricName logical metric name
     * @param queryTemplate PromQL template
     * @return fresh metric sample, or {@code null} on error, empty result, or stale sample
     */
    public MetricData getMetricDataByQuery(final String metricName, final String queryTemplate) {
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
        HttpUrl queryUrl = baseUrl.newBuilder()
                .addPathSegments("api/v1/query")
                .setQueryParameter("query", query)
                .build();
        Request request = new Request.Builder().url(queryUrl).get().build();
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
        try {
            return String.format(queryTemplate, deploymentProperties.getNamespace(), deploymentProperties.getName());
        } catch (IllegalFormatException e) {
            LOG.error("Invalid PromQL format template for metric {}: {}", metricName, e.getMessage());
            return null;
        }
    }

    private MetricData parseMetricData(final String metricName, final JsonNode jsonNode) {
        JsonNode statusNode = jsonNode.get("status");
        if (Objects.isNull(statusNode) || !"success".equals(statusNode.asText())) {
            LOG.error("Failed to fetch metric: {}", metricName);
            return null;
        }
        JsonNode dataNode = jsonNode.path("data").path("result");
        if (!dataNode.isArray() || dataNode.isEmpty()) {
            LOG.warn("No data found for metric: {}", metricName);
            return null;
        }
        JsonNode valueNode = dataNode.get(0).get("value");
        if (Objects.isNull(valueNode) || valueNode.size() < 2) {
            LOG.error("Invalid metric data format for: {}", metricName);
            return null;
        }
        try {
            Instant sampleTime = parseSampleTime(valueNode.get(0));
            if (isStaleSample(metricName, sampleTime)) {
                return null;
            }
            double value = Double.parseDouble(valueNode.get(1).asText());
            if (!Double.isFinite(value)) {
                LOG.warn("Non-finite metric value {} for: {}", value, metricName);
                return null;
            }
            return new MetricData(metricName, value, sampleTime);
        } catch (NumberFormatException e) {
            LOG.error("Failed to parse metric value for: {}", metricName);
            return null;
        }
    }

    private Instant parseSampleTime(final JsonNode timestampNode) {
        if (Objects.isNull(timestampNode) || timestampNode.isNull()) {
            return null;
        }
        double epochSeconds = timestampNode.isNumber()
                ? timestampNode.asDouble()
                : Double.parseDouble(timestampNode.asText());
        if (!Double.isFinite(epochSeconds)) {
            return null;
        }
        return Instant.ofEpochMilli(Math.round(epochSeconds * MILLIS_PER_SECOND));
    }

    private boolean isStaleSample(final String metricName, final Instant sampleTime) {
        long maxStalenessMs = Objects.nonNull(scaleProperties) ? scaleProperties.getMaxMetricStalenessMs() : 0L;
        if (maxStalenessMs <= 0L) {
            return false;
        }
        if (Objects.isNull(sampleTime)) {
            LOG.warn("Missing Prometheus sample timestamp for metric: {}", metricName);
            return true;
        }
        long ageMs = clock.instant().toEpochMilli() - sampleTime.toEpochMilli();
        if (ageMs > maxStalenessMs) {
            LOG.warn("Stale Prometheus sample for metric {}: age={}ms exceeds maxMetricStalenessMs={}ms",
                    metricName, ageMs, maxStalenessMs);
            return true;
        }
        return false;
    }
}

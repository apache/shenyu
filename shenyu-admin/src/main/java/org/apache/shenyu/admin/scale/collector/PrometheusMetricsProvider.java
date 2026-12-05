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
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

import java.io.IOException;
import java.math.BigDecimal;
import java.time.Instant;
import java.util.IllegalFormatException;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

@Component
public class PrometheusMetricsProvider implements MetricsProvider {

    private static final Logger LOG = LoggerFactory.getLogger(PrometheusMetricsProvider.class);

    private static final double MILLIS_PER_SECOND = 1000.0;

    private static final long MILLIS_PER_SECOND_LONG = 1000L;

    private static final int SECONDS_SCALE = 3;

    private static final long MAX_FUTURE_SKEW_SECONDS = 60L;

    private static final String RESULT_TYPE_SCALAR = "scalar";

    private static final String RESULT_TYPE_VECTOR = "vector";

    private static final Pattern TIMESTAMP_CALL_PATTERN = Pattern.compile("\\btimestamp\\s*\\(");

    private static final Pattern AGG_WRAPPER_PATTERN =
            Pattern.compile("^\\s*(sum|max|min|avg|count)\\s*\\((.*)\\)\\s*$");

    private static final Pattern SINGLE_SELECTOR_PATTERN =
            Pattern.compile("^\\s*[a-zA-Z_:][a-zA-Z0-9_:]*(?:\\s*\\{[^}]*\\})?\\s*$");

    private final PrometheusProperties prometheusProperties;

    private final DeploymentProperties deploymentProperties;

    private final ScaleProperties scaleProperties;

    private final OkHttpClient httpClient;

    private final ObjectMapper objectMapper;

    @Autowired
    public PrometheusMetricsProvider(final PrometheusProperties prometheusProperties,
                                     final DeploymentProperties deploymentProperties,
                                     final ScaleProperties scaleProperties) {
        this.prometheusProperties = prometheusProperties;
        this.deploymentProperties = deploymentProperties;
        this.scaleProperties = scaleProperties;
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
        String formattedQuery = formatAndValidateQuery(metricName, queryTemplate);
        return Objects.isNull(formattedQuery) ? null : executeFormattedQuery(metricName, formattedQuery);
    }

    /**
     * Execute an explicit PromQL template while enforcing source scrape freshness against
     * {@code maxMetricStalenessMs} in PromQL so Prometheus instant-query lookback does not
     * mask stale underlying series with evaluation-time timestamps.
     *
     * @param metricName logical metric name
     * @param queryTemplate PromQL template
     * @return fresh metric sample, or {@code null} on error, empty result, or stale source sample
     */
    public MetricData getFreshMetricDataByQuery(final String metricName, final String queryTemplate) {
        String formattedQuery = formatAndValidateQuery(metricName, queryTemplate);
        if (Objects.isNull(formattedQuery)) {
            return null;
        }
        long maxStalenessMs = Objects.nonNull(scaleProperties) ? scaleProperties.getMaxMetricStalenessMs() : 0L;
        return executeFormattedQuery(metricName, enforceSourceFreshness(metricName, formattedQuery, maxStalenessMs));
    }

    static String enforceSourceFreshness(final String metricName,
                                         final String formattedQuery,
                                         final long maxMetricStalenessMs) {
        if (maxMetricStalenessMs <= 0L) {
            return formattedQuery;
        }
        String unquoted = maskQuotedLiterals(formattedQuery);
        if (unquoted.indexOf('[') >= 0 || TIMESTAMP_CALL_PATTERN.matcher(unquoted).find()) {
            return formattedQuery;
        }
        String stalenessSec = formatSeconds(maxMetricStalenessMs);
        Matcher aggMatcher = AGG_WRAPPER_PATTERN.matcher(unquoted);
        if (aggMatcher.matches() && SINGLE_SELECTOR_PATTERN.matcher(aggMatcher.group(2)).matches()) {
            String selector = formattedQuery.substring(aggMatcher.start(2), aggMatcher.end(2)).trim();
            return appendGlobalSourceFreshness(formattedQuery.trim(), selector, stalenessSec, " and ");
        }
        if (SINGLE_SELECTOR_PATTERN.matcher(unquoted).matches()) {
            String selector = formattedQuery.trim();
            return appendGlobalSourceFreshness(selector, selector, stalenessSec, " and on() ");
        }
        LOG.warn("Unable to automatically enforce source scrape freshness on custom {} query '{}'; "
                        + "consider bounding selectors with timestamp(...) or last_over_time(...[{}s])",
                metricName, formattedQuery, stalenessSec);
        return formattedQuery;
    }

    private static String appendGlobalSourceFreshness(final String baseQuery,
                                                      final String selector,
                                                      final String stalenessSec,
                                                      final String joinOp) {
        return String.format(Locale.ROOT,
                "%s%s(max(time() - timestamp(%s)) <= %s)%s(max(timestamp(%s) - time()) <= %d)",
                baseQuery, joinOp, selector, stalenessSec, joinOp, selector, MAX_FUTURE_SKEW_SECONDS);
    }

    private static String formatSeconds(final long millis) {
        if (millis % MILLIS_PER_SECOND_LONG == 0L) {
            return Long.toString(millis / MILLIS_PER_SECOND_LONG);
        }
        return BigDecimal.valueOf(millis, SECONDS_SCALE)
                .stripTrailingZeros()
                .toPlainString();
    }

    private static String maskQuotedLiterals(final String query) {
        StringBuilder masked = new StringBuilder(query.length());
        char activeQuote = 0;
        boolean escaped = false;
        for (int i = 0; i < query.length(); i++) {
            char ch = query.charAt(i);
            if (activeQuote == 0) {
                activeQuote = isQuoteDelimiter(ch) ? ch : 0;
                masked.append(activeQuote != 0 ? ' ' : ch);
                continue;
            }
            masked.append(' ');
            boolean nextEscaped = isNextEscaped(escaped, ch, activeQuote);
            if (!escaped && ch == activeQuote) {
                activeQuote = 0;
            }
            escaped = nextEscaped;
        }
        return masked.toString();
    }

    private static boolean isQuoteDelimiter(final char ch) {
        return ch == '\'' || ch == '"' || ch == '`';
    }

    private static boolean isNextEscaped(final boolean escaped, final char ch, final char activeQuote) {
        return !escaped && ch == '\\' && activeQuote != '`';
    }

    private String formatAndValidateQuery(final String metricName, final String queryTemplate) {
        if (StringUtils.isBlank(queryTemplate) || StringUtils.isBlank(prometheusProperties.getUrl())) {
            LOG.warn("Prometheus URL or query template is blank for metric: {}", metricName);
            return null;
        }
        return formatQuery(metricName, queryTemplate);
    }

    private MetricData executeFormattedQuery(final String metricName, final String query) {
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
        JsonNode valueNode = extractSingleValuePair(metricName, jsonNode.path("data"));
        if (Objects.isNull(valueNode) || valueNode.size() < 2) {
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
            long maxStalenessMs = Objects.nonNull(scaleProperties) ? scaleProperties.getMaxMetricStalenessMs() : 0L;
            if (Objects.isNull(sampleTime) && maxStalenessMs > 0L) {
                LOG.warn("Missing Prometheus sample timestamp for metric: {}", metricName);
                return null;
            }
            double value = Double.parseDouble(valueNode.get(1).asText());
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

    private JsonNode extractSingleValuePair(final String metricName, final JsonNode dataObject) {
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
}

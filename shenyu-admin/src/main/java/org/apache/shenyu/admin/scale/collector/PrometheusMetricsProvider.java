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
import org.apache.shenyu.admin.scale.monitor.MetricSampleGuards;
import org.apache.shenyu.admin.scale.monitor.RateLimitedWarnLogger;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

import java.io.IOException;
import java.math.BigDecimal;
import java.time.Clock;
import java.time.Instant;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.IllegalFormatException;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;
import java.util.regex.Matcher;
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

    private static final int SECONDS_SCALE = 3;

    private static final String ACTIVE_STREAMS_METRIC = "active_streams";

    private static final String POD_PROTOCOL_SEPARATOR = "/";

    private static final String PROTOCOL_SSE = "sse";

    private static final String PROTOCOL_WEBSOCKET = "websocket";

    private static final String DEPLOYMENT_POD_SUFFIX_REGEX = "-[a-z0-9]{1,10}-[a-z0-9]{5}";

    private static final String RE2_META_CHARS = ".+*?()|[]{}^$";

    private static final String WARN_KEY_TRUNCATION_FALLBACK = "truncation-fallback";

    private static final String WARN_KEY_ACTIVE_STREAMS_INCOMPLETE = "active-streams-incomplete";

    private static final String RESULT_TYPE_SCALAR = "scalar";

    private static final String RESULT_TYPE_VECTOR = "vector";

    private static final Pattern BUILT_IN_POD_MATCHER_PATTERN = Pattern.compile(
            "pod\\s*=~\\s*(['\"])(%s|%2\\$s)-\\[a-z0-9\\]\\{1,10\\}-\\[a-z0-9\\]\\{5\\}\\1");

    private static final Pattern FORMAT_TOKEN_PATTERN = Pattern.compile(
            "%%|%n|%(?:(\\d+\\$)?[-#+ 0,(<]*(?:\\d+)?(?:\\.\\d+)?[a-zA-Z%])");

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
        JsonNode jsonNode = executeRawQuery(metricName, query);
        return Objects.nonNull(jsonNode) ? parseMetricData(metricName, jsonNode) : null;
    }

    /**
     * Query built-in per-Pod active SSE and WebSocket stream telemetry in one Prometheus request
     * and verify that every expected active Pod reported both protocols cleanly.
     *
     * @param expectedPods sorted non-empty set of expected active Deployment Pod names
     * @return complete aggregated {@link MetricData}, or {@code null} when telemetry is unavailable or incomplete
     */
    public MetricData getCompleteActiveStreamsData(final Set<String> expectedPods) {
        if (!hasValidCompleteActiveStreamsInputs(expectedPods)) {
            return null;
        }
        JsonNode jsonNode = executeRawQuery(ACTIVE_STREAMS_METRIC, buildCompleteActiveStreamsQuery());
        return Objects.nonNull(jsonNode) ? parseCompleteActiveStreamsResponse(jsonNode, expectedPods) : null;
    }

    private JsonNode executeRawQuery(final String metricName, final String query) {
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
            return objectMapper.readTree(response.body().string());
        } catch (IOException e) {
            LOG.error("Failed to get metric data for {}. cause: {}", metricName, e.getMessage());
            return null;
        }
    }

    private boolean hasValidCompleteActiveStreamsInputs(final Set<String> expectedPods) {
        boolean hasNamespace = Objects.nonNull(deploymentProperties) && StringUtils.isNotBlank(deploymentProperties.getNamespace());
        boolean hasUrl = Objects.nonNull(prometheusProperties) && StringUtils.isNotBlank(prometheusProperties.getUrl());
        if (Objects.isNull(expectedPods) || expectedPods.isEmpty() || !hasNamespace || !hasUrl) {
            LOG.warn("Missing expected Pods, namespace, or Prometheus URL for complete active_streams verification");
            return false;
        }
        for (String pod : expectedPods) {
            if (StringUtils.isBlank(pod)) {
                LOG.warn("Blank Pod name encountered in expected active_streams Pod set");
                return false;
            }
        }
        return true;
    }

    private String buildCompleteActiveStreamsQuery() {
        String escapedNamespace = escapePromQlLiteral(deploymentProperties.getNamespace(), '\'');
        String baseSelector = String.format(Locale.ROOT,
                "shenyu_gateway_streams_active{namespace='%s', protocol=~'%s|%s'}",
                escapedNamespace, PROTOCOL_SSE, PROTOCOL_WEBSOCKET);
        long maxStalenessMs = scaleProperties.getMaxMetricStalenessMs();
        if (maxStalenessMs <= 0L) {
            return baseSelector;
        }
        String stalenessSec = BigDecimal.valueOf(maxStalenessMs, SECONDS_SCALE).stripTrailingZeros().toPlainString();
        return String.format(Locale.ROOT,
                "(%s) and ((time() - timestamp(%s)) <= %s) and ((timestamp(%s) - time()) <= %d)",
                baseSelector, baseSelector, stalenessSec, baseSelector, MetricSampleGuards.MAX_FUTURE_SKEW_SECONDS);
    }

    private static String escapePromQlLiteral(final String literal, final char quoteChar) {
        StringBuilder sb = new StringBuilder(literal.length() * 2);
        for (int i = 0; i < literal.length(); i++) {
            char ch = literal.charAt(i);
            if (ch == '\\' || ch == quoteChar) {
                sb.append('\\').append(ch);
            } else {
                sb.append(ch);
            }
        }
        return sb.toString();
    }

    private MetricData parseCompleteActiveStreamsResponse(final JsonNode jsonNode, final Set<String> expectedPods) {
        JsonNode resultNode = validateVectorResultNode(ACTIVE_STREAMS_METRIC, jsonNode);
        if (Objects.isNull(resultNode)) {
            return null;
        }
        boolean warned = hasWarnings(ACTIVE_STREAMS_METRIC, jsonNode);
        SampleAccumulator accumulator = new SampleAccumulator();
        if (!collectExpectedSeries(resultNode, expectedPods, accumulator)) {
            return null;
        }
        return aggregateCompleteActiveStreams(
                expectedPods, accumulator.deduplicated, accumulator.earliestSampleTime, warned);
    }

    private JsonNode validateVectorResultNode(final String metricName, final JsonNode jsonNode) {
        JsonNode statusNode = jsonNode.get("status");
        if (Objects.isNull(statusNode) || !"success".equals(statusNode.asText())) {
            LOG.error("Failed to fetch metric: {}", metricName);
            return null;
        }
        JsonNode dataObject = jsonNode.path("data");
        String resultType = dataObject.path("resultType").asText("");
        if (!resultType.isEmpty() && !RESULT_TYPE_VECTOR.equals(resultType)) {
            LOG.warn("Unsupported Prometheus resultType '{}' for {}", resultType, metricName);
            return null;
        }
        JsonNode resultNode = dataObject.path("result");
        if (!resultNode.isArray() || resultNode.isEmpty()) {
            warnLogger.warn(WARN_KEY_ACTIVE_STREAMS_INCOMPLETE,
                    "No active_streams series returned by Prometheus for expected Pods");
            return null;
        }
        return resultNode;
    }

    private boolean collectExpectedSeries(final JsonNode resultNode,
                                          final Set<String> expectedPods,
                                          final SampleAccumulator accumulator) {
        for (JsonNode series : resultNode) {
            if (!recordExpectedSeriesEntry(series, expectedPods, accumulator)) {
                return false;
            }
        }
        return true;
    }

    private static boolean recordExpectedSeriesEntry(final JsonNode series,
                                                     final Set<String> expectedPods,
                                                     final SampleAccumulator accumulator) {
        JsonNode metricLabels = series.path("metric");
        String pod = metricLabels.path("pod").asText("");
        String protocol = metricLabels.path("protocol").asText("");
        if (!isExpectedPodProtocol(pod, protocol, expectedPods)) {
            return true;
        }
        JsonNode valueNode = series.path("value");
        if (!valueNode.isArray() || valueNode.size() < 2) {
            LOG.warn("Invalid active_streams sample tuple for pod={}, protocol={}", pod, protocol);
            return false;
        }
        return appendValidatedSample(pod, protocol, valueNode, accumulator);
    }

    private static boolean isExpectedPodProtocol(final String pod,
                                                 final String protocol,
                                                 final Set<String> expectedPods) {
        boolean validProtocol = PROTOCOL_SSE.equals(protocol) || PROTOCOL_WEBSOCKET.equals(protocol);
        return expectedPods.contains(pod) && validProtocol;
    }

    private static boolean appendValidatedSample(final String pod,
                                                 final String protocol,
                                                 final JsonNode valueNode,
                                                 final SampleAccumulator accumulator) {
        ParsedSample sample = parseSampleTuple(
                ACTIVE_STREAMS_METRIC + ":" + pod + POD_PROTOCOL_SEPARATOR + protocol, valueNode, true, true);
        if (Objects.isNull(sample)) {
            return false;
        }
        if (isEarlierSample(sample.sampleTime(), accumulator.earliestSampleTime)) {
            accumulator.earliestSampleTime = sample.sampleTime();
        }
        accumulator.deduplicated.merge(new PodProtocolKey(pod, protocol), sample.value(), Math::max);
        return true;
    }

    private static boolean isEarlierSample(final Instant candidate, final Instant currentEarliest) {
        return Objects.isNull(currentEarliest) || candidate.isBefore(currentEarliest);
    }

    private MetricData aggregateCompleteActiveStreams(final Set<String> expectedPods,
                                                      final Map<PodProtocolKey, Double> deduplicated,
                                                      final Instant earliestSampleTime,
                                                      final boolean warned) {
        if (deduplicated.isEmpty()) {
            warnLogger.warn(WARN_KEY_ACTIVE_STREAMS_INCOMPLETE,
                    "No active_streams samples matched expected Pods {}", expectedPods);
            return null;
        }
        List<String> missing = collectMissingPodProtocols(expectedPods, deduplicated);
        if (!missing.isEmpty()) {
            warnLogger.warn(WARN_KEY_ACTIVE_STREAMS_INCOMPLETE,
                    "Skipping scale-down: incomplete active_streams telemetry (missing or stale {} for expected Pods {})",
                    missing, expectedPods);
            return null;
        }
        warnLogger.clear(WARN_KEY_ACTIVE_STREAMS_INCOMPLETE);
        double total = 0.0D;
        for (Double val : deduplicated.values()) {
            total += val;
        }
        return Double.isFinite(total) ? new MetricData(ACTIVE_STREAMS_METRIC, total, earliestSampleTime, warned) : null;
    }

    private static List<String> collectMissingPodProtocols(final Set<String> expectedPods,
                                                             final Map<PodProtocolKey, Double> deduplicated) {
        List<String> missing = new ArrayList<>();
        for (String pod : new TreeSet<>(expectedPods)) {
            if (!deduplicated.containsKey(new PodProtocolKey(pod, PROTOCOL_SSE))) {
                missing.add(pod + POD_PROTOCOL_SEPARATOR + PROTOCOL_SSE);
            }
            if (!deduplicated.containsKey(new PodProtocolKey(pod, PROTOCOL_WEBSOCKET))) {
                missing.add(pod + POD_PROTOCOL_SEPARATOR + PROTOCOL_WEBSOCKET);
            }
        }
        return missing;
    }

    private String formatQuery(final String metricName, final String queryTemplate) {
        String namespace = deploymentProperties.getNamespace();
        String deploymentName = deploymentProperties.getName();
        PodRewritePlan rewritePlan = prepareBuiltInPodRewrite(queryTemplate);
        if (rewritePlan.status() == RewriteStatus.INVALID) {
            LOG.warn("Unsupported built-in pod matcher placeholder layout in query template for metric {}; skipping metric",
                    metricName);
            return null;
        }
        if (rewritePlan.status() == RewriteStatus.NO_MATCH) {
            return applyFormat(metricName, queryTemplate, namespace, deploymentName, null);
        }
        String resolvedPodRegex = resolveBuiltInPodRegex(metricName, deploymentName, rewritePlan.quoteChar());
        if (Objects.isNull(resolvedPodRegex)) {
            return null;
        }
        return applyFormat(metricName, rewritePlan.template(), namespace, deploymentName, resolvedPodRegex);
    }

    private static PodRewritePlan prepareBuiltInPodRewrite(final String queryTemplate) {
        Matcher matcher = BUILT_IN_POD_MATCHER_PATTERN.matcher(queryTemplate);
        StringBuilder rewritten = new StringBuilder(queryTemplate.length());
        char quoteChar = '\'';
        String expectedPlaceholder = null;
        int cursor = 0;
        int matchCount = 0;
        while (matcher.find()) {
            if (!isRewritableMatch(queryTemplate, matcher, matchCount, quoteChar, expectedPlaceholder)) {
                return new PodRewritePlan(RewriteStatus.INVALID, queryTemplate, quoteChar);
            }
            quoteChar = matcher.group(1).charAt(0);
            expectedPlaceholder = matcher.group(2);
            rewritten.append(queryTemplate, cursor, matcher.start());
            rewritten.append("pod=~").append(quoteChar).append("%3$s").append(quoteChar);
            cursor = matcher.end();
            matchCount++;
        }
        if (matchCount == 0) {
            return new PodRewritePlan(RewriteStatus.NO_MATCH, queryTemplate, quoteChar);
        }
        rewritten.append(queryTemplate, cursor, queryTemplate.length());
        String rewrittenTemplate = rewritten.toString();
        int expectedRemainingUnindexed = "%2$s".equals(expectedPlaceholder) ? 0 : 1;
        if (countUnindexedSpecifiers(rewrittenTemplate, rewrittenTemplate.length()) != expectedRemainingUnindexed) {
            return new PodRewritePlan(RewriteStatus.INVALID, queryTemplate, quoteChar);
        }
        return new PodRewritePlan(RewriteStatus.REWRITTEN, rewrittenTemplate, quoteChar);
    }

    private static boolean isRewritableMatch(final String template,
                                             final Matcher matcher,
                                             final int matchCount,
                                             final char previousQuote,
                                             final String expectedPlaceholder) {
        char quoteChar = matcher.group(1).charAt(0);
        String placeholder = matcher.group(2);
        if (matchCount > 0 && (quoteChar != previousQuote || !placeholder.equals(expectedPlaceholder))) {
            return false;
        }
        return "%2$s".equals(placeholder) || countUnindexedSpecifiers(template, matcher.start(2)) == 1;
    }

    private static int countUnindexedSpecifiers(final String template, final int endExclusive) {
        Matcher matcher = FORMAT_TOKEN_PATTERN.matcher(template.substring(0, endExclusive));
        int count = 0;
        while (matcher.find()) {
            String token = matcher.group();
            if ("%%".equals(token) || "%n".equals(token)) {
                continue;
            }
            if (token.indexOf('<') >= 0) {
                return -1;
            }
            if (Objects.isNull(matcher.group(1))) {
                count++;
            }
        }
        return count;
    }

    private String resolveBuiltInPodRegex(final String metricName,
                                          final String deploymentName,
                                          final char quoteChar) {
        String safeName = StringUtils.defaultString(deploymentName);
        if (safeName.length() <= MAX_UNTRUNCATED_DEPLOYMENT_NAME_LENGTH) {
            return escapePromQlRegex(safeName, quoteChar) + DEPLOYMENT_POD_SUFFIX_REGEX;
        }
        PodSnapshot snapshot = podDiscovery.listActivePodsForQuery();
        if (snapshot.status() == LookupStatus.OK) {
            warnLogger.clear(WARN_KEY_TRUNCATION_FALLBACK);
            if (snapshot.activePodNames().isEmpty()) {
                LOG.info("Target Deployment {}/{} has zero active owned Pods; skipping rule metric {}",
                        deploymentProperties.getNamespace(), safeName, metricName);
                return null;
            }
            return joinEscapedPodNames(snapshot.activePodNames(), quoteChar);
        }
        warnLogger.warn(WARN_KEY_TRUNCATION_FALLBACK,
                "Deployment name '{}' exceeds {} characters and Pod discovery is unavailable for {}/{} (ensure pods/list RBAC); "
                        + "falling back to prefix PromQL matcher for metric {}",
                safeName, MAX_UNTRUNCATED_DEPLOYMENT_NAME_LENGTH, deploymentProperties.getNamespace(), safeName, metricName);
        String survivingPrefix = safeName.length() > MAX_GENERATED_POD_PREFIX_LENGTH
                ? safeName.substring(0, MAX_GENERATED_POD_PREFIX_LENGTH)
                : safeName;
        return escapePromQlRegex(survivingPrefix, quoteChar) + ".*";
    }

    private static String joinEscapedPodNames(final Set<String> podNames, final char quoteChar) {
        List<String> escaped = new ArrayList<>(podNames.size());
        for (String podName : podNames) {
            escaped.add(escapePromQlRegex(podName, quoteChar));
        }
        return String.join("|", escaped);
    }

    private static String escapePromQlRegex(final String literal, final char quoteChar) {
        StringBuilder sb = new StringBuilder(literal.length() * 2);
        for (int i = 0; i < literal.length(); i++) {
            char ch = literal.charAt(i);
            if (ch == '\\') {
                sb.append("\\\\\\\\");
            } else if (ch == quoteChar) {
                sb.append('\\').append(ch);
            } else if (RE2_META_CHARS.indexOf(ch) >= 0) {
                sb.append("\\\\").append(ch);
            } else {
                sb.append(ch);
            }
        }
        return sb.toString();
    }

    private String applyFormat(final String metricName,
                               final String template,
                               final String namespace,
                               final String deploymentName,
                               final String resolvedPodRegex) {
        try {
            return Objects.nonNull(resolvedPodRegex)
                    ? String.format(template, namespace, deploymentName, resolvedPodRegex)
                    : String.format(template, namespace, deploymentName);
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
        boolean requireTimestamp = scaleProperties.getMaxMetricStalenessMs() > 0L;
        ParsedSample sample = parseSampleTuple(metricName, valueNode, requireTimestamp, false);
        return Objects.nonNull(sample)
                ? new MetricData(metricName, sample.value(), sample.sampleTime(), warned)
                : null;
    }

    private static ParsedSample parseSampleTuple(final String metricName,
                                                 final JsonNode valueNode,
                                                 final boolean requireTimestamp,
                                                 final boolean requireNonNegative) {
        try {
            Instant sampleTime = parseSampleTime(valueNode.get(0));
            if (Objects.isNull(sampleTime) && requireTimestamp) {
                LOG.warn("Missing Prometheus sample timestamp for metric: {}", metricName);
                return null;
            }
            Double value = parseFiniteValue(valueNode.get(1), metricName);
            if (Objects.isNull(value)) {
                return null;
            }
            if (requireNonNegative && value < 0.0D) {
                LOG.warn("Negative metric value {} for: {}", value, metricName);
                return null;
            }
            return new ParsedSample(sampleTime, value);
        } catch (NumberFormatException e) {
            LOG.error("Failed to parse metric value for: {}", metricName);
            return null;
        }
    }

    private static Double parseFiniteValue(final JsonNode rawValueNode, final String metricName) {
        if (Objects.isNull(rawValueNode) || (!rawValueNode.isNumber() && !rawValueNode.isTextual())) {
            LOG.error("Invalid metric value node for: {}", metricName);
            return null;
        }
        double value = Double.parseDouble(rawValueNode.asText());
        if (!Double.isFinite(value)) {
            LOG.warn("Non-finite metric value {} for: {}", value, metricName);
            return null;
        }
        return value;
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

    private enum RewriteStatus {
        NO_MATCH,
        REWRITTEN,
        INVALID
    }

    private record PodRewritePlan(RewriteStatus status, String template, char quoteChar) {
    }

    private record PodProtocolKey(String pod, String protocol) {
    }

    private record ParsedSample(Instant sampleTime, double value) {
    }

    private static final class SampleAccumulator {

        private final Map<PodProtocolKey, Double> deduplicated = new HashMap<>();

        private Instant earliestSampleTime;
    }
}

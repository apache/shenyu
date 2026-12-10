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
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.config.properties.DeploymentProperties;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.collector.provider.MetricsProvider;
import org.apache.shenyu.admin.scale.config.PrometheusProperties;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.config.SourceFreshnessMode;
import org.apache.shenyu.admin.scale.scaler.DeploymentPodDiscovery;
import org.apache.shenyu.admin.scale.scaler.DeploymentPodDiscovery.LookupStatus;
import org.apache.shenyu.admin.scale.scaler.DeploymentPodDiscovery.PodSnapshot;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

import java.io.IOException;
import java.math.BigDecimal;
import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.IllegalFormatException;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.TreeSet;
import java.util.concurrent.ConcurrentHashMap;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

@Component
public class PrometheusMetricsProvider implements MetricsProvider {

    private static final Logger LOG = LoggerFactory.getLogger(PrometheusMetricsProvider.class);

    private static final double MILLIS_PER_SECOND = 1000.0;

    private static final long MILLIS_PER_SECOND_LONG = 1000L;

    private static final long MILLIS_PER_MINUTE = 60_000L;

    private static final long MILLIS_PER_HOUR = 3_600_000L;

    private static final long MILLIS_PER_DAY = 86_400_000L;

    private static final long MILLIS_PER_WEEK = 604_800_000L;

    private static final long MILLIS_PER_YEAR = 31_536_000_000L;

    private static final int SECONDS_SCALE = 3;

    private static final int DURATION_UNIT_GROUP = 3;

    private static final int RHS_SELECTOR_GROUP = 3;

    private static final int TIMESTAMP_OP_GROUP = 2;

    private static final int TIMESTAMP_BOUND_GROUP = 3;

    private static final long MAX_FUTURE_SKEW_SECONDS = 60L;

    private static final int MAX_UNTRUNCATED_DEPLOYMENT_NAME_LENGTH = 46;

    private static final int MAX_GENERATED_POD_PREFIX_LENGTH = 58;

    private static final int MAX_GET_QUERY_LENGTH = 2048;

    private static final Duration WARN_INTERVAL = Duration.ofMinutes(5);

    private static final String DEPLOYMENT_POD_SUFFIX_REGEX = "-[a-z0-9]{1,10}-[a-z0-9]{5}";

    private static final String RE2_META_CHARS = ".+*?()|[]{}^$";

    private static final String ACTIVE_STREAMS_METRIC = "active_streams";

    private static final String PROTOCOL_SSE = "sse";

    private static final String PROTOCOL_WEBSOCKET = "websocket";

    private static final String WARN_KEY_TRUNCATION_FALLBACK = "truncation-fallback";

    private static final String WARN_KEY_ACTIVE_STREAMS_INCOMPLETE = "active-streams-incomplete";

    private static final String RESULT_TYPE_SCALAR = "scalar";

    private static final String RESULT_TYPE_VECTOR = "vector";

    private static final String AND_JOIN = " and ";

    private static final String OP_AND = "and";

    private static final String OP_OR = "or";

    private static final String OP_UNLESS = "unless";

    private static final Map<String, Long> DURATION_UNIT_MILLIS = Map.of(
            "ms", 1L,
            "s", MILLIS_PER_SECOND_LONG,
            "m", MILLIS_PER_MINUTE,
            "h", MILLIS_PER_HOUR,
            "d", MILLIS_PER_DAY,
            "w", MILLIS_PER_WEEK,
            "y", MILLIS_PER_YEAR);

    private static final Pattern BUILT_IN_POD_MATCHER_PATTERN = Pattern.compile(
            "pod\\s*=~\\s*(['\"])(%s|%2\\$s)-\\[a-z0-9\\]\\{1,10\\}-\\[a-z0-9\\]\\{5\\}\\1");

    private static final Pattern UNINDEXED_FORMAT_SPECIFIER_PATTERN = Pattern.compile(
            "%(?!%|n|\\d+\\$)(?:[-#+ 0,(]*(?:\\d+)?(?:\\.\\d+)?[a-zA-Z%])");

    private static final Pattern BOUNDED_TIMESTAMP_GUARD_PATTERN = Pattern.compile(
            "^max\\s*\\(\\s*time\\s*\\(\\s*\\)\\s*-\\s*timestamp\\s*\\((.+)\\)\\s*\\)"
                    + "\\s*(<=|<)\\s*([0-9]+(?:\\.[0-9]+)?)$",
            Pattern.CASE_INSENSITIVE | Pattern.DOTALL);

    private static final Pattern GLOBAL_ON_PREFIX_PATTERN = Pattern.compile(
            "^on\\s*\\(\\s*\\)\\s*(.*)$",
            Pattern.CASE_INSENSITIVE | Pattern.DOTALL);

    private static final Pattern MODIFIER_PREFIX_PATTERN = Pattern.compile(
            "^(?:on|ignoring)\\s*\\(",
            Pattern.CASE_INSENSITIVE);

    private static final Pattern TIMESTAMP_CALL_PATTERN = Pattern.compile(
            "\\btimestamp\\s*\\(",
            Pattern.CASE_INSENSITIVE);

    private static final Pattern AGG_WRAPPER_PATTERN =
            Pattern.compile("^\\s*(sum|max|min|avg|count)\\s*\\((.*)\\)\\s*$");

    private static final Pattern SINGLE_SELECTOR_PATTERN = Pattern.compile(
            "^\\s*(?:[a-zA-Z_:][a-zA-Z0-9_:]*(?:\\s*\\{[^}]*\\})?|\\{\\s*[^}\\s][^}]*\\})\\s*$");

    private static final Pattern RATE_WRAPPER_PATTERN =
            Pattern.compile("^\\s*(?:rate|irate|increase)\\s*\\(([^\\[\\]()]+)\\[[^\\]]+\\]\\s*\\)\\s*$");

    private static final Pattern LAST_OVER_TIME_PATTERN = Pattern.compile(
            "^\\s*last_over_time\\s*\\(([^\\[\\]()]+)\\[([0-9]+)(ms|s|m|h|d|w|y)\\]\\s*\\)\\s*$");

    private static final Pattern FILTERED_SELECTOR_PATTERN = Pattern.compile(
            "^\\s*([a-zA-Z_:][a-zA-Z0-9_:]*(?:\\s*\\{[^}]*\\})?)\\s+and\\s+"
                    + "(?:((?:on|ignoring)\\s*\\([^()]*\\))\\s+)?"
                    + "\\(?\\s*([a-zA-Z_:][a-zA-Z0-9_:]*(?:\\s*\\{[^}]*\\})?)"
                    + "(?:\\s*(?:==|!=|<=|>=|<|>)\\s*[-+]?[0-9]+(?:\\.[0-9]+)?)?\\s*\\)?\\s*$",
            Pattern.CASE_INSENSITIVE);

    private final PrometheusProperties prometheusProperties;

    private final DeploymentProperties deploymentProperties;

    private final ScaleProperties scaleProperties;

    private final DeploymentPodDiscovery podDiscovery;

    private final Clock clock;

    private final OkHttpClient httpClient;

    private final ObjectMapper objectMapper;

    private final Set<String> unprovableQueriesWarned = ConcurrentHashMap.newKeySet();

    private final ConcurrentHashMap<String, Instant> lastWarnedAt = new ConcurrentHashMap<>();

    public PrometheusMetricsProvider(final PrometheusProperties prometheusProperties,
                                     final DeploymentProperties deploymentProperties,
                                     final ScaleProperties scaleProperties) {
        this(prometheusProperties, deploymentProperties, scaleProperties, Optional.empty(), Clock.systemUTC());
    }

    @Autowired
    public PrometheusMetricsProvider(final PrometheusProperties prometheusProperties,
                                     final DeploymentProperties deploymentProperties,
                                     final ScaleProperties scaleProperties,
                                     final Optional<DeploymentPodDiscovery> podDiscovery) {
        this(prometheusProperties, deploymentProperties, scaleProperties, podDiscovery, Clock.systemUTC());
    }

    PrometheusMetricsProvider(final PrometheusProperties prometheusProperties,
                              final DeploymentProperties deploymentProperties,
                              final ScaleProperties scaleProperties,
                              final Optional<DeploymentPodDiscovery> podDiscovery,
                              final Clock clock) {
        this.prometheusProperties = prometheusProperties;
        this.deploymentProperties = deploymentProperties;
        this.scaleProperties = scaleProperties;
        this.podDiscovery = podDiscovery.orElse(null);
        this.clock = Objects.nonNull(clock) ? clock : Clock.systemUTC();
        this.httpClient = new OkHttpClient();
        this.objectMapper = new ObjectMapper();
    }

    @Override
    public MetricData getMetricData(final String metricName) {
        String queryTemplate = resolveQueryTemplate(metricName);
        return Objects.isNull(queryTemplate) ? null : getMetricDataByQuery(metricName, queryTemplate);
    }

    /**
     * Resolve a configured PromQL query template by logical metric name and enforce
     * source scrape freshness against {@code maxMetricStalenessMs}.
     *
     * @param metricName logical metric name
     * @return fresh metric sample, or {@code null} on missing template, error, empty result, or stale source sample
     */
    public MetricData getFreshMetricData(final String metricName) {
        String queryTemplate = resolveQueryTemplate(metricName);
        return Objects.isNull(queryTemplate) ? null : getFreshMetricDataByQuery(metricName, queryTemplate);
    }

    private String resolveQueryTemplate(final String metricName) {
        Map<String, String> queries = prometheusProperties.getQueries();
        String queryTemplate = Objects.nonNull(queries) ? queries.get(metricName) : null;
        if (StringUtils.isBlank(queryTemplate)) {
            LOG.error("No query template found for metric: {}", metricName);
            return null;
        }
        return queryTemplate;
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
     * {@code maxMetricStalenessMs} in PromQL according to {@link ScaleProperties#getSourceFreshnessMode()}.
     *
     * @param metricName logical metric name
     * @param queryTemplate PromQL template
     * @return fresh metric sample, or {@code null} on error, empty result, or when mode is {@code STRICT} and freshness cannot be enforced/satisfied
     */
    public MetricData getFreshMetricDataByQuery(final String metricName, final String queryTemplate) {
        return getFreshMetricDataByQuery(metricName, queryTemplate, resolveSourceFreshnessMode());
    }

    /**
     * Execute an explicit PromQL template while enforcing source scrape freshness against
     * {@code maxMetricStalenessMs} in PromQL under the supplied {@link SourceFreshnessMode}.
     *
     * @param metricName logical metric name
     * @param queryTemplate PromQL template
     * @param mode freshness enforcement mode for this query
     * @return fresh metric sample, or {@code null} on error, empty result, or when mode is {@code STRICT} and freshness cannot be enforced/satisfied
     */
    public MetricData getFreshMetricDataByQuery(final String metricName,
                                                final String queryTemplate,
                                                final SourceFreshnessMode mode) {
        String formattedQuery = formatAndValidateQuery(metricName, queryTemplate);
        if (Objects.isNull(formattedQuery)) {
            return null;
        }
        long maxStalenessMs = resolveMaxStalenessMs();
        SourceFreshnessMode effectiveMode = Objects.nonNull(mode) ? mode : resolveSourceFreshnessMode();
        if (maxStalenessMs <= 0L || effectiveMode == SourceFreshnessMode.OFF) {
            return executeFormattedQuery(metricName, formattedQuery);
        }
        String guardedQuery = enforceSourceFreshness(metricName, formattedQuery, maxStalenessMs);
        if (Objects.nonNull(guardedQuery)) {
            return executeFormattedQuery(metricName, guardedQuery);
        }
        warnUnprovableOnce(metricName, formattedQuery, effectiveMode, maxStalenessMs);
        return effectiveMode == SourceFreshnessMode.STRICT ? null : executeFormattedQuery(metricName, formattedQuery);
    }

    /**
     * Query active SSE/WebSocket streams in the target namespace with a single PromQL instant query
     * (without embedding Pod names) and verify that every expected Pod reports fresh, non-negative
     * telemetry for both {@code sse} and {@code websocket} protocols, deduplicating by {@code (pod, protocol)}.
     *
     * @param expectedPods active Deployment-owned Pod names required to report both protocols
     * @param mode freshness mode controlling per-series {@code timestamp(...)} filtering
     * @return summed active streams across all verified {@code (pod, protocol)} series, or {@code null} on any gap
     */
    public MetricData getCompleteActiveStreamsData(final Set<String> expectedPods, final SourceFreshnessMode mode) {
        if (!hasValidCompleteActiveStreamsInputs(expectedPods)) {
            return null;
        }
        String query = buildCompleteActiveStreamsQuery(mode);
        JsonNode jsonNode = executeRawQuery(ACTIVE_STREAMS_METRIC, query);
        if (Objects.isNull(jsonNode)) {
            return null;
        }
        return parseCompleteActiveStreamsResponse(jsonNode, expectedPods);
    }

    private boolean hasValidCompleteActiveStreamsInputs(final Set<String> expectedPods) {
        if (CollectionUtils.isEmpty(expectedPods) || !hasNamespaceAndPrometheusUrl()) {
            LOG.warn("Missing expected Pods, namespace, or Prometheus URL for complete active_streams verification");
            return false;
        }
        return hasNoBlankPodNames(expectedPods);
    }

    private boolean hasNamespaceAndPrometheusUrl() {
        boolean hasNamespace = Objects.nonNull(deploymentProperties)
                && StringUtils.isNotBlank(deploymentProperties.getNamespace());
        boolean hasUrl = Objects.nonNull(prometheusProperties)
                && StringUtils.isNotBlank(prometheusProperties.getUrl());
        return hasNamespace && hasUrl;
    }

    private static boolean hasNoBlankPodNames(final Set<String> expectedPods) {
        for (String pod : expectedPods) {
            if (StringUtils.isBlank(pod)) {
                LOG.warn("Blank Pod name encountered in expected active_streams Pod set");
                return false;
            }
        }
        return true;
    }

    private String buildCompleteActiveStreamsQuery(final SourceFreshnessMode mode) {
        String escapedNamespace = escapePromQlLiteral(deploymentProperties.getNamespace(), '\'');
        String baseSelector = String.format(Locale.ROOT,
                "shenyu_gateway_streams_active{namespace='%s', protocol=~'%s|%s'}",
                escapedNamespace, PROTOCOL_SSE, PROTOCOL_WEBSOCKET);
        long maxStalenessMs = resolveMaxStalenessMs();
        SourceFreshnessMode effectiveMode = Objects.nonNull(mode) ? mode : resolveSourceFreshnessMode();
        if (maxStalenessMs <= 0L || effectiveMode == SourceFreshnessMode.OFF) {
            return baseSelector;
        }
        String stalenessSec = formatSeconds(maxStalenessMs);
        return String.format(Locale.ROOT,
                "(%s) and ((time() - timestamp(%s)) <= %s) and ((timestamp(%s) - time()) <= %d)",
                baseSelector, baseSelector, stalenessSec, baseSelector, MAX_FUTURE_SKEW_SECONDS);
    }

    private MetricData parseCompleteActiveStreamsResponse(final JsonNode jsonNode, final Set<String> expectedPods) {
        JsonNode resultNode = validateVectorResultNode(ACTIVE_STREAMS_METRIC, jsonNode);
        if (Objects.isNull(resultNode)) {
            return null;
        }
        boolean warned = hasWarnings(ACTIVE_STREAMS_METRIC, jsonNode);
        Map<PodProtocolKey, Double> deduplicated = new HashMap<>();
        Instant earliestSampleTime = collectExpectedSeries(resultNode, expectedPods, deduplicated);
        if (Objects.isNull(earliestSampleTime) && resolveMaxStalenessMs() > 0L && deduplicated.isEmpty()) {
            return null;
        }
        return aggregateCompleteActiveStreams(expectedPods, deduplicated, earliestSampleTime, warned);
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
            warnRateLimited(WARN_KEY_ACTIVE_STREAMS_INCOMPLETE,
                    "No active_streams series returned by Prometheus for expected Pods");
            return null;
        }
        return resultNode;
    }

    private Instant collectExpectedSeries(final JsonNode resultNode,
                                          final Set<String> expectedPods,
                                          final Map<PodProtocolKey, Double> deduplicated) {
        Instant[] earliestHolder = new Instant[1];
        long maxStalenessMs = resolveMaxStalenessMs();
        for (JsonNode series : resultNode) {
            if (!recordExpectedSeriesEntry(series, expectedPods, maxStalenessMs, deduplicated, earliestHolder)) {
                deduplicated.clear();
                return null;
            }
        }
        return earliestHolder[0];
    }

    private boolean recordExpectedSeriesEntry(final JsonNode series,
                                              final Set<String> expectedPods,
                                              final long maxStalenessMs,
                                              final Map<PodProtocolKey, Double> deduplicated,
                                              final Instant[] earliestHolder) {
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
        return appendValidatedSample(pod, protocol, valueNode, maxStalenessMs, deduplicated, earliestHolder);
    }

    private static boolean isExpectedPodProtocol(final String pod,
                                                 final String protocol,
                                                 final Set<String> expectedPods) {
        boolean validProtocol = PROTOCOL_SSE.equals(protocol) || PROTOCOL_WEBSOCKET.equals(protocol);
        return expectedPods.contains(pod) && validProtocol;
    }

    private boolean appendValidatedSample(final String pod,
                                          final String protocol,
                                          final JsonNode valueNode,
                                          final long maxStalenessMs,
                                          final Map<PodProtocolKey, Double> deduplicated,
                                          final Instant[] earliestHolder) {
        Instant sampleTime = parseCheckedSampleTime(valueNode.get(0), maxStalenessMs);
        Double parsedValue = parseNonNegativeValue(valueNode.get(1), pod, protocol);
        if ((Objects.isNull(sampleTime) && maxStalenessMs > 0L) || Objects.isNull(parsedValue)) {
            return false;
        }
        if (Objects.nonNull(sampleTime) && isEarlierSample(sampleTime, earliestHolder[0])) {
            earliestHolder[0] = sampleTime;
        }
        deduplicated.merge(new PodProtocolKey(pod, protocol), parsedValue, Math::max);
        return true;
    }

    private static boolean isEarlierSample(final Instant candidate, final Instant currentEarliest) {
        return Objects.isNull(currentEarliest) || candidate.isBefore(currentEarliest);
    }

    private Instant parseCheckedSampleTime(final JsonNode timestampNode, final long maxStalenessMs) {
        try {
            Instant sampleTime = parseSampleTime(timestampNode);
            if (Objects.isNull(sampleTime) && maxStalenessMs > 0L) {
                LOG.warn("Missing Prometheus sample timestamp for metric: {}", ACTIVE_STREAMS_METRIC);
                return null;
            }
            return sampleTime;
        } catch (NumberFormatException e) {
            LOG.warn("Invalid Prometheus sample timestamp for metric: {}", ACTIVE_STREAMS_METRIC);
            return null;
        }
    }

    private Double parseNonNegativeValue(final JsonNode valueNode, final String pod, final String protocol) {
        try {
            double value = Double.parseDouble(valueNode.asText());
            if (!Double.isFinite(value) || value < 0.0D) {
                LOG.warn("Invalid active_streams value {} for pod={}, protocol={}", value, pod, protocol);
                return null;
            }
            return value;
        } catch (NumberFormatException e) {
            LOG.warn("Failed to parse active_streams value for pod={}, protocol={}", pod, protocol);
            return null;
        }
    }

    private MetricData aggregateCompleteActiveStreams(final Set<String> expectedPods,
                                                      final Map<PodProtocolKey, Double> deduplicated,
                                                      final Instant earliestSampleTime,
                                                      final boolean warned) {
        if (deduplicated.isEmpty()) {
            warnRateLimited(WARN_KEY_ACTIVE_STREAMS_INCOMPLETE,
                    "No active_streams samples matched expected Pods {}", expectedPods);
            return null;
        }
        List<String> missing = new ArrayList<>();
        for (String pod : new TreeSet<>(expectedPods)) {
            if (!deduplicated.containsKey(new PodProtocolKey(pod, PROTOCOL_SSE))) {
                missing.add(pod + "/" + PROTOCOL_SSE);
            }
            if (!deduplicated.containsKey(new PodProtocolKey(pod, PROTOCOL_WEBSOCKET))) {
                missing.add(pod + "/" + PROTOCOL_WEBSOCKET);
            }
        }
        if (!missing.isEmpty()) {
            warnRateLimited(WARN_KEY_ACTIVE_STREAMS_INCOMPLETE,
                    "Skipping scale-down: incomplete active_streams telemetry (missing or stale {} for expected Pods {})",
                    missing, expectedPods);
            return null;
        }
        clearWarnState(WARN_KEY_ACTIVE_STREAMS_INCOMPLETE);
        double total = 0.0D;
        for (Double val : deduplicated.values()) {
            total += val;
        }
        return Double.isFinite(total) ? new MetricData(ACTIVE_STREAMS_METRIC, total, earliestSampleTime, warned) : null;
    }

    private SourceFreshnessMode resolveSourceFreshnessMode() {
        return Objects.nonNull(scaleProperties) ? scaleProperties.getSourceFreshnessMode() : SourceFreshnessMode.OFF;
    }

    private long resolveMaxStalenessMs() {
        return Objects.nonNull(scaleProperties) ? scaleProperties.getMaxMetricStalenessMs() : 0L;
    }

    private void warnUnprovableOnce(final String metricName,
                                    final String formattedQuery,
                                    final SourceFreshnessMode mode,
                                    final long maxStalenessMs) {
        if (!unprovableQueriesWarned.add(mode.name() + '\n' + metricName + '\n' + formattedQuery)) {
            return;
        }
        if (mode == SourceFreshnessMode.STRICT) {
            LOG.warn("Cannot verify or enforce source scrape freshness <= {}ms on {} query '{}'. "
                            + "Strict freshness enforcement vetoes scale-down until the query carries an "
                            + "un-bypassed 'and [on()] (max(time() - timestamp(<selector>)) <= N)' guard within "
                            + "max-metric-staleness-ms or a bounded last_over_time(...).",
                    maxStalenessMs, metricName, formattedQuery);
            return;
        }
        if (TIMESTAMP_CALL_PATTERN.matcher(maskQuotedLiterals(formattedQuery)).find()) {
            LOG.warn("Custom explicit timestamp(...) guard on {} query '{}' could not be verified within "
                            + "{}ms (e.g., looser bound, non-selector argument, or bypassable union); running "
                            + "the query as written with its own guard plus the response timestamp check.",
                    metricName, formattedQuery, maxStalenessMs);
            return;
        }
        LOG.warn("Cannot enforce source scrape freshness on {} query '{}'. Falling back to the response timestamp "
                        + "check, which does not detect stale series inside the Prometheus lookback window. Add an "
                        + "'and on() (max(time() - timestamp(<selector>)) <= N)' guard or switch "
                        + "source-freshness-mode to close this gap.",
                metricName, formattedQuery);
    }

    static String enforceSourceFreshness(final String metricName,
                                         final String formattedQuery,
                                         final long maxMetricStalenessMs) {
        if (maxMetricStalenessMs <= 0L) {
            return formattedQuery;
        }
        String unquoted = maskQuotedLiterals(formattedQuery);
        if (hasBoundedTimestampGuard(unquoted, maxMetricStalenessMs)
                || isBoundedLastOverTime(unquoted, maxMetricStalenessMs)) {
            return formattedQuery;
        }
        String stalenessSec = formatSeconds(maxMetricStalenessMs);
        Matcher aggMatcher = AGG_WRAPPER_PATTERN.matcher(unquoted);
        if (aggMatcher.matches() && hasBalancedParentheses(aggMatcher.group(2))) {
            String guarded = enforceAggregatedFreshness(
                    formattedQuery, aggMatcher.group(2), aggMatcher.start(2), maxMetricStalenessMs, stalenessSec);
            if (Objects.nonNull(guarded)) {
                return guarded;
            }
        } else if (SINGLE_SELECTOR_PATTERN.matcher(unquoted).matches()) {
            String selector = formattedQuery.trim();
            return appendGlobalSourceFreshness(selector, selector, stalenessSec, " and on() ");
        }
        LOG.debug("Unable to automatically enforce or verify source scrape freshness <= {}s on custom {} query '{}'",
                stalenessSec, metricName, formattedQuery);
        return null;
    }

    private static String enforceAggregatedFreshness(final String formattedQuery,
                                                      final String innerUnquoted,
                                                      final int innerOffset,
                                                      final long maxMetricStalenessMs,
                                                      final String stalenessSec) {
        if (SINGLE_SELECTOR_PATTERN.matcher(innerUnquoted).matches()) {
            String selector = formattedQuery.substring(innerOffset, innerOffset + innerUnquoted.length()).trim();
            return appendGlobalSourceFreshness(formattedQuery.trim(), selector, stalenessSec, AND_JOIN);
        }
        if (isBoundedLastOverTime(innerUnquoted, maxMetricStalenessMs)) {
            return formattedQuery;
        }
        if (innerUnquoted.indexOf('[') < 0) {
            Matcher filteredMatcher = FILTERED_SELECTOR_PATTERN.matcher(innerUnquoted);
            if (filteredMatcher.matches()) {
                String lhsSelector = extractGroup(formattedQuery, innerOffset, filteredMatcher, 1);
                String matchModifier = Objects.nonNull(filteredMatcher.group(2))
                        ? extractGroup(formattedQuery, innerOffset, filteredMatcher, 2)
                        : null;
                String rhsSelector = extractGroup(formattedQuery, innerOffset, filteredMatcher, RHS_SELECTOR_GROUP);
                return appendFilteredSourceFreshness(
                        formattedQuery.trim(), lhsSelector, matchModifier, rhsSelector, stalenessSec);
            }
        }
        Matcher rateMatcher = RATE_WRAPPER_PATTERN.matcher(innerUnquoted);
        if (rateMatcher.matches() && SINGLE_SELECTOR_PATTERN.matcher(rateMatcher.group(1)).matches()) {
            String selector = extractGroup(formattedQuery, innerOffset, rateMatcher, 1);
            return appendGlobalSourceFreshness(formattedQuery.trim(), selector, stalenessSec, AND_JOIN);
        }
        return null;
    }

    private static String extractGroup(final String formattedQuery,
                                       final int innerOffset,
                                       final Matcher matcher,
                                       final int group) {
        return formattedQuery.substring(innerOffset + matcher.start(group), innerOffset + matcher.end(group)).trim();
    }

    private static boolean hasBoundedTimestampGuard(final String unquotedExpr, final long maxMetricStalenessMs) {
        List<String> andClauses = splitTopLevelAnd(stripOuterParens(unquotedExpr));
        if (Objects.isNull(andClauses) || andClauses.size() < 2) {
            return false;
        }
        for (int i = 1; i < andClauses.size(); i++) {
            if (isBoundedTimestampRhsClause(andClauses.get(i), maxMetricStalenessMs)) {
                return true;
            }
        }
        return false;
    }

    private static boolean isBoundedTimestampRhsClause(final String rawClause, final long maxMetricStalenessMs) {
        String clause = rawClause.trim();
        Matcher onMatcher = GLOBAL_ON_PREFIX_PATTERN.matcher(clause);
        if (onMatcher.matches()) {
            clause = onMatcher.group(1).trim();
        } else if (MODIFIER_PREFIX_PATTERN.matcher(clause).find()) {
            return false;
        }
        String inner = stripOuterParens(clause);
        if (matchesSingleTimestampBound(inner, maxMetricStalenessMs)) {
            return true;
        }
        return hasBoundedTimestampGuard(inner, maxMetricStalenessMs);
    }

    private static boolean matchesSingleTimestampBound(final String expr, final long maxMetricStalenessMs) {
        Matcher matcher = BOUNDED_TIMESTAMP_GUARD_PATTERN.matcher(expr);
        if (!matcher.matches() || !SINGLE_SELECTOR_PATTERN.matcher(matcher.group(1)).matches()) {
            return false;
        }
        try {
            BigDecimal thresholdMs = new BigDecimal(matcher.group(TIMESTAMP_BOUND_GROUP))
                    .multiply(BigDecimal.valueOf(MILLIS_PER_SECOND_LONG));
            boolean strictLt = "<".equals(matcher.group(TIMESTAMP_OP_GROUP));
            int lowerCmp = thresholdMs.compareTo(BigDecimal.ZERO);
            if (strictLt ? lowerCmp <= 0 : lowerCmp < 0) {
                return false;
            }
            return thresholdMs.compareTo(BigDecimal.valueOf(maxMetricStalenessMs)) <= 0;
        } catch (NumberFormatException ex) {
            return false;
        }
    }

    private static List<String> splitTopLevelAnd(final String expr) {
        List<String> parts = new ArrayList<>();
        int depth = 0;
        int segmentStart = 0;
        int i = 0;
        while (i < expr.length()) {
            depth = updateBracketDepth(depth, expr.charAt(i));
            if (depth < 0) {
                return null;
            }
            if (depth == 0) {
                if (matchesKeywordAt(expr, i, OP_OR) || matchesKeywordAt(expr, i, OP_UNLESS)) {
                    return null;
                }
                if (matchesKeywordAt(expr, i, OP_AND)) {
                    parts.add(expr.substring(segmentStart, i));
                    i += OP_AND.length();
                    segmentStart = i;
                    continue;
                }
            }
            i++;
        }
        if (depth != 0) {
            return null;
        }
        parts.add(expr.substring(segmentStart));
        return parts;
    }

    private static int updateBracketDepth(final int depth, final char ch) {
        if (ch == '(' || ch == '[' || ch == '{') {
            return depth + 1;
        }
        if (ch == ')' || ch == ']' || ch == '}') {
            return depth - 1;
        }
        return depth;
    }

    private static boolean matchesKeywordAt(final String expr, final int index, final String keyword) {
        int end = index + keyword.length();
        if (end > expr.length() || !expr.regionMatches(true, index, keyword, 0, keyword.length())) {
            return false;
        }
        boolean leftOk = index == 0 || !isPromIdentifierChar(expr.charAt(index - 1));
        boolean rightOk = end == expr.length() || !isPromIdentifierChar(expr.charAt(end));
        return leftOk && rightOk;
    }

    private static boolean isPromIdentifierChar(final char ch) {
        return Character.isLetterOrDigit(ch) || ch == '_' || ch == ':';
    }

    private static String stripOuterParens(final String expression) {
        String current = expression.trim();
        while (current.length() >= 2 && current.charAt(0) == '(' && current.charAt(current.length() - 1) == ')') {
            String candidate = current.substring(1, current.length() - 1);
            if (!hasBalancedParentheses(candidate)) {
                break;
            }
            current = candidate.trim();
        }
        return current;
    }

    private static boolean isBoundedLastOverTime(final String unquotedExpr, final long maxMetricStalenessMs) {
        Matcher matcher = LAST_OVER_TIME_PATTERN.matcher(unquotedExpr);
        if (!matcher.matches() || !SINGLE_SELECTOR_PATTERN.matcher(matcher.group(1)).matches()) {
            return false;
        }
        long durationMs = parsePromDurationMillis(matcher.group(2), matcher.group(DURATION_UNIT_GROUP));
        return durationMs > 0L && durationMs <= maxMetricStalenessMs;
    }

    private static long parsePromDurationMillis(final String value, final String unit) {
        Long unitMillis = DURATION_UNIT_MILLIS.get(unit);
        if (Objects.isNull(unitMillis)) {
            return Long.MAX_VALUE;
        }
        try {
            return Math.multiplyExact(Long.parseLong(value), unitMillis);
        } catch (NumberFormatException | ArithmeticException e) {
            return Long.MAX_VALUE;
        }
    }

    private static String appendFilteredSourceFreshness(final String baseQuery,
                                                        final String lhsSelector,
                                                        final String matchModifier,
                                                        final String rhsSelector,
                                                        final String stalenessSec) {
        String withLhs = appendGlobalSourceFreshness(baseQuery, lhsSelector, stalenessSec, AND_JOIN);
        String rhsScoped = Objects.nonNull(matchModifier)
                ? String.format(Locale.ROOT, "(timestamp(%s) and %s %s)", rhsSelector, matchModifier, lhsSelector)
                : String.format(Locale.ROOT, "(timestamp(%s) and %s)", rhsSelector, lhsSelector);
        return String.format(Locale.ROOT,
                "%s%s(max(time() - %s) <= %s)%s(max(%s - time()) <= %d)",
                withLhs, AND_JOIN, rhsScoped, stalenessSec, AND_JOIN, rhsScoped, MAX_FUTURE_SKEW_SECONDS);
    }

    private static boolean hasBalancedParentheses(final String expression) {
        int depth = 0;
        for (int i = 0; i < expression.length(); i++) {
            char ch = expression.charAt(i);
            if (ch == '(') {
                depth++;
            } else if (ch == ')') {
                depth--;
                if (depth < 0) {
                    return false;
                }
            }
        }
        return depth == 0;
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
        JsonNode jsonNode = executeRawQuery(metricName, query);
        return Objects.isNull(jsonNode) ? null : parseMetricData(metricName, jsonNode);
    }

    private JsonNode executeRawQuery(final String metricName, final String query) {
        HttpUrl baseUrl = HttpUrl.parse(prometheusProperties.getUrl());
        if (Objects.isNull(baseUrl)) {
            LOG.error("Invalid Prometheus URL: {}", prometheusProperties.getUrl());
            return null;
        }
        HttpUrl endpointUrl = baseUrl.newBuilder().addPathSegments("api/v1/query").build();
        Request request = query.length() > MAX_GET_QUERY_LENGTH
                ? new Request.Builder()
                        .url(endpointUrl)
                        .post(new FormBody.Builder().add("query", query).build())
                        .build()
                : new Request.Builder()
                        .url(endpointUrl.newBuilder().setQueryParameter("query", query).build())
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

    private String formatQuery(final String metricName, final String queryTemplate) {
        String namespace = deploymentProperties.getNamespace();
        String deploymentName = deploymentProperties.getName();
        PodRewritePlan rewritePlan = prepareBuiltInPodRewrite(queryTemplate);
        if (!rewritePlan.rewritten()) {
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
        int cursor = 0;
        int matchCount = 0;
        while (matcher.find()) {
            String placeholder = matcher.group(2);
            if (!"%2$s".equals(placeholder) && countUnindexedSpecifiers(queryTemplate, matcher.start(2)) != 1) {
                continue;
            }
            quoteChar = matcher.group(1).charAt(0);
            rewritten.append(queryTemplate, cursor, matcher.start());
            rewritten.append("pod=~").append(quoteChar).append("%3$s").append(quoteChar);
            cursor = matcher.end();
            matchCount++;
        }
        if (matchCount == 0) {
            return new PodRewritePlan(false, queryTemplate, quoteChar);
        }
        rewritten.append(queryTemplate, cursor, queryTemplate.length());
        return new PodRewritePlan(true, rewritten.toString(), quoteChar);
    }

    private static int countUnindexedSpecifiers(final String template, final int endExclusive) {
        Matcher matcher = UNINDEXED_FORMAT_SPECIFIER_PATTERN.matcher(template.substring(0, endExclusive));
        int count = 0;
        while (matcher.find()) {
            count++;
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
        PodSnapshot snapshot = Objects.nonNull(podDiscovery) ? podDiscovery.listActivePodsForQuery() : null;
        if (Objects.nonNull(snapshot) && snapshot.status() == LookupStatus.OK) {
            clearWarnState(WARN_KEY_TRUNCATION_FALLBACK);
            if (snapshot.activePodNames().isEmpty()) {
                LOG.info("Target Deployment {}/{} has zero active owned Pods; skipping rule metric {}",
                        deploymentProperties.getNamespace(), safeName, metricName);
                return null;
            }
            return joinEscapedPodNames(snapshot.activePodNames(), quoteChar);
        }
        warnRateLimited(WARN_KEY_TRUNCATION_FALLBACK,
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

    private static String escapePromQlLiteral(final String literal, final char quoteChar) {
        StringBuilder sb = new StringBuilder(literal.length());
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
            long maxStalenessMs = resolveMaxStalenessMs();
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

    private void warnRateLimited(final String key, final String format, final Object... args) {
        Instant now = clock.instant();
        boolean[] logNow = new boolean[1];
        lastWarnedAt.compute(key, (ignored, prev) -> {
            if (Objects.isNull(prev) || !now.isBefore(prev.plus(WARN_INTERVAL))) {
                logNow[0] = true;
                return now;
            }
            return prev;
        });
        if (logNow[0]) {
            LOG.warn(format, args);
        }
    }

    private void clearWarnState(final String key) {
        lastWarnedAt.remove(key);
    }

    private record PodProtocolKey(String pod, String protocol) {
    }

    private record PodRewritePlan(boolean rewritten, String template, char quoteChar) {
    }
}

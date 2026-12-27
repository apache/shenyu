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

package org.apache.shenyu.admin.scale.scaler;

import com.fasterxml.jackson.databind.JsonNode;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.config.properties.DeploymentProperties;
import org.apache.shenyu.admin.scale.collector.PrometheusQueryClient;
import org.apache.shenyu.admin.scale.collector.PrometheusQueryClient.ParsedSample;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.PrometheusProperties;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.monitor.RateLimitedWarnLogger;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Component;

import java.math.BigDecimal;
import java.time.Clock;
import java.time.Instant;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeSet;

/**
 * Fetches and reconciles complete per-Pod {@code shenyu_gateway_streams_active} telemetry
 * for {@link ActiveStreamsScaleDownGuard}.
 */
@Component
public class ActiveStreamsTelemetryClient {

    static final String ACTIVE_STREAMS_METRIC = "active_streams";

    private static final Logger LOG = LoggerFactory.getLogger(ActiveStreamsTelemetryClient.class);

    private static final String PROTOCOL_SSE = "sse";

    private static final String PROTOCOL_WEBSOCKET = "websocket";

    private static final String POD_PROTOCOL_SEPARATOR = "/";

    private static final int SECONDS_SCALE = 3;

    private static final String WARN_KEY_INVALID_INPUT = "active-streams-invalid-input";

    private static final String WARN_KEY_STALENESS_DISABLED = "active-streams-staleness-disabled";

    private static final String WARN_KEY_QUERY_FAILED = "active-streams-query-failed";

    private static final String WARN_KEY_WARNINGS = "active-streams-warnings";

    private static final String WARN_KEY_INCOMPLETE = "active-streams-incomplete";

    private final PrometheusProperties prometheusProperties;

    private final DeploymentProperties deploymentProperties;

    private final ScaleProperties scaleProperties;

    private final PrometheusQueryClient queryClient;

    private final RateLimitedWarnLogger warnLogger;

    @Autowired
    public ActiveStreamsTelemetryClient(final PrometheusProperties prometheusProperties,
                                        final DeploymentProperties deploymentProperties,
                                        final ScaleProperties scaleProperties) {
        this(prometheusProperties, deploymentProperties, scaleProperties, Clock.systemUTC());
    }

    public ActiveStreamsTelemetryClient(final PrometheusProperties prometheusProperties,
                                        final DeploymentProperties deploymentProperties,
                                        final ScaleProperties scaleProperties,
                                        final Clock clock) {
        this.prometheusProperties = Objects.requireNonNull(prometheusProperties, "prometheusProperties must not be null");
        this.deploymentProperties = Objects.requireNonNull(deploymentProperties, "deploymentProperties must not be null");
        this.scaleProperties = Objects.requireNonNull(scaleProperties, "scaleProperties must not be null");
        this.queryClient = new PrometheusQueryClient(prometheusProperties);
        this.warnLogger = new RateLimitedWarnLogger(
                LOG, Objects.nonNull(clock) ? clock : Clock.systemUTC(), RateLimitedWarnLogger.DEFAULT_WARN_INTERVAL);
    }

    /**
     * Query active SSE/WebSocket streams scoped to {@code expectedPods} and verify that every
     * expected Pod reports a valid, non-negative, timestamped series for both {@code sse} and
     * {@code websocket} protocols, deduplicating duplicate {@code (pod, protocol)} series via {@code max}.
     *
     * @param expectedPods active non-terminating Deployment-owned Pod names
     * @return summed active-stream sample with earliest timestamp, or {@code null} on any error or gap
     */
    public MetricData fetchCompleteActiveStreams(final Set<String> expectedPods) {
        String namespace = deploymentProperties.getNamespace();
        String podRegex = validateInputsAndBuildPodRegex(namespace, expectedPods);
        if (Objects.isNull(podRegex)) {
            return null;
        }
        String query = buildCompleteActiveStreamsQuery(namespace, podRegex);
        JsonNode jsonNode = queryClient.executeInstantQuery(
                ACTIVE_STREAMS_METRIC, query, warnLogger, WARN_KEY_QUERY_FAILED);
        if (Objects.isNull(jsonNode)) {
            return null;
        }
        return parseCompleteResponse(jsonNode, expectedPods);
    }

    private String validateInputsAndBuildPodRegex(final String namespace, final Set<String> expectedPods) {
        if (StringUtils.isBlank(prometheusProperties.getUrl()) || !isSafeNamespace(namespace)) {
            warnLogger.warn(WARN_KEY_INVALID_INPUT,
                    "Missing Prometheus URL or unsafe Kubernetes namespace '{}' for active_streams verification",
                    namespace);
            return null;
        }
        String podRegex = PrometheusQueryClient.joinEscapedPodNames(expectedPods);
        if (Objects.isNull(podRegex)) {
            warnLogger.warn(WARN_KEY_INVALID_INPUT,
                    "Expected Pod set is empty or contains an unsafe Pod name for active_streams verification");
            return null;
        }
        warnLogger.clear(WARN_KEY_INVALID_INPUT);
        return podRegex;
    }

    private static boolean isSafeNamespace(final String namespace) {
        return PrometheusQueryClient.isSafeResourceName(namespace) && namespace.indexOf('\\') < 0;
    }

    private String buildCompleteActiveStreamsQuery(final String namespace, final String podRegex) {
        String baseSelector = String.format(Locale.ROOT,
                "shenyu_gateway_streams_active{namespace='%s', pod=~'%s', protocol=~'%s|%s'}",
                namespace, podRegex, PROTOCOL_SSE, PROTOCOL_WEBSOCKET);
        long maxStalenessMs = scaleProperties.getMaxMetricStalenessMs();
        if (maxStalenessMs <= 0L) {
            warnLogger.warn(WARN_KEY_STALENESS_DISABLED,
                    "Active-stream scale-down guard is running with max-metric-staleness-ms={} (<= 0);"
                            + " inline PromQL source freshness filtering is disabled and relies on Prometheus lookback",
                    maxStalenessMs);
            return baseSelector;
        }
        warnLogger.clear(WARN_KEY_STALENESS_DISABLED);
        String stalenessSec = BigDecimal.valueOf(maxStalenessMs, SECONDS_SCALE).stripTrailingZeros().toPlainString();
        return String.format(Locale.ROOT,
                "(%s) and ((time() - timestamp(%s)) <= %s)",
                baseSelector, baseSelector, stalenessSec);
    }

    private MetricData parseCompleteResponse(final JsonNode jsonNode, final Set<String> expectedPods) {
        JsonNode resultNode = validateVectorResultNode(jsonNode);
        if (Objects.isNull(resultNode)) {
            return null;
        }
        boolean warned = PrometheusQueryClient.hasWarnings(jsonNode);
        if (warned) {
            warnLogger.warn(WARN_KEY_WARNINGS,
                    "Prometheus returned warnings for active_streams: {}; treating sample as degraded",
                    jsonNode.get("warnings"));
        } else {
            warnLogger.clear(WARN_KEY_WARNINGS);
        }
        SampleAccumulator accumulator = new SampleAccumulator();
        if (!collectExpectedSeries(resultNode, expectedPods, accumulator)) {
            return null;
        }
        return aggregateCompleteActiveStreams(expectedPods, accumulator, warned);
    }

    private JsonNode validateVectorResultNode(final JsonNode jsonNode) {
        if (!PrometheusQueryClient.isSuccessStatus(jsonNode)) {
            warnLogger.warn(WARN_KEY_QUERY_FAILED, "Prometheus returned non-success status for active_streams");
            return null;
        }
        JsonNode dataObject = jsonNode.path("data");
        String resultType = dataObject.path("resultType").asText("");
        if (!resultType.isEmpty() && !PrometheusQueryClient.RESULT_TYPE_VECTOR.equals(resultType)) {
            warnLogger.warn(WARN_KEY_QUERY_FAILED,
                    "Unsupported Prometheus resultType '{}' for active_streams", resultType);
            return null;
        }
        warnLogger.clear(WARN_KEY_QUERY_FAILED);
        JsonNode resultNode = dataObject.path("result");
        if (!resultNode.isArray() || resultNode.isEmpty()) {
            warnLogger.warn(WARN_KEY_INCOMPLETE,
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

    private boolean recordExpectedSeriesEntry(final JsonNode series,
                                              final Set<String> expectedPods,
                                              final SampleAccumulator accumulator) {
        JsonNode metricLabels = series.path("metric");
        String pod = metricLabels.path("pod").asText("");
        String protocol = metricLabels.path("protocol").asText("");
        if (!isExpectedPodProtocol(pod, protocol, expectedPods)) {
            return true;
        }
        ParsedSample sample = PrometheusQueryClient.parseSampleTuple(
                ACTIVE_STREAMS_METRIC + ":" + pod + POD_PROTOCOL_SEPARATOR + protocol,
                series.path("value"),
                true,
                true);
        if (Objects.isNull(sample)) {
            warnLogger.warn(WARN_KEY_QUERY_FAILED,
                    "Invalid active_streams sample tuple for pod={}, protocol={}", pod, protocol);
            return false;
        }
        if (Objects.isNull(accumulator.earliestSampleTime) || sample.sampleTime().isBefore(accumulator.earliestSampleTime)) {
            accumulator.earliestSampleTime = sample.sampleTime();
        }
        accumulator.deduplicated.merge(new PodProtocolKey(pod, protocol), sample.value(), Math::max);
        return true;
    }

    private static boolean isExpectedPodProtocol(final String pod,
                                                 final String protocol,
                                                 final Set<String> expectedPods) {
        boolean validProtocol = PROTOCOL_SSE.equals(protocol) || PROTOCOL_WEBSOCKET.equals(protocol);
        return expectedPods.contains(pod) && validProtocol;
    }

    private MetricData aggregateCompleteActiveStreams(final Set<String> expectedPods,
                                                      final SampleAccumulator accumulator,
                                                      final boolean warned) {
        if (accumulator.deduplicated.isEmpty()) {
            warnLogger.warn(WARN_KEY_INCOMPLETE,
                    "No active_streams samples matched expected Pods {}", expectedPods);
            return null;
        }
        List<String> missing = collectMissingPodProtocols(expectedPods, accumulator.deduplicated);
        if (!missing.isEmpty()) {
            warnLogger.warn(WARN_KEY_INCOMPLETE,
                    "Skipping scale-down: incomplete active_streams telemetry (missing or stale {} for expected Pods {})",
                    missing, expectedPods);
            return null;
        }
        warnLogger.clear(WARN_KEY_INCOMPLETE);
        double total = 0.0D;
        for (Double val : accumulator.deduplicated.values()) {
            total += val;
        }
        return Double.isFinite(total)
                ? new MetricData(ACTIVE_STREAMS_METRIC, total, accumulator.earliestSampleTime, warned)
                : null;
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

    private record PodProtocolKey(String pod, String protocol) {
    }

    private static final class SampleAccumulator {

        private final Map<PodProtocolKey, Double> deduplicated = new HashMap<>();

        private Instant earliestSampleTime;
    }
}

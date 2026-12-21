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

package org.apache.shenyu.admin.scale.monitor;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import org.apache.shenyu.admin.model.entity.ScaleRuleDO;
import org.apache.shenyu.admin.scale.collector.PrometheusMetricsProvider;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.PrometheusProperties;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.config.SourceFreshnessMode;
import org.apache.shenyu.admin.scale.monitor.observer.RuleObservation;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.slf4j.LoggerFactory;

import java.time.Clock;
import java.time.Instant;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Unit tests for {@link RuleSourceFreshnessGuard}.
 */
class RuleSourceFreshnessGuardTest {

    private static final String REQUEST_COUNT = "request_count";

    private static final String CPU_USAGE = "cpu_usage";

    private PrometheusMetricsProvider metricsProvider;

    private PrometheusProperties prometheusProperties;

    private ScaleProperties scaleProperties;

    private Instant now;

    private RuleSourceFreshnessGuard guard;

    @BeforeEach
    void setUp() {
        metricsProvider = mock(PrometheusMetricsProvider.class);
        prometheusProperties = new PrometheusProperties();
        prometheusProperties.setFreshnessQueries(Map.of(
                REQUEST_COUNT, "max(time() - timestamp(http_requests_total{namespace='%1$s', pod=~'%3$s'}))"));
        scaleProperties = new ScaleProperties();
        scaleProperties.setMaxMetricStalenessMs(60_000L);
        scaleProperties.setSourceFreshnessMode(SourceFreshnessMode.BEST_EFFORT);
        now = Instant.parse("2026-01-15T12:00:00Z");
        Clock clock = mock(Clock.class);
        when(clock.instant()).thenAnswer(inv -> now);
        guard = new RuleSourceFreshnessGuard(metricsProvider, prometheusProperties, scaleProperties, clock);
    }

    @Test
    void testStaleProbeAgeVetoesScaleDownAndExactBoundaryAllows() {
        List<RuleObservation> observations = List.of(observation(REQUEST_COUNT, "10"));
        when(metricsProvider.getSourceFreshnessAgeSeconds(REQUEST_COUNT))
                .thenReturn(new MetricData(REQUEST_COUNT, 60.1D, now, false));
        assertFalse(guard.isScaleDownAllowed(observations, now));

        when(metricsProvider.getSourceFreshnessAgeSeconds(REQUEST_COUNT))
                .thenReturn(new MetricData(REQUEST_COUNT, 60.0D, now, false));
        assertTrue(guard.isScaleDownAllowed(observations, now));
    }

    @Test
    void testEmptyErrorWarningFutureSkewAndInvalidProbeValuesFailClosed() {
        List<RuleObservation> observations = List.of(observation(REQUEST_COUNT, "10"));

        when(metricsProvider.getSourceFreshnessAgeSeconds(REQUEST_COUNT)).thenReturn(null);
        assertFalse(guard.isScaleDownAllowed(observations, now));

        when(metricsProvider.getSourceFreshnessAgeSeconds(REQUEST_COUNT))
                .thenReturn(new MetricData(REQUEST_COUNT, 5.0D, now, true));
        assertFalse(guard.isScaleDownAllowed(observations, now));

        when(metricsProvider.getSourceFreshnessAgeSeconds(REQUEST_COUNT))
                .thenReturn(new MetricData(REQUEST_COUNT, 5.0D, now.plusSeconds(61), false));
        assertFalse(guard.isScaleDownAllowed(observations, now));

        when(metricsProvider.getSourceFreshnessAgeSeconds(REQUEST_COUNT))
                .thenReturn(new MetricData(REQUEST_COUNT, 5.0D, now.minusSeconds(61), false));
        assertFalse(guard.isScaleDownAllowed(observations, now));

        when(metricsProvider.getSourceFreshnessAgeSeconds(REQUEST_COUNT))
                .thenReturn(new MetricData(REQUEST_COUNT, -0.5D, now, false));
        assertFalse(guard.isScaleDownAllowed(observations, now));

        when(metricsProvider.getSourceFreshnessAgeSeconds(REQUEST_COUNT))
                .thenReturn(new MetricData(REQUEST_COUNT, Double.NaN, now, false));
        assertFalse(guard.isScaleDownAllowed(observations, now));

        when(metricsProvider.getSourceFreshnessAgeSeconds(REQUEST_COUNT)).thenThrow(new IllegalStateException("boom"));
        assertFalse(guard.isScaleDownAllowed(observations, now));

        assertFalse(guard.isScaleDownAllowed(List.of(observation(" ", "10")), now));
    }

    @Test
    void testModesHandleMissingProbeAndOffSkipsConfiguredProbe() {
        assertEquals(SourceFreshnessMode.OFF, new ScaleProperties().getSourceFreshnessMode());

        List<RuleObservation> missingProbeRule = List.of(observation(CPU_USAGE, "10"));

        scaleProperties.setSourceFreshnessMode(SourceFreshnessMode.BEST_EFFORT);
        assertTrue(guard.isScaleDownAllowed(missingProbeRule, now));
        verifyNoInteractions(metricsProvider);

        scaleProperties.setSourceFreshnessMode(SourceFreshnessMode.STRICT);
        assertFalse(guard.isScaleDownAllowed(missingProbeRule, now));
        verifyNoInteractions(metricsProvider);

        scaleProperties.setSourceFreshnessMode(SourceFreshnessMode.OFF);
        assertTrue(guard.isScaleDownAllowed(List.of(observation(REQUEST_COUNT, "10")), now));
        verifyNoInteractions(metricsProvider);
    }

    @Test
    void testNonPositiveStalenessSkipsProbesInAllModes() {
        List<RuleObservation> observations = List.of(observation(REQUEST_COUNT, "10"));

        scaleProperties.setMaxMetricStalenessMs(0L);
        scaleProperties.setSourceFreshnessMode(SourceFreshnessMode.BEST_EFFORT);
        assertTrue(guard.isScaleDownAllowed(observations, now));
        scaleProperties.setSourceFreshnessMode(SourceFreshnessMode.STRICT);
        assertTrue(guard.isScaleDownAllowed(observations, now));

        scaleProperties.setMaxMetricStalenessMs(-1L);
        assertTrue(guard.isScaleDownAllowed(observations, now));
        verifyNoInteractions(metricsProvider);
    }

    @Test
    void testDuplicateMetricNamesProbedOnceAndNeutralRuleWithoutMinimumStillProbed() {
        prometheusProperties.setFreshnessQueries(Map.of(
                REQUEST_COUNT, "max(time() - timestamp(http_requests_total{namespace='%1$s', pod=~'%3$s'}))",
                CPU_USAGE, "time() - min(max by (pod) (timestamp(container_cpu_usage_seconds_total{namespace='%1$s', pod=~'%3$s'})))"));
        // CPU_USAGE has a blank minimum (NEUTRAL when below maximum) and must still be probed.
        List<RuleObservation> observations = List.of(
                observation(REQUEST_COUNT, "10"),
                observation(REQUEST_COUNT, "20"),
                observation(CPU_USAGE, null));
        when(metricsProvider.getSourceFreshnessAgeSeconds(REQUEST_COUNT))
                .thenReturn(new MetricData(REQUEST_COUNT, 10.0D, now, false));
        when(metricsProvider.getSourceFreshnessAgeSeconds(CPU_USAGE))
                .thenReturn(new MetricData(CPU_USAGE, 95.0D, now, false));

        assertFalse(guard.isScaleDownAllowed(observations, now));
        verify(metricsProvider, times(1)).getSourceFreshnessAgeSeconds(REQUEST_COUNT);
        verify(metricsProvider, times(1)).getSourceFreshnessAgeSeconds(CPU_USAGE);
    }

    @Test
    void testPerMetricWarningBucketsAndIndependentRecoveryWhenLaterMetricVetoes() {
        Logger logger = (Logger) LoggerFactory.getLogger(RuleSourceFreshnessGuard.class);
        ListAppender<ILoggingEvent> appender = new ListAppender<>();
        appender.start();
        logger.addAppender(appender);
        try {
            prometheusProperties.setFreshnessQueries(Map.of(
                    REQUEST_COUNT, "max(time() - timestamp(http_requests_total{namespace='%1$s', pod=~'%3$s'}))",
                    CPU_USAGE, "time() - min(max by (pod) (timestamp(container_cpu_usage_seconds_total{namespace='%1$s', pod=~'%3$s'})))"));
            List<RuleObservation> observations = List.of(
                    observation(REQUEST_COUNT, "10"),
                    observation(CPU_USAGE, "10"));
            when(metricsProvider.getSourceFreshnessAgeSeconds(REQUEST_COUNT))
                    .thenReturn(new MetricData(REQUEST_COUNT, 90.0D, now, false));
            when(metricsProvider.getSourceFreshnessAgeSeconds(CPU_USAGE))
                    .thenReturn(new MetricData(CPU_USAGE, 90.0D, now, false));

            // First stale round logs REQUEST_COUNT warning; repeat within 5m is suppressed.
            assertFalse(guard.isScaleDownAllowed(observations, now));
            assertEquals(1L, countWarningsContaining(appender, "oldest source sample for metric " + REQUEST_COUNT + " is "));
            assertFalse(guard.isScaleDownAllowed(observations, now.plusSeconds(10)));
            assertEquals(1L, countWarningsContaining(appender, "oldest source sample for metric " + REQUEST_COUNT + " is "));

            // REQUEST_COUNT recovers while CPU_USAGE vetoes; REQUEST_COUNT clears its own suppression immediately.
            when(metricsProvider.getSourceFreshnessAgeSeconds(REQUEST_COUNT))
                    .thenReturn(new MetricData(REQUEST_COUNT, 10.0D, now, false));
            assertFalse(guard.isScaleDownAllowed(observations, now.plusSeconds(20)));
            assertEquals(1L, countWarningsContaining(appender, "oldest source sample for metric " + CPU_USAGE + " is "));

            // REQUEST_COUNT turning stale again within 5m warns immediately (proving recovery cleared its bucket).
            when(metricsProvider.getSourceFreshnessAgeSeconds(REQUEST_COUNT))
                    .thenReturn(new MetricData(REQUEST_COUNT, 95.0D, now, false));
            assertFalse(guard.isScaleDownAllowed(observations, now.plusSeconds(30)));
            assertEquals(2L, countWarningsContaining(appender, "oldest source sample for metric " + REQUEST_COUNT + " is "));

            // Two distinct missing metrics under BEST_EFFORT use separate warning buckets and do not suppress each other.
            appender.list.clear();
            prometheusProperties.setFreshnessQueries(Map.of());
            scaleProperties.setSourceFreshnessMode(SourceFreshnessMode.BEST_EFFORT);
            assertTrue(guard.isScaleDownAllowed(observations, now.plusSeconds(40)));
            assertEquals(1L, countWarningsContaining(appender, "freshness-queries." + REQUEST_COUNT + ";"));
            assertEquals(1L, countWarningsContaining(appender, "freshness-queries." + CPU_USAGE + ";"));
        } finally {
            logger.detachAppender(appender);
            appender.stop();
        }
    }

    private static long countWarningsContaining(final ListAppender<ILoggingEvent> appender, final String token) {
        return appender.list.stream()
                .filter(event -> event.getLevel() == Level.WARN && event.getFormattedMessage().contains(token))
                .count();
    }

    private RuleObservation observation(final String metricName, final String minimum) {
        ScaleRuleDO rule = ScaleRuleDO.builder()
                .id(metricName)
                .metricName(metricName)
                .status(1)
                .sort(1)
                .minimum(minimum)
                .maximum("100")
                .build();
        return new RuleObservation(rule, new MetricData(metricName, 1.0D, now, false));
    }
}

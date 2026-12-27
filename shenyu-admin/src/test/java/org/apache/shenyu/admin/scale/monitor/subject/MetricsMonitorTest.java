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

package org.apache.shenyu.admin.scale.monitor.subject;

import org.apache.shenyu.admin.model.entity.ScaleRuleDO;
import org.apache.shenyu.admin.scale.collector.PrometheusMetricsProvider;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.PrometheusProperties;
import org.apache.shenyu.admin.scale.config.ScaleControllerMode;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery;
import org.apache.shenyu.admin.scale.monitor.RuleSourceFreshnessGuard;
import org.apache.shenyu.admin.scale.monitor.observer.Observer;
import org.apache.shenyu.admin.scale.monitor.observer.RuleObservation;
import org.apache.shenyu.admin.scale.monitor.observer.ScaleObserver;
import org.apache.shenyu.admin.scale.monitor.subject.cache.ScaleRuleCache;
import org.apache.shenyu.admin.scale.scaler.KubernetesScaler;
import org.apache.shenyu.admin.scale.scaler.dynamic.ScaleAction;
import org.apache.shenyu.admin.scale.scaler.dynamic.ScaleRuleEvaluator;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.verifyNoMoreInteractions;
import static org.mockito.Mockito.when;

/**
 * Tests for metric monitoring, round observer dispatch, and ownership checks.
 */
public final class MetricsMonitorTest {

    private static final String METRIC_NAME = "cpu_usage";

    private PrometheusMetricsProvider metricsProvider;

    private ScaleRuleCache scaleRuleCache;

    private KubernetesScaler kubernetesScaler;

    private ScaleProperties scaleProperties;

    private DeploymentPodDiscovery podDiscovery;

    private MetricsMonitor metricsMonitor;

    @BeforeEach
    public void setUp() {
        metricsProvider = mock(PrometheusMetricsProvider.class);
        scaleRuleCache = mock(ScaleRuleCache.class);
        kubernetesScaler = mock(KubernetesScaler.class);
        scaleProperties = new ScaleProperties();
        scaleProperties.setEnabled(true);
        scaleProperties.setStartupGraceMs(0L);
        scaleProperties.setScaleUpStabilizationMs(0L);
        scaleProperties.setScaleDownStabilizationMs(0L);
        scaleProperties.setMaxMetricStalenessMs(0L);
        final ScaleObserver scaleObserver = new ScaleObserver(
                kubernetesScaler,
                new ScaleRuleEvaluator(),
                scaleProperties,
                new RuleSourceFreshnessGuard(metricsProvider, new PrometheusProperties(), scaleProperties));
        podDiscovery = mock(DeploymentPodDiscovery.class);
        metricsMonitor = new MetricsMonitor(
                metricsProvider, scaleRuleCache, List.of(scaleObserver), scaleProperties, podDiscovery);
    }

    @Test
    public void testMetricAboveMaximumScalesUpOnce() throws Exception {
        prepareMetric(rule(1), 81.0);

        metricsMonitor.monitorMetrics();

        verify(kubernetesScaler).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP));
        verifyNoMoreInteractions(kubernetesScaler);
    }

    @Test
    public void testMetricBelowMinimumScalesDownOnce() throws Exception {
        prepareMetric(rule(1), 39.0);

        metricsMonitor.monitorMetrics();

        verify(kubernetesScaler).scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN));
        verifyNoMoreInteractions(kubernetesScaler);
    }

    @Test
    public void testMetricWithinBoundsDoesNotScale() {
        prepareMetric(rule(1), 60.0);

        metricsMonitor.monitorMetrics();

        verifyNoInteractions(kubernetesScaler);
    }

    @Test
    public void testMetricAtMinimumDoesNotScale() {
        prepareMetric(rule(1), 40.0);

        metricsMonitor.monitorMetrics();

        verifyNoInteractions(kubernetesScaler);
    }

    @Test
    public void testMetricAtMaximumDoesNotScale() {
        prepareMetric(rule(1), 80.0);

        metricsMonitor.monitorMetrics();

        verifyNoInteractions(kubernetesScaler);
    }

    @Test
    public void testDisabledAndNullStatusRulesAreNotEvaluated() {
        final ScaleRuleDO nullStatus = rule(0);
        nullStatus.setStatus(null);
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(rule(0), nullStatus));

        metricsMonitor.monitorMetrics();

        verifyNoInteractions(metricsProvider, kubernetesScaler);
    }

    @Test
    public void testNonAdminOwnershipSkipsMonitoring() {
        prepareMetric(rule(1), 95.0);

        scaleProperties.setController(ScaleControllerMode.EXTERNAL);
        metricsMonitor.monitorMetrics();

        scaleProperties.setController(null);
        scaleProperties.setEnabled(false);
        metricsMonitor.monitorMetrics();

        verifyNoInteractions(metricsProvider, kubernetesScaler);
    }

    @Test
    public void testRoundDispatchAndDefaultObserverFallbackWorkWithoutInstanceOf() {
        final Observer mockObserver = mock(Observer.class);
        final List<MetricData> fallbackReceived = new ArrayList<>();
        final Observer legacyObserver = (data, rule) -> fallbackReceived.add(data);
        final MetricsMonitor monitor = new MetricsMonitor(
                metricsProvider, scaleRuleCache, List.of(mockObserver, legacyObserver), scaleProperties, podDiscovery);
        final ScaleRuleDO rule = rule(1);
        final MetricData metricData = prepareMetric(rule, 60.0);

        monitor.monitorMetrics();
        monitor.onScalingStarted();
        monitor.onExternalScaleApplied();

        verify(mockObserver).updateRound(List.of(new RuleObservation(rule, metricData)));
        verify(mockObserver).onScalingStarted();
        verify(mockObserver).onExternalScaleApplied();
        verifyNoMoreInteractions(mockObserver);
        assertEquals(List.of(metricData), fallbackReceived);
    }

    @Test
    public void testRoundScopeRemainsOpenDuringObserverDispatchAndClosesOnFailure() {
        final AtomicBoolean closed = new AtomicBoolean(false);
        when(podDiscovery.openRoundScope()).thenReturn(() -> {
            closed.set(true);
        });
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(rule(1)));
        when(metricsProvider.getMetricData(METRIC_NAME)).thenAnswer(inv -> {
            assertFalse(closed.get(), "RoundScope must remain open during metric collection");
            return new MetricData(METRIC_NAME, 60.0, null, false);
        });
        final AtomicBoolean observerSawClosedScope = new AtomicBoolean(true);
        final Observer checkingObserver = new Observer() {
            @Override
            public void update(final MetricData metricData, final ScaleRuleDO rule) {
            }

            @Override
            public void updateRound(final List<RuleObservation> observations) {
                observerSawClosedScope.set(closed.get());
            }
        };
        final MetricsMonitor monitor = new MetricsMonitor(
                metricsProvider, scaleRuleCache, List.of(checkingObserver), scaleProperties, podDiscovery);

        monitor.monitorMetrics();
        assertFalse(observerSawClosedScope.get(), "RoundScope must remain open during observer dispatch");
        assertTrue(closed.get(), "RoundScope must close after observer dispatch completes");

        closed.set(false);
        final Observer failingObserver = new Observer() {
            @Override
            public void update(final MetricData metricData, final ScaleRuleDO rule) {
            }

            @Override
            public void updateRound(final List<RuleObservation> observations) {
                throw new AssertionError("fatal observer error");
            }
        };
        final MetricsMonitor failingObserverMonitor = new MetricsMonitor(
                metricsProvider, scaleRuleCache, List.of(failingObserver), scaleProperties, podDiscovery);
        assertThrows(AssertionError.class, failingObserverMonitor::monitorMetrics);
        assertTrue(closed.get(), "RoundScope must close even when observer throws");

        closed.set(false);
        when(metricsProvider.getMetricData(METRIC_NAME)).thenThrow(new AssertionError("fatal collection error"));
        assertThrows(AssertionError.class, monitor::monitorMetrics);
        assertTrue(closed.get(), "RoundScope must close even on collection error");
    }

    private MetricData prepareMetric(final ScaleRuleDO rule, final double value) {
        final MetricData metricData = new MetricData(METRIC_NAME, value, null, false);
        when(scaleRuleCache.getAllRules()).thenReturn(List.of(rule));
        when(metricsProvider.getMetricData(METRIC_NAME)).thenReturn(metricData);
        return metricData;
    }

    private ScaleRuleDO rule(final int status) {
        return ScaleRuleDO.builder()
                .id("rule")
                .metricName(METRIC_NAME)
                .sort(1)
                .status(status)
                .minimum("40")
                .maximum("80")
                .build();
    }
}

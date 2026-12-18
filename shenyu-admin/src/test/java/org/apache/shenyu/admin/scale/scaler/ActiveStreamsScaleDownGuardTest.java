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

import io.kubernetes.client.openapi.models.V1Deployment;
import org.apache.shenyu.admin.scale.collector.PrometheusMetricsProvider;
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.time.Clock;
import java.time.Instant;
import java.util.Optional;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Tests {@link ActiveStreamsScaleDownGuard} opt-in gating, threshold checks, and fail-closed telemetry rules.
 */
public final class ActiveStreamsScaleDownGuardTest {

    private ScaleProperties scaleProperties;

    private DeploymentPodDiscovery podDiscovery;

    private PrometheusMetricsProvider metricsProvider;

    private Instant now;

    private ActiveStreamsScaleDownGuard guard;

    @BeforeEach
    public void setUp() {
        scaleProperties = new ScaleProperties();
        scaleProperties.setBlockScaleDownWithActiveStreams(true);
        scaleProperties.setMaxMetricStalenessMs(60_000L);
        podDiscovery = mock(DeploymentPodDiscovery.class);
        metricsProvider = mock(PrometheusMetricsProvider.class);
        now = Instant.parse("2026-01-15T12:00:00Z");
        final Clock clock = mock(Clock.class);
        when(clock.instant()).thenAnswer(inv -> now);
        guard = new ActiveStreamsScaleDownGuard(scaleProperties, podDiscovery, metricsProvider, clock);
    }

    @Test
    public void testDisabledGuardAllowsWithoutCallingDiscoveryOrPrometheus() {
        scaleProperties.setBlockScaleDownWithActiveStreams(false);

        assertTrue(guard.isScaleDownAllowed(new V1Deployment(), 3));
        verifyNoInteractions(podDiscovery, metricsProvider);
    }

    @Test
    public void testUnavailablePodsVetoWithoutQueryingPrometheus() {
        final V1Deployment deployment = new V1Deployment();
        when(podDiscovery.listPodNamesForScaleDown(deployment, 2)).thenReturn(Optional.empty());

        assertFalse(guard.isScaleDownAllowed(deployment, 2));
        verifyNoInteractions(metricsProvider);
    }

    @Test
    public void testMissingTelemetryVetoesScaleDown() {
        final V1Deployment deployment = new V1Deployment();
        final Set<String> pods = Set.of("pod-1", "pod-2");
        when(podDiscovery.listPodNamesForScaleDown(deployment, 2)).thenReturn(Optional.of(pods));
        when(metricsProvider.getCompleteActiveStreamsData(pods)).thenReturn(null);

        assertFalse(guard.isScaleDownAllowed(deployment, 2));
        verify(metricsProvider, times(1)).getCompleteActiveStreamsData(pods);
    }

    @Test
    public void testStaleTelemetryVetoesScaleDown() {
        final V1Deployment deployment = new V1Deployment();
        final Set<String> pods = Set.of("pod-1", "pod-2");
        when(podDiscovery.listPodNamesForScaleDown(deployment, 2)).thenReturn(Optional.of(pods));
        when(metricsProvider.getCompleteActiveStreamsData(pods))
                .thenReturn(new MetricData("active_streams", 0.0D, now.minusSeconds(61), false));

        assertFalse(guard.isScaleDownAllowed(deployment, 2));
        verify(metricsProvider, times(1)).getCompleteActiveStreamsData(pods);
    }

    @Test
    public void testFutureSkewedTelemetryVetoesScaleDown() {
        final V1Deployment deployment = new V1Deployment();
        final Set<String> pods = Set.of("pod-1", "pod-2");
        when(podDiscovery.listPodNamesForScaleDown(deployment, 2)).thenReturn(Optional.of(pods));
        when(metricsProvider.getCompleteActiveStreamsData(pods))
                .thenReturn(new MetricData("active_streams", 0.0D, now.plusSeconds(61), false));

        assertFalse(guard.isScaleDownAllowed(deployment, 2));
        verify(metricsProvider, times(1)).getCompleteActiveStreamsData(pods);
    }

    @Test
    public void testWarnedTelemetryVetoesScaleDown() {
        final V1Deployment deployment = new V1Deployment();
        final Set<String> pods = Set.of("pod-1", "pod-2");
        when(podDiscovery.listPodNamesForScaleDown(deployment, 2)).thenReturn(Optional.of(pods));
        when(metricsProvider.getCompleteActiveStreamsData(pods))
                .thenReturn(new MetricData("active_streams", 0.0D, now, true));

        assertFalse(guard.isScaleDownAllowed(deployment, 2));
        verify(metricsProvider, times(1)).getCompleteActiveStreamsData(pods);
    }

    @Test
    public void testActiveStreamsThresholdVetoesAboveAndAllowsAtOrBelow() {
        final V1Deployment deployment = new V1Deployment();
        final Set<String> pods = Set.of("pod-1", "pod-2");
        when(podDiscovery.listPodNamesForScaleDown(deployment, 2)).thenReturn(Optional.of(pods));
        when(metricsProvider.getCompleteActiveStreamsData(pods))
                .thenReturn(new MetricData("active_streams", 1.0D, now, false));

        assertFalse(guard.isScaleDownAllowed(deployment, 2));

        scaleProperties.setMaxActiveStreamsForScaleDown(1L);
        assertTrue(guard.isScaleDownAllowed(deployment, 2));
        verify(metricsProvider, times(2)).getCompleteActiveStreamsData(pods);
    }
}

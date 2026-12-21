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
import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery.LookupStatus;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery.OwnedPod;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery.OwnedPodsSnapshot;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.time.Clock;
import java.time.Instant;
import java.util.List;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Tests {@link ActiveStreamsScaleDownGuard} opt-in gating, termination-grace policy,
 * replica-count verification, threshold clamping, and fail-closed telemetry rules.
 */
public final class ActiveStreamsScaleDownGuardTest {

    private ScaleProperties scaleProperties;

    private DeploymentPodDiscovery podDiscovery;

    private ActiveStreamsTelemetryClient telemetryClient;

    private Instant now;

    private ActiveStreamsScaleDownGuard guard;

    @BeforeEach
    public void setUp() {
        scaleProperties = new ScaleProperties();
        scaleProperties.setBlockScaleDownWithActiveStreams(true);
        scaleProperties.setMaxMetricStalenessMs(60_000L);
        podDiscovery = mock(DeploymentPodDiscovery.class);
        telemetryClient = mock(ActiveStreamsTelemetryClient.class);
        now = Instant.parse("2026-01-15T12:00:00Z");
        final Clock clock = mock(Clock.class);
        when(clock.instant()).thenAnswer(inv -> now);
        guard = new ActiveStreamsScaleDownGuard(scaleProperties, podDiscovery, telemetryClient, clock);
    }

    @Test
    public void testDisabledGuardAllowsWithoutCallingDiscoveryOrPrometheus() {
        scaleProperties.setBlockScaleDownWithActiveStreams(false);

        assertTrue(guard.isScaleDownAllowed(new V1Deployment(), 3));
        verifyNoInteractions(podDiscovery, telemetryClient);
    }

    @Test
    public void testUnavailableDiscoveryZeroPodsAndReplicaMismatchVetoWithoutQueryingPrometheus() {
        final V1Deployment deployment = new V1Deployment();
        when(podDiscovery.listOwnedPodsFresh(deployment))
                .thenReturn(new OwnedPodsSnapshot(LookupStatus.UNAVAILABLE, List.of()));
        assertFalse(guard.isScaleDownAllowed(deployment, 2));

        when(podDiscovery.listOwnedPodsFresh(deployment))
                .thenReturn(new OwnedPodsSnapshot(LookupStatus.OK, List.of()));
        assertFalse(guard.isScaleDownAllowed(deployment, 2));

        when(podDiscovery.listOwnedPodsFresh(deployment))
                .thenReturn(new OwnedPodsSnapshot(LookupStatus.OK, List.of(new OwnedPod("pod-1", null))));
        assertFalse(guard.isScaleDownAllowed(deployment, 2));

        verifyNoInteractions(telemetryClient);
    }

    @Test
    public void testTerminatingPodSlackBoundaryBlocksAtExact60sAndAllowsPast60s() {
        final V1Deployment deployment = new V1Deployment();
        final Instant deletionAtExactSlack = now.minusSeconds(60);
        when(podDiscovery.listOwnedPodsFresh(deployment)).thenReturn(new OwnedPodsSnapshot(
                LookupStatus.OK,
                List.of(
                        new OwnedPod("pod-1", null),
                        new OwnedPod("pod-2", null),
                        new OwnedPod("pod-terminating", deletionAtExactSlack))));

        // Exactly now == deletionTimestamp + 60s still blocks scale-down.
        assertFalse(guard.isScaleDownAllowed(deployment, 2));
        verifyNoInteractions(telemetryClient);

        // One millisecond past deletionTimestamp + 60s ignores overdue terminating Pod and allows verification.
        now = now.plusMillis(1);
        final Set<String> expectedPods = Set.of("pod-1", "pod-2");
        when(telemetryClient.fetchCompleteActiveStreams(expectedPods))
                .thenReturn(new MetricData("active_streams", 0.0D, now, false));
        assertTrue(guard.isScaleDownAllowed(deployment, 2));
        verify(telemetryClient, times(1)).fetchCompleteActiveStreams(expectedPods);
    }

    @Test
    public void testMissingStaleFutureSkewedAndWarnedTelemetryVetoScaleDown() {
        final V1Deployment deployment = new V1Deployment();
        final Set<String> pods = Set.of("pod-1", "pod-2");
        when(podDiscovery.listOwnedPodsFresh(deployment)).thenReturn(new OwnedPodsSnapshot(
                LookupStatus.OK, List.of(new OwnedPod("pod-1", null), new OwnedPod("pod-2", null))));

        when(telemetryClient.fetchCompleteActiveStreams(pods)).thenReturn(null);
        assertFalse(guard.isScaleDownAllowed(deployment, 2));

        when(telemetryClient.fetchCompleteActiveStreams(pods))
                .thenReturn(new MetricData("active_streams", 0.0D, now.minusSeconds(61), false));
        assertFalse(guard.isScaleDownAllowed(deployment, 2));

        when(telemetryClient.fetchCompleteActiveStreams(pods))
                .thenReturn(new MetricData("active_streams", 0.0D, now.plusSeconds(61), false));
        assertFalse(guard.isScaleDownAllowed(deployment, 2));

        when(telemetryClient.fetchCompleteActiveStreams(pods))
                .thenReturn(new MetricData("active_streams", 0.0D, now, true));
        assertFalse(guard.isScaleDownAllowed(deployment, 2));

        verify(telemetryClient, times(4)).fetchCompleteActiveStreams(pods);
    }

    @Test
    public void testThresholdAndNegativeClamping() {
        final V1Deployment deployment = new V1Deployment();
        final Set<String> pods = Set.of("pod-1", "pod-2");
        when(podDiscovery.listOwnedPodsFresh(deployment)).thenReturn(new OwnedPodsSnapshot(
                LookupStatus.OK, List.of(new OwnedPod("pod-1", null), new OwnedPod("pod-2", null))));

        // Negative threshold clamps to 0: value 0 allowed, value 1 vetoed.
        scaleProperties.setMaxActiveStreamsForScaleDown(-5L);
        when(telemetryClient.fetchCompleteActiveStreams(pods))
                .thenReturn(new MetricData("active_streams", 0.0D, now, false));
        assertTrue(guard.isScaleDownAllowed(deployment, 2));

        when(telemetryClient.fetchCompleteActiveStreams(pods))
                .thenReturn(new MetricData("active_streams", 1.0D, now, false));
        assertFalse(guard.isScaleDownAllowed(deployment, 2));

        scaleProperties.setMaxActiveStreamsForScaleDown(1L);
        assertTrue(guard.isScaleDownAllowed(deployment, 2));
        verify(telemetryClient, times(3)).fetchCompleteActiveStreams(pods);
    }
}

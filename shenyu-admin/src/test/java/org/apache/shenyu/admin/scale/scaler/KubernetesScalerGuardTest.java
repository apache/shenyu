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

import io.kubernetes.client.openapi.ApiException;
import io.kubernetes.client.openapi.apis.AppsV1Api;
import io.kubernetes.client.openapi.models.V1Deployment;
import io.kubernetes.client.openapi.models.V1DeploymentSpec;
import io.kubernetes.client.openapi.models.V1DeploymentStatus;
import io.kubernetes.client.openapi.models.V1ObjectMeta;
import io.kubernetes.client.openapi.models.V1Scale;
import io.kubernetes.client.openapi.models.V1ScaleSpec;
import org.apache.shenyu.admin.config.properties.DeploymentProperties;
import org.apache.shenyu.admin.scale.config.ScaleControllerMode;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.scaler.dynamic.ScaleAction;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.util.Optional;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyInt;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Tests single-writer ownership, replica clamping, DeploymentStatus gating, optimistic locking,
 * and write-gate fencing in {@link KubernetesScaler}.
 */
public final class KubernetesScalerGuardTest {

    private static final String DEPLOY_NAME = "shenyu-bootstrap";

    private static final String DEPLOY_NAMESPACE = "shenyu";

    private AppsV1Api appsV1Api;

    private DeploymentProperties deploymentProperties;

    private ScaleProperties scaleProperties;

    private ActiveStreamsScaleDownGuard activeStreamsScaleDownGuard;

    private KubernetesScaler scaler;

    @BeforeEach
    public void setUp() {
        appsV1Api = mock(AppsV1Api.class);
        deploymentProperties = new DeploymentProperties();
        deploymentProperties.setName(DEPLOY_NAME);
        deploymentProperties.setNamespace(DEPLOY_NAMESPACE);
        scaleProperties = new ScaleProperties();
        scaleProperties.setEnabled(true);
        scaleProperties.setController(ScaleControllerMode.ADMIN);
        scaleProperties.setMinReplicas(2);
        scaleProperties.setMaxReplicas(5);
        activeStreamsScaleDownGuard = permissiveGuard();
        scaler = new KubernetesScaler(
                Optional.of(appsV1Api), deploymentProperties, scaleProperties, activeStreamsScaleDownGuard);
    }

    @Test
    public void testExternalAndDisabledOwnershipRefuseAllWrites() throws Exception {
        scaleProperties.setController(ScaleControllerMode.EXTERNAL);
        assertFalse(scaler.scaleByNum(3));
        assertFalse(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP)));
        assertFalse(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN)));

        scaleProperties.setController(null);
        scaleProperties.setEnabled(false);
        assertFalse(scaler.scaleByNum(3));
        assertFalse(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP)));
        assertFalse(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN)));
        verifyNoInteractions(appsV1Api);
    }

    @Test
    public void testNullActionOrActionTypeReturnsFalseWithoutCallingKubernetes() throws Exception {
        assertFalse(scaler.scaleByAction(null));
        assertFalse(scaler.scaleByAction(new ScaleAction(null)));
        verifyNoInteractions(appsV1Api);
    }

    @Test
    public void testReplicaClampingAndScaleUpCeiling() throws Exception {
        assertTrue(scaler.scaleByNum(0));
        ArgumentCaptor<V1Scale> captor = ArgumentCaptor.forClass(V1Scale.class);
        verify(appsV1Api).replaceNamespacedDeploymentScale(eq(DEPLOY_NAME), eq(DEPLOY_NAMESPACE),
                captor.capture(), isNull(), isNull(), isNull(), isNull());
        assertEquals(2, captor.getValue().getSpec().getReplicas());
        assertEquals(DEPLOY_NAME, captor.getValue().getMetadata().getName());
        assertEquals(DEPLOY_NAMESPACE, captor.getValue().getMetadata().getNamespace());

        V1Scale atMax = new V1Scale().spec(new V1ScaleSpec().replicas(5));
        when(appsV1Api.readNamespacedDeploymentScale(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(atMax);
        assertFalse(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP)));

        // When explicit maxReplicas IS configured (5), explicit scaleByNum(50) and negative targets clamp to [min, max].
        assertTrue(scaler.scaleByNum(50));
        verify(appsV1Api, times(2)).replaceNamespacedDeploymentScale(
                eq(DEPLOY_NAME), eq(DEPLOY_NAMESPACE), captor.capture(), isNull(), isNull(), isNull(), isNull());
        assertEquals(5, captor.getValue().getSpec().getReplicas());
        assertTrue(scaler.scaleByNum(-3));
        verify(appsV1Api, times(3)).replaceNamespacedDeploymentScale(
                eq(DEPLOY_NAME), eq(DEPLOY_NAMESPACE), captor.capture(), isNull(), isNull(), isNull(), isNull());
        assertEquals(2, captor.getValue().getSpec().getReplicas());

        // When maxReplicas is omitted/0 (default), explicit scaleByNum(50) is NOT capped at 20, while dynamic SCALE_UP still caps at DEFAULT_MAX_REPLICAS (20).
        ScaleProperties defaultProps = new ScaleProperties();
        defaultProps.setEnabled(true);
        defaultProps.setController(ScaleControllerMode.ADMIN);
        KubernetesScaler defaultScaler = new KubernetesScaler(
                Optional.of(appsV1Api), deploymentProperties, defaultProps, activeStreamsScaleDownGuard);
        assertTrue(defaultScaler.scaleByNum(50));
        ArgumentCaptor<V1Scale> explicitCaptor = ArgumentCaptor.forClass(V1Scale.class);
        verify(appsV1Api, times(4)).replaceNamespacedDeploymentScale(
                eq(DEPLOY_NAME), eq(DEPLOY_NAMESPACE), explicitCaptor.capture(), isNull(), isNull(), isNull(), isNull());
        assertEquals(50, explicitCaptor.getValue().getSpec().getReplicas());

        when(appsV1Api.readNamespacedDeploymentScale(DEPLOY_NAME, DEPLOY_NAMESPACE, null))
                .thenReturn(new V1Scale().spec(new V1ScaleSpec().replicas(20)));
        assertFalse(defaultScaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP)));

        // When minReplicas > maxReplicas, effectiveMaxReplicas clamps up to effectiveMinReplicas.
        ScaleProperties invertedProps = new ScaleProperties();
        invertedProps.setEnabled(true);
        invertedProps.setController(ScaleControllerMode.ADMIN);
        invertedProps.setMinReplicas(6);
        invertedProps.setMaxReplicas(3);
        assertEquals(6, invertedProps.effectiveMaxReplicas());
        assertEquals(6, invertedProps.clampExplicitReplicas(2));
        assertEquals(6, invertedProps.clampDynamicReplicas(10));
    }

    @Test
    public void testDynamicScalePropagatesResourceVersionAndUidAndHonorsConflictAndWriteGate() throws Exception {
        V1Scale existingScale = new V1Scale()
                .metadata(new V1ObjectMeta().resourceVersion("rv-up-1").uid("uid-deploy-1"))
                .spec(new V1ScaleSpec().replicas(2));
        when(appsV1Api.readNamespacedDeploymentScale(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(existingScale);
        assertTrue(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP)));
        ArgumentCaptor<V1Scale> upCaptor = ArgumentCaptor.forClass(V1Scale.class);
        verify(appsV1Api).replaceNamespacedDeploymentScale(eq(DEPLOY_NAME), eq(DEPLOY_NAMESPACE),
                upCaptor.capture(), isNull(), isNull(), isNull(), isNull());
        assertEquals(3, upCaptor.getValue().getSpec().getReplicas());
        assertEquals("rv-up-1", upCaptor.getValue().getMetadata().getResourceVersion());
        assertEquals("uid-deploy-1", upCaptor.getValue().getMetadata().getUid());

        // Scale-down preserves Deployment resourceVersion/uid and returns false on 409 Conflict
        V1Deployment healthy = deployment(3, 2L, 2L, 3, 3, 3, null);
        healthy.getMetadata().resourceVersion("rv-down-9").uid("uid-deploy-1");
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(healthy);
        when(appsV1Api.replaceNamespacedDeploymentScale(eq(DEPLOY_NAME), eq(DEPLOY_NAMESPACE),
                any(V1Scale.class), isNull(), isNull(), isNull(), isNull()))
                .thenThrow(new ApiException(409, "Conflict"));
        assertFalse(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN)));

        // Write gate rejecting stale epoch aborts before calling Kubernetes PUT
        assertFalse(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN), write -> false));
        verify(appsV1Api, times(2)).replaceNamespacedDeploymentScale(
                eq(DEPLOY_NAME), eq(DEPLOY_NAMESPACE), any(V1Scale.class), isNull(), isNull(), isNull(), isNull());
        assertNull(upCaptor.getValue().getStatus());
    }

    @Test
    public void testRunWithWriteGateScopesFencingAndCleansUpAfterException() throws Exception {
        V1Scale existingScale = new V1Scale().spec(new V1ScaleSpec().replicas(2));
        when(appsV1Api.readNamespacedDeploymentScale(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(existingScale);

        AtomicBoolean gated = new AtomicBoolean(false);
        assertThrows(IllegalStateException.class, () -> scaler.runWithWriteGate(write -> {
            gated.set(true);
            return false;
        }, () -> {
            try {
                assertFalse(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP)));
            } catch (Exception ex) {
                throw new RuntimeException(ex);
            }
            throw new IllegalStateException("boom");
        }));

        assertTrue(gated.get());
        verify(appsV1Api, never()).replaceNamespacedDeploymentScale(any(), any(), any(), any(), any(), any(), any());

        // Thread-local gate must be cleared after exception so a subsequent call executes normally.
        assertTrue(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP)));
        verify(appsV1Api, times(1)).replaceNamespacedDeploymentScale(
                eq(DEPLOY_NAME), eq(DEPLOY_NAMESPACE), any(V1Scale.class), isNull(), isNull(), isNull(), isNull());

        // Nested gate temporarily overrides (or explicit gate overrides) outer gate, and restores outer gate on exit.
        AtomicBoolean outerUsed = new AtomicBoolean(false);
        scaler.runWithWriteGate(write -> {
            outerUsed.set(true);
            return write.getAsBoolean();
        }, () -> {
            scaler.runWithWriteGate(write -> false, () -> {
                try {
                    assertFalse(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP)));
                } catch (Exception ex) {
                    throw new RuntimeException(ex);
                }
            });
            try {
                // Explicit gate overrides active thread-local outer gate.
                assertFalse(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP), write -> false));
                assertFalse(outerUsed.get());
                // Outer gate restored cleanly once inner scope exits.
                assertTrue(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_UP)));
                assertTrue(outerUsed.get());
            } catch (Exception ex) {
                throw new RuntimeException(ex);
            }
        });
    }

    @Test
    public void testScaleDownUsesSingleDeploymentReadAndHandlesNullUnavailableReplicas() throws Exception {
        V1Deployment healthy = deployment(3, 2L, 2L, 3, 3, 3, null);
        healthy.getMetadata().resourceVersion("rv-42").uid("uid-42");
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(healthy);

        assertTrue(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN)));

        verify(appsV1Api, never()).readNamespacedDeploymentScale(any(), any(), any());
        ArgumentCaptor<V1Scale> captor = ArgumentCaptor.forClass(V1Scale.class);
        verify(appsV1Api).replaceNamespacedDeploymentScale(eq(DEPLOY_NAME), eq(DEPLOY_NAMESPACE),
                captor.capture(), isNull(), isNull(), isNull(), isNull());
        assertEquals(2, captor.getValue().getSpec().getReplicas());
        assertEquals(DEPLOY_NAME, captor.getValue().getMetadata().getName());
        assertEquals(DEPLOY_NAMESPACE, captor.getValue().getMetadata().getNamespace());
        assertEquals("rv-42", captor.getValue().getMetadata().getResourceVersion());
        assertEquals("uid-42", captor.getValue().getMetadata().getUid());
    }

    @Test
    public void testScaleDownBlockedOnUnobservedTerminatingRollingUnreadyMissingAndApiError() throws Exception {
        // observedGeneration < generation
        assertScaleDownBlocked(deployment(3, 3L, 2L, 3, 3, 3, null));
        // terminating Pods (status.replicas > spec.replicas)
        assertScaleDownBlocked(deployment(3, 2L, 2L, 4, 3, 3, null));
        // rolling update (updatedReplicas < spec.replicas)
        assertScaleDownBlocked(deployment(3, 2L, 2L, 3, 2, 3, null));
        // unready Pods (readyReplicas < spec.replicas)
        assertScaleDownBlocked(deployment(3, 2L, 2L, 3, 3, 2, null));
        // unavailable Pods
        assertScaleDownBlocked(deployment(3, 2L, 2L, 3, 3, 3, 1));
        // null spec or replicas (no NPE)
        assertScaleDownBlocked(new V1Deployment().status(new V1DeploymentStatus()));
        // at minReplicas floor
        assertScaleDownBlocked(deployment(2, 2L, 2L, 2, 2, 2, null));

        // ApiException
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null))
                .thenThrow(new ApiException("apiserver unreachable"));
        assertFalse(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN)));
        verify(appsV1Api, never()).replaceNamespacedDeploymentScale(any(), any(), any(), any(), any(), any(), any());
    }

    @Test
    public void testScaleDownAboveMaxReplicasStepsDownByOneInsteadOfJumpingToMax() throws Exception {
        // Replicas scaled to 50 by an explicit policy or kubectl scale while dynamic max-replicas=0 (default 20).
        scaleProperties.setMaxReplicas(0);
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null))
                .thenReturn(deployment(50, 2L, 2L, 50, 50, 50, 0));
        when(appsV1Api.replaceNamespacedDeploymentScale(eq(DEPLOY_NAME), eq(DEPLOY_NAMESPACE),
                any(V1Scale.class), isNull(), isNull(), isNull(), isNull())).thenReturn(new V1Scale());

        assertTrue(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN)));

        ArgumentCaptor<V1Scale> captor = ArgumentCaptor.forClass(V1Scale.class);
        verify(appsV1Api).replaceNamespacedDeploymentScale(eq(DEPLOY_NAME), eq(DEPLOY_NAMESPACE),
                captor.capture(), isNull(), isNull(), isNull(), isNull());
        assertEquals(49, captor.getValue().getSpec().getReplicas());
    }

    @Test
    public void testActiveStreamsGuardRunsOutsideWriteGateAndVetoesBeforeWrite() throws Exception {
        final ActiveStreamsScaleDownGuard guard = mock(ActiveStreamsScaleDownGuard.class);
        final KubernetesScaler guardedScaler = new KubernetesScaler(
                Optional.of(appsV1Api), deploymentProperties, scaleProperties, guard);
        final V1Deployment healthy = deployment(3, 2L, 2L, 3, 3, 3, 0);
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(healthy);

        final AtomicBoolean gateEntered = new AtomicBoolean(false);
        when(guard.isScaleDownAllowed(healthy, 3)).thenAnswer(inv -> {
            assertFalse(gateEntered.get(), "active-streams guard must execute outside writeGate");
            return false;
        });

        assertFalse(guardedScaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN), write -> {
            gateEntered.set(true);
            return write.getAsBoolean();
        }));
        assertFalse(gateEntered.get());
        verify(appsV1Api, never()).replaceNamespacedDeploymentScale(
                eq(DEPLOY_NAME), eq(DEPLOY_NAMESPACE), any(V1Scale.class), isNull(), isNull(), isNull(), isNull());

        when(guard.isScaleDownAllowed(healthy, 3)).thenAnswer(inv -> {
            assertFalse(gateEntered.get(), "active-streams guard must execute before entering writeGate");
            return true;
        });
        when(appsV1Api.replaceNamespacedDeploymentScale(eq(DEPLOY_NAME), eq(DEPLOY_NAMESPACE),
                any(V1Scale.class), isNull(), isNull(), isNull(), isNull())).thenReturn(new V1Scale());

        assertTrue(guardedScaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN), write -> {
            gateEntered.set(true);
            return write.getAsBoolean();
        }));
        assertTrue(gateEntered.get());
        verify(appsV1Api).replaceNamespacedDeploymentScale(
                eq(DEPLOY_NAME), eq(DEPLOY_NAMESPACE), any(V1Scale.class), isNull(), isNull(), isNull(), isNull());
    }

    @Test
    public void testActiveStreamsGuardIsSkippedForScaleByNumReadinessVetoAndMinReplicas() throws Exception {
        final ActiveStreamsScaleDownGuard guard = mock(ActiveStreamsScaleDownGuard.class);
        final KubernetesScaler guardedScaler = new KubernetesScaler(
                Optional.of(appsV1Api), deploymentProperties, scaleProperties, guard);

        assertTrue(guardedScaler.scaleByNum(4));

        // Readiness veto (readyReplicas < spec.replicas)
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null))
                .thenReturn(deployment(3, 2L, 2L, 3, 3, 2, 0));
        assertFalse(guardedScaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN)));

        // Already at minReplicas (2)
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null))
                .thenReturn(deployment(2, 2L, 2L, 2, 2, 2, 0));
        assertFalse(guardedScaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN)));

        verifyNoInteractions(guard);
    }

    private ActiveStreamsScaleDownGuard permissiveGuard() {
        final ActiveStreamsScaleDownGuard guard = mock(ActiveStreamsScaleDownGuard.class);
        when(guard.isScaleDownAllowed(any(), anyInt())).thenReturn(true);
        return guard;
    }

    private void assertScaleDownBlocked(final V1Deployment candidate) throws Exception {
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(candidate);
        assertFalse(scaler.scaleByAction(new ScaleAction(ScaleAction.ActionType.SCALE_DOWN)));
    }

    private V1Deployment deployment(final int specReplicas,
                                    final Long generation,
                                    final Long observedGeneration,
                                    final Integer statusReplicas,
                                    final Integer updatedReplicas,
                                    final Integer readyReplicas,
                                    final Integer unavailableReplicas) {
        return new V1Deployment()
                .metadata(new V1ObjectMeta().generation(generation))
                .spec(new V1DeploymentSpec().replicas(specReplicas))
                .status(new V1DeploymentStatus()
                        .observedGeneration(observedGeneration)
                        .replicas(statusReplicas)
                        .updatedReplicas(updatedReplicas)
                        .readyReplicas(readyReplicas)
                        .unavailableReplicas(unavailableReplicas));
    }
}

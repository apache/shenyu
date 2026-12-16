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
import io.kubernetes.client.openapi.apis.CoreV1Api;
import io.kubernetes.client.openapi.models.V1Deployment;
import io.kubernetes.client.openapi.models.V1DeploymentSpec;
import io.kubernetes.client.openapi.models.V1LabelSelector;
import io.kubernetes.client.openapi.models.V1LabelSelectorRequirement;
import io.kubernetes.client.openapi.models.V1ListMeta;
import io.kubernetes.client.openapi.models.V1ObjectMeta;
import io.kubernetes.client.openapi.models.V1OwnerReference;
import io.kubernetes.client.openapi.models.V1Pod;
import io.kubernetes.client.openapi.models.V1PodList;
import io.kubernetes.client.openapi.models.V1PodStatus;
import org.apache.shenyu.admin.config.properties.DeploymentProperties;
import org.apache.shenyu.admin.scale.config.ScaleControllerMode;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.apache.shenyu.admin.scale.scaler.DeploymentPodDiscovery.LookupStatus;
import org.apache.shenyu.admin.scale.scaler.DeploymentPodDiscovery.PodSnapshot;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.time.Clock;
import java.time.Instant;
import java.time.OffsetDateTime;
import java.time.ZoneOffset;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Tests {@link DeploymentPodDiscovery} ownerReference filtering, pagination,
 * bounded terminating-Pod blocking, round caching, and RBAC failure handling.
 */
public final class DeploymentPodDiscoveryTest {

    private static final String DEPLOY_NAME = "gateway";

    private static final String DEPLOY_NAMESPACE = "shenyu";

    private AppsV1Api appsV1Api;

    private CoreV1Api coreV1Api;

    private DeploymentProperties deploymentProperties;

    private ScaleProperties scaleProperties;

    private Instant now;

    private DeploymentPodDiscovery discovery;

    @BeforeEach
    public void setUp() {
        appsV1Api = mock(AppsV1Api.class);
        coreV1Api = mock(CoreV1Api.class);
        deploymentProperties = new DeploymentProperties();
        deploymentProperties.setName(DEPLOY_NAME);
        deploymentProperties.setNamespace(DEPLOY_NAMESPACE);
        scaleProperties = new ScaleProperties();
        scaleProperties.setEnabled(true);
        scaleProperties.setController(ScaleControllerMode.ADMIN);
        now = Instant.parse("2026-01-15T12:00:00Z");
        final Clock clock = mock(Clock.class);
        when(clock.instant()).thenAnswer(inv -> now);
        discovery = new DeploymentPodDiscovery(
                Optional.of(appsV1Api), Optional.of(coreV1Api), deploymentProperties, scaleProperties, clock);
    }

    @Test
    public void testFiltersByOwnerReferencePaginatesAndExcludesCanaryAndTerminalPods() throws Exception {
        final V1Deployment deployment = deploymentWithSelector();
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway,tier=edge,env in (prod,staging),!canary"), isNull(), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList()
                        .metadata(new V1ListMeta()._continue("page-2"))
                        .items(List.of(
                                ownedPod("gateway-6b9f7b5c8d-aaaaa", DEPLOY_NAME, "6b9f7b5c8d", "Running", null),
                                // Same shared label selector, but owned by gateway-canary's ReplicaSet -> MUST be excluded
                                ownedPod("gateway-canary-7c8d9e1f2a-ccccc", "gateway-canary", "7c8d9e1f2a", "Running", null),
                                // Evicted / terminal pods MUST be excluded
                                ownedPod("gateway-6b9f7b5c8d-evict", DEPLOY_NAME, "6b9f7b5c8d", "Failed", null),
                                ownedPod("gateway-6b9f7b5c8d-done1", DEPLOY_NAME, "6b9f7b5c8d", "Succeeded", null))));
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), eq("page-2"), isNull(),
                eq("app=gateway,tier=edge,env in (prod,staging),!canary"), isNull(), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList()
                        .metadata(new V1ListMeta())
                        .items(List.of(
                                ownedPod("gateway-6b9f7b5c8d-bbbbb", DEPLOY_NAME, "6b9f7b5c8d", "Running", null))));

        final Optional<Set<String>> result = discovery.listPodNamesForScaleDown(deployment, 2);

        assertTrue(result.isPresent());
        assertEquals(Set.of("gateway-6b9f7b5c8d-aaaaa", "gateway-6b9f7b5c8d-bbbbb"), result.get());
    }

    @Test
    public void testTerminatingPodBlocksWithinGracePlusSlackAndUnblocksWhenOverdue() throws Exception {
        final V1Deployment deployment = deploymentWithSimpleSelector();
        final OffsetDateTime deletionDeadline = OffsetDateTime.ofInstant(now.plusSeconds(30), ZoneOffset.UTC);
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), isNull(), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList().items(List.of(
                        ownedPod("gateway-6b9f7b5c8d-aaa11", DEPLOY_NAME, "6b9f7b5c8d", "Running", null),
                        ownedPod("gateway-6b9f7b5c8d-bbb22", DEPLOY_NAME, "6b9f7b5c8d", "Running", null),
                        ownedPod("gateway-6b9f7b5c8d-term1", DEPLOY_NAME, "6b9f7b5c8d", "Running", deletionDeadline))));

        // Still within deletionTimestamp + 60s slack -> blocks scale-down
        assertTrue(discovery.listPodNamesForScaleDown(deployment, 2).isEmpty());

        // Exactly at deletionTimestamp + 60s -> still blocks
        now = deletionDeadline.toInstant().plusSeconds(60);
        assertTrue(discovery.listPodNamesForScaleDown(deployment, 2).isEmpty());

        // Past deletionTimestamp + 60s slack -> overdue terminating Pod neither blocks nor counts as active
        now = deletionDeadline.toInstant().plusSeconds(61);
        final Optional<Set<String>> unblocked = discovery.listPodNamesForScaleDown(deployment, 2);
        assertTrue(unblocked.isPresent());
        assertEquals(Set.of("gateway-6b9f7b5c8d-aaa11", "gateway-6b9f7b5c8d-bbb22"), unblocked.get());
    }

    @Test
    public void testRoundScopeReusesSinglePodListingAcrossMultipleLookups() throws Exception {
        final V1Deployment deployment = deploymentWithSimpleSelector();
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(deployment);
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), isNull(), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList().items(List.of(
                        ownedPod("gateway-6b9f7b5c8d-aaa11", DEPLOY_NAME, "6b9f7b5c8d", "Running", null),
                        ownedPod("gateway-6b9f7b5c8d-bbb22", DEPLOY_NAME, "6b9f7b5c8d", "Running", null))));

        try (DeploymentPodDiscovery.RoundScope ignored = discovery.openRoundScope()) {
            final PodSnapshot first = discovery.listActivePodsForQuery();
            final PodSnapshot second = discovery.listActivePodsForQuery();
            final Optional<Set<String>> scaleDownPods = discovery.listPodNamesForScaleDown(deployment, 2);

            assertEquals(LookupStatus.OK, first.status());
            assertEquals(first.activePodNames(), second.activePodNames());
            assertTrue(scaleDownPods.isPresent());
            assertEquals(2, scaleDownPods.get().size());
        }

        verify(appsV1Api, times(1)).readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null);
        verify(coreV1Api, times(1)).listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), isNull(), isNull(), isNull(), isNull(), isNull(), isNull());
    }

    @Test
    public void testRoundScopeRefreshesSnapshotWhenDeploymentVersionChanges() throws Exception {
        final V1Deployment oldDeployment = deploymentWithSimpleSelector();
        final V1Deployment newDeployment = new V1Deployment()
                .metadata(new V1ObjectMeta().name(DEPLOY_NAME).uid("uid-1").resourceVersion("rv-2"))
                .spec(new V1DeploymentSpec().selector(new V1LabelSelector().matchLabels(Map.of("app", "gateway"))));
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(oldDeployment);
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), isNull(), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList().items(List.of(
                        ownedPod("gateway-oldhash111-pod1", DEPLOY_NAME, "oldhash111", "Running", null),
                        ownedPod("gateway-oldhash111-pod2", DEPLOY_NAME, "oldhash111", "Running", null))))
                .thenReturn(new V1PodList().items(List.of(
                        ownedPod("gateway-newhash222-pod1", DEPLOY_NAME, "newhash222", "Running", null),
                        ownedPod("gateway-newhash222-pod2", DEPLOY_NAME, "newhash222", "Running", null))));

        try (DeploymentPodDiscovery.RoundScope ignored = discovery.openRoundScope()) {
            final PodSnapshot queried = discovery.listActivePodsForQuery();
            assertEquals(Set.of("gateway-oldhash111-pod1", "gateway-oldhash111-pod2"), queried.activePodNames());

            final Optional<Set<String>> scaleDownPods = discovery.listPodNamesForScaleDown(newDeployment, 2);
            assertTrue(scaleDownPods.isPresent());
            assertEquals(Set.of("gateway-newhash222-pod1", "gateway-newhash222-pod2"), scaleDownPods.get());
        }

        verify(coreV1Api, times(2)).listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), isNull(), isNull(), isNull(), isNull(), isNull(), isNull());
    }

    @Test
    public void testMissingCoreClientOrForbiddenReturnsUnavailableAndEmptyScaleDown() throws Exception {
        final V1Deployment deployment = deploymentWithSimpleSelector();
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(deployment);
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), isNull(), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenThrow(new ApiException(403, "Forbidden"));

        assertEquals(LookupStatus.UNAVAILABLE, discovery.listActivePodsForQuery().status());
        assertTrue(discovery.listPodNamesForScaleDown(deployment, 2).isEmpty());

        final DeploymentPodDiscovery noCore = new DeploymentPodDiscovery(
                Optional.of(appsV1Api), Optional.empty(), deploymentProperties, scaleProperties);
        assertEquals(LookupStatus.UNAVAILABLE, noCore.listActivePodsForQuery().status());
        assertTrue(noCore.listPodNamesForScaleDown(deployment, 2).isEmpty());
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testOverdueTerminatingWarnKeyIsPrunedAfterPodDisappears() throws Exception {
        final V1Deployment deployment = deploymentWithSimpleSelector();
        final OffsetDateTime overdueDeadline = OffsetDateTime.ofInstant(now.minusSeconds(120), ZoneOffset.UTC);
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), isNull(), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList().items(List.of(
                        ownedPod("gateway-6b9f7b5c8d-aaa11", DEPLOY_NAME, "6b9f7b5c8d", "Running", null),
                        ownedPod("gateway-6b9f7b5c8d-stuck", DEPLOY_NAME, "6b9f7b5c8d", "Running", overdueDeadline))))
                .thenReturn(new V1PodList().items(List.of(
                        ownedPod("gateway-6b9f7b5c8d-aaa11", DEPLOY_NAME, "6b9f7b5c8d", "Running", null))));

        final Optional<Set<String>> first = discovery.listPodNamesForScaleDown(deployment, 1);
        assertTrue(first.isPresent());
        final var field = DeploymentPodDiscovery.class.getDeclaredField("lastWarnedAt");
        field.setAccessible(true);
        final ConcurrentHashMap<String, Instant> warnMap = (ConcurrentHashMap<String, Instant>) field.get(discovery);
        assertTrue(warnMap.containsKey("overdue:gateway-6b9f7b5c8d-stuck"));

        final Optional<Set<String>> second = discovery.listPodNamesForScaleDown(deployment, 1);
        assertTrue(second.isPresent());
        assertFalse(warnMap.containsKey("overdue:gateway-6b9f7b5c8d-stuck"));
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testExpiredOverdueWarnKeysArePrunedEvenWhenLaterPageFails() throws Exception {
        final V1Deployment deployment = deploymentWithSimpleSelector();
        final OffsetDateTime overdueDeadline = OffsetDateTime.ofInstant(now.minusSeconds(120), ZoneOffset.UTC);
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), isNull(), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList()
                        .metadata(new V1ListMeta()._continue("page-2"))
                        .items(List.of(ownedPod("gateway-6b9f7b5c8d-stuck1", DEPLOY_NAME, "6b9f7b5c8d", "Running", overdueDeadline))))
                .thenReturn(new V1PodList()
                        .metadata(new V1ListMeta()._continue("page-2"))
                        .items(List.of(ownedPod("gateway-6b9f7b5c8d-stuck2", DEPLOY_NAME, "6b9f7b5c8d", "Running", overdueDeadline))));
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), eq("page-2"), isNull(),
                eq("app=gateway"), isNull(), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenThrow(new ApiException(500, "temporary page-2 error"));

        assertTrue(discovery.listPodNamesForScaleDown(deployment, 1).isEmpty());
        final var field = DeploymentPodDiscovery.class.getDeclaredField("lastWarnedAt");
        field.setAccessible(true);
        final ConcurrentHashMap<String, Instant> warnMap = (ConcurrentHashMap<String, Instant>) field.get(discovery);
        assertTrue(warnMap.containsKey("overdue:gateway-6b9f7b5c8d-stuck1"));

        // Advance past WARN_INTERVAL; even if page-2 keeps failing, expired overdue keys are pruned.
        now = now.plusSeconds(301);
        assertTrue(discovery.listPodNamesForScaleDown(deployment, 1).isEmpty());
        assertFalse(warnMap.containsKey("overdue:gateway-6b9f7b5c8d-stuck1"));
        assertTrue(warnMap.containsKey("overdue:gateway-6b9f7b5c8d-stuck2"));
    }

    @Test
    public void testReadDeploymentFailureCachesUnavailableInRoundScopeWithoutBlockingScaleDown() throws Exception {
        final V1Deployment freshDeployment = deploymentWithSimpleSelector();
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null))
                .thenThrow(new ApiException(500, "temporary error"));
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), isNull(), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList().items(List.of(
                        ownedPod("gateway-6b9f7b5c8d-aaa11", DEPLOY_NAME, "6b9f7b5c8d", "Running", null))));

        try (DeploymentPodDiscovery.RoundScope ignored = discovery.openRoundScope()) {
            assertEquals(LookupStatus.UNAVAILABLE, discovery.listActivePodsForQuery().status());
            assertEquals(LookupStatus.UNAVAILABLE, discovery.listActivePodsForQuery().status());
            final Optional<Set<String>> scaleDownPods = discovery.listPodNamesForScaleDown(freshDeployment, 1);
            assertTrue(scaleDownPods.isPresent());
            assertEquals(Set.of("gateway-6b9f7b5c8d-aaa11"), scaleDownPods.get());
        }

        verify(appsV1Api, times(1)).readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null);
    }

    private V1Deployment deploymentWithSelector() {
        return new V1Deployment()
                .metadata(new V1ObjectMeta().name(DEPLOY_NAME))
                .spec(new V1DeploymentSpec().selector(new V1LabelSelector()
                        .matchLabels(Map.of("tier", "edge", "app", "gateway"))
                        .matchExpressions(List.of(
                                new V1LabelSelectorRequirement().key("env").operator("In").values(List.of("prod", "staging")),
                                new V1LabelSelectorRequirement().key("canary").operator("DoesNotExist")))));
    }

    private V1Deployment deploymentWithSimpleSelector() {
        return new V1Deployment()
                .metadata(new V1ObjectMeta().name(DEPLOY_NAME).uid("uid-1").resourceVersion("rv-1"))
                .spec(new V1DeploymentSpec().selector(new V1LabelSelector()
                        .matchLabels(Map.of("app", "gateway"))));
    }

    private V1Pod ownedPod(final String podName,
                           final String ownerDeploy,
                           final String templateHash,
                           final String phase,
                           final OffsetDateTime deletionTimestamp) {
        return new V1Pod()
                .metadata(new V1ObjectMeta()
                        .name(podName)
                        .labels(Map.of("pod-template-hash", templateHash))
                        .deletionTimestamp(deletionTimestamp)
                        .ownerReferences(List.of(new V1OwnerReference()
                                .kind("ReplicaSet")
                                .name(ownerDeploy + "-" + templateHash))))
                .status(new V1PodStatus().phase(phase));
    }
}

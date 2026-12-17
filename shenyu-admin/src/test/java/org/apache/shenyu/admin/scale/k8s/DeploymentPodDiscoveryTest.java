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

package org.apache.shenyu.admin.scale.k8s;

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
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery.LookupStatus;
import org.apache.shenyu.admin.scale.k8s.DeploymentPodDiscovery.PodSnapshot;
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

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.ArgumentMatchers.isNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Tests {@link DeploymentPodDiscovery} ownerReference filtering, pagination,
 * round caching, and RBAC failure handling for PromQL query resolution.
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
    public void testFiltersByOwnerReferencePaginatesAndExcludesCanaryTerminalAndTerminatingPods() throws Exception {
        final V1Deployment deployment = deploymentWithSelector();
        final OffsetDateTime deletionDeadline = OffsetDateTime.ofInstant(now.plusSeconds(30), ZoneOffset.UTC);
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(deployment);
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway,tier=edge,env in (prod,staging),!canary"), eq(500), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList()
                        .metadata(new V1ListMeta()._continue("page-2"))
                        .items(List.of(
                                ownedPod("gateway-6b9f7b5c8d-aaaaa", DEPLOY_NAME, "6b9f7b5c8d", "Running", null),
                                // Same shared label selector, but owned by gateway-canary's ReplicaSet -> MUST be excluded
                                ownedPod("gateway-canary-7c8d9e1f2a-ccccc", "gateway-canary", "7c8d9e1f2a", "Running", null),
                                // Evicted / terminal / terminating pods MUST be excluded
                                ownedPod("gateway-6b9f7b5c8d-evict", DEPLOY_NAME, "6b9f7b5c8d", "Failed", null),
                                ownedPod("gateway-6b9f7b5c8d-done1", DEPLOY_NAME, "6b9f7b5c8d", "Succeeded", null),
                                ownedPod("gateway-6b9f7b5c8d-term1", DEPLOY_NAME, "6b9f7b5c8d", "Running", deletionDeadline))));
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), eq("page-2"), isNull(),
                eq("app=gateway,tier=edge,env in (prod,staging),!canary"), eq(500), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList()
                        .metadata(new V1ListMeta())
                        .items(List.of(
                                ownedPod("gateway-6b9f7b5c8d-bbbbb", DEPLOY_NAME, "6b9f7b5c8d", "Running", null))));

        final PodSnapshot snapshot = discovery.listActivePodsForQuery();

        assertEquals(LookupStatus.OK, snapshot.status());
        assertEquals(Set.of("gateway-6b9f7b5c8d-aaaaa", "gateway-6b9f7b5c8d-bbbbb"), snapshot.activePodNames());
    }

    @Test
    public void testRoundScopeReusesSinglePodListingAcrossMultipleLookups() throws Exception {
        final V1Deployment deployment = deploymentWithSimpleSelector();
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(deployment);
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), eq(500), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList().items(List.of(
                        ownedPod("gateway-6b9f7b5c8d-aaa11", DEPLOY_NAME, "6b9f7b5c8d", "Running", null),
                        ownedPod("gateway-6b9f7b5c8d-bbb22", DEPLOY_NAME, "6b9f7b5c8d", "Running", null))));

        try (DeploymentPodDiscovery.RoundScope ignored = discovery.openRoundScope()) {
            final PodSnapshot first = discovery.listActivePodsForQuery();
            final PodSnapshot second = discovery.listActivePodsForQuery();

            assertEquals(LookupStatus.OK, first.status());
            assertEquals(first.activePodNames(), second.activePodNames());
            assertTrue(first.activePodNames().contains("gateway-6b9f7b5c8d-aaa11"));
        }

        verify(appsV1Api, times(1)).readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null);
        verify(coreV1Api, times(1)).listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), eq(500), isNull(), isNull(), isNull(), isNull(), isNull());
    }

    @Test
    public void testMissingCoreClientForbiddenOrNonAdminReturnsUnavailable() throws Exception {
        final V1Deployment deployment = deploymentWithSimpleSelector();
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(deployment);
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), eq(500), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenThrow(new ApiException(403, "Forbidden"));

        assertEquals(LookupStatus.UNAVAILABLE, discovery.listActivePodsForQuery().status());

        final DeploymentPodDiscovery noCore = new DeploymentPodDiscovery(
                Optional.of(appsV1Api), Optional.empty(), deploymentProperties, scaleProperties);
        assertEquals(LookupStatus.UNAVAILABLE, noCore.listActivePodsForQuery().status());

        scaleProperties.setController(ScaleControllerMode.EXTERNAL);
        assertEquals(LookupStatus.UNAVAILABLE, discovery.listActivePodsForQuery().status());
    }

    @Test
    public void testReadDeploymentFailureCachesUnavailableInRoundScope() throws Exception {
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null))
                .thenThrow(new ApiException(500, "temporary error"));

        try (DeploymentPodDiscovery.RoundScope ignored = discovery.openRoundScope()) {
            assertEquals(LookupStatus.UNAVAILABLE, discovery.listActivePodsForQuery().status());
            assertEquals(LookupStatus.UNAVAILABLE, discovery.listActivePodsForQuery().status());
        }

        verify(appsV1Api, times(1)).readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null);
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testAllowsEmptyStringInAndNotInSelectorsAndGuardsPaginationAndThreadLocal() throws Exception {
        final V1Deployment emptySetSelectorDeployment = new V1Deployment()
                .metadata(new V1ObjectMeta().name(DEPLOY_NAME))
                .spec(new V1DeploymentSpec().selector(new V1LabelSelector()
                        .matchExpressions(List.of(
                                new V1LabelSelectorRequirement().key("role").operator("In").values(List.of("")),
                                new V1LabelSelectorRequirement().key("env").operator("NotIn").values(List.of("canary", ""))))));
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(emptySetSelectorDeployment);
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("role in (),env notin (canary,)"), eq(500), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList().items(List.of(
                        ownedPod("gateway-6b9f7b5c8d-empty1", DEPLOY_NAME, "6b9f7b5c8d", "Running", null))));

        final PodSnapshot emptyOk = discovery.listActivePodsForQuery();
        assertEquals(LookupStatus.OK, emptyOk.status());
        assertEquals(Set.of("gateway-6b9f7b5c8d-empty1"), emptyOk.activePodNames());

        final var roundField = DeploymentPodDiscovery.class.getDeclaredField("currentRound");
        roundField.setAccessible(true);
        final ThreadLocal<?> currentRound = (ThreadLocal<?>) roundField.get(discovery);
        assertNull(currentRound.get(), "unscoped lookup must not leave ThreadLocal attached");

        try (DeploymentPodDiscovery.RoundScope ignored = discovery.openRoundScope()) {
            assertEquals(LookupStatus.OK, discovery.listActivePodsForQuery().status());
        }
        assertNull(currentRound.get(), "closing RoundScope must remove ThreadLocal");

        final V1Deployment dupTokenDeploy = deploymentWithSimpleSelector();
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(dupTokenDeploy);
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), any(), isNull(),
                eq("app=gateway"), eq(500), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList()
                        .metadata(new V1ListMeta()._continue("stuck-token"))
                        .items(List.of(ownedPod("gateway-6b9f7b5c8d-aaa11", DEPLOY_NAME, "6b9f7b5c8d", "Running", null))));
        assertEquals(LookupStatus.UNAVAILABLE, discovery.listActivePodsForQuery().status());
    }

    @Test
    public void testListPodNamesForScaleDownEnforcesGraceSlackAndExactReplicaCount() throws Exception {
        final V1Deployment deployment = deploymentWithSimpleSelector();
        final OffsetDateTime withinSlack = OffsetDateTime.ofInstant(now.minusSeconds(30), ZoneOffset.UTC);
        final OffsetDateTime overdueSlack = OffsetDateTime.ofInstant(now.minusSeconds(61), ZoneOffset.UTC);

        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), eq(500), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList().items(List.of(
                        ownedPod("gateway-6b9f7b5c8d-aaa11", DEPLOY_NAME, "6b9f7b5c8d", "Running", null),
                        ownedPod("gateway-6b9f7b5c8d-term1", DEPLOY_NAME, "6b9f7b5c8d", "Running", withinSlack))))
                .thenReturn(new V1PodList().items(List.of(
                        ownedPod("gateway-6b9f7b5c8d-aaa11", DEPLOY_NAME, "6b9f7b5c8d", "Running", null),
                        ownedPod("gateway-6b9f7b5c8d-stuck", DEPLOY_NAME, "6b9f7b5c8d", "Running", overdueSlack))));

        assertTrue(discovery.listPodNamesForScaleDown(deployment, 1).isEmpty());
        final Optional<Set<String>> allowed = discovery.listPodNamesForScaleDown(deployment, 1);
        assertTrue(allowed.isPresent());
        assertEquals(Set.of("gateway-6b9f7b5c8d-aaa11"), allowed.get());
        assertTrue(discovery.listPodNamesForScaleDown(deployment, 2).isEmpty());
    }

    @Test
    public void testScaleDownAlwaysListsFreshPodsEvenInsideRoundScope() throws Exception {
        final V1Deployment deployment = deploymentWithSimpleSelector();
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null)).thenReturn(deployment);
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), eq(500), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList().items(List.of(
                        ownedPod("gateway-oldhash111-pod1", DEPLOY_NAME, "oldhash111", "Running", null),
                        ownedPod("gateway-oldhash111-pod2", DEPLOY_NAME, "oldhash111", "Running", null))))
                .thenReturn(new V1PodList().items(List.of(
                        ownedPod("gateway-newhash222-pod1", DEPLOY_NAME, "newhash222", "Running", null),
                        ownedPod("gateway-newhash222-pod2", DEPLOY_NAME, "newhash222", "Running", null))))
                .thenReturn(new V1PodList().items(List.of(
                        ownedPod("gateway-newhash222-pod1", DEPLOY_NAME, "newhash222", "Running", null))));

        try (DeploymentPodDiscovery.RoundScope ignored = discovery.openRoundScope()) {
            final PodSnapshot queried = discovery.listActivePodsForQuery();
            assertEquals(Set.of("gateway-oldhash111-pod1", "gateway-oldhash111-pod2"), queried.activePodNames());
            assertEquals(queried, discovery.listActivePodsForQuery());

            final Optional<Set<String>> scaleDownPods = discovery.listPodNamesForScaleDown(deployment, 2);
            assertTrue(scaleDownPods.isPresent());
            assertEquals(Set.of("gateway-newhash222-pod1", "gateway-newhash222-pod2"), scaleDownPods.get());

            // Subsequent scale-down check still re-enumerates freshly rather than reusing cached snapshots.
            assertTrue(discovery.listPodNamesForScaleDown(deployment, 2).isEmpty());
        }

        verify(coreV1Api, times(3)).listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), eq(500), isNull(), isNull(), isNull(), isNull(), isNull());
    }

    @Test
    public void testOverdueTerminatingPodsAcrossPagesDoNotBlockActiveScaleDown() throws Exception {
        final V1Deployment deployment = deploymentWithSimpleSelector();
        final OffsetDateTime overdueDeadline = OffsetDateTime.ofInstant(now.minusSeconds(120), ZoneOffset.UTC);
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), eq(500), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList()
                        .metadata(new V1ListMeta()._continue("page-2"))
                        .items(List.of(
                                ownedPod("gateway-6b9f7b5c8d-aaa11", DEPLOY_NAME, "6b9f7b5c8d", "Running", null),
                                ownedPod("gateway-6b9f7b5c8d-stuck1", DEPLOY_NAME, "6b9f7b5c8d", "Running", overdueDeadline))));
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), eq("page-2"), isNull(),
                eq("app=gateway"), eq(500), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList()
                        .metadata(new V1ListMeta())
                        .items(List.of(
                                ownedPod("gateway-6b9f7b5c8d-stuck2", DEPLOY_NAME, "6b9f7b5c8d", "Running", overdueDeadline),
                                ownedPod("gateway-6b9f7b5c8d-bbb22", DEPLOY_NAME, "6b9f7b5c8d", "Running", null))));

        final Optional<Set<String>> scaleDownPods = discovery.listPodNamesForScaleDown(deployment, 2);
        assertTrue(scaleDownPods.isPresent());
        assertEquals(Set.of("gateway-6b9f7b5c8d-aaa11", "gateway-6b9f7b5c8d-bbb22"), scaleDownPods.get());
        assertTrue(discovery.listPodNamesForScaleDown(null, 2).isEmpty());
    }

    @Test
    public void testReadDeploymentFailureAndMissingCoreClientDoNotBlockFreshScaleDownDeployment() throws Exception {
        final V1Deployment freshDeployment = deploymentWithSimpleSelector();
        when(appsV1Api.readNamespacedDeployment(DEPLOY_NAME, DEPLOY_NAMESPACE, null))
                .thenThrow(new ApiException(500, "temporary error"));
        when(coreV1Api.listNamespacedPod(
                eq(DEPLOY_NAMESPACE), isNull(), isNull(), isNull(), isNull(),
                eq("app=gateway"), eq(500), isNull(), isNull(), isNull(), isNull(), isNull()))
                .thenReturn(new V1PodList().items(List.of(
                        ownedPod("gateway-6b9f7b5c8d-aaa11", DEPLOY_NAME, "6b9f7b5c8d", "Running", null))));

        try (DeploymentPodDiscovery.RoundScope ignored = discovery.openRoundScope()) {
            assertEquals(LookupStatus.UNAVAILABLE, discovery.listActivePodsForQuery().status());
            final Optional<Set<String>> scaleDownPods = discovery.listPodNamesForScaleDown(freshDeployment, 1);
            assertTrue(scaleDownPods.isPresent());
            assertEquals(Set.of("gateway-6b9f7b5c8d-aaa11"), scaleDownPods.get());
        }

        final DeploymentPodDiscovery noCore = new DeploymentPodDiscovery(
                Optional.of(appsV1Api), Optional.empty(), deploymentProperties, scaleProperties);
        assertTrue(noCore.listPodNamesForScaleDown(freshDeployment, 1).isEmpty());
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

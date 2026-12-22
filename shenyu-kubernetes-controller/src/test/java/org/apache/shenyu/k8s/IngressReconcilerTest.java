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

package org.apache.shenyu.k8s;

import io.kubernetes.client.custom.IntOrString;
import io.kubernetes.client.extended.controller.reconciler.Request;
import io.kubernetes.client.extended.controller.reconciler.Result;
import io.kubernetes.client.informer.SharedIndexInformer;
import io.kubernetes.client.informer.cache.Indexer;
import io.kubernetes.client.informer.cache.Lister;
import io.kubernetes.client.openapi.ApiClient;
import io.kubernetes.client.openapi.apis.CoreV1Api;
import io.kubernetes.client.openapi.models.CoreV1EndpointPort;
import io.kubernetes.client.openapi.models.V1EndpointAddress;
import io.kubernetes.client.openapi.models.V1EndpointSubsetBuilder;
import io.kubernetes.client.openapi.models.V1Endpoints;
import io.kubernetes.client.openapi.models.V1EndpointsBuilder;
import io.kubernetes.client.openapi.models.V1HTTPIngressPath;
import io.kubernetes.client.openapi.models.V1HTTPIngressPathBuilder;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1IngressBackendBuilder;
import io.kubernetes.client.openapi.models.V1IngressBuilder;
import io.kubernetes.client.openapi.models.V1IngressRule;
import io.kubernetes.client.openapi.models.V1IngressRuleBuilder;
import io.kubernetes.client.openapi.models.V1Secret;
import io.kubernetes.client.openapi.models.V1Service;
import io.kubernetes.client.openapi.models.V1ServiceBackendPort;
import io.kubernetes.client.openapi.models.V1ServiceBuilder;
import io.kubernetes.client.openapi.models.V1ServicePortBuilder;
import org.apache.shenyu.common.config.ssl.ShenyuSniAsyncMapping;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.PluginRoleEnum;
import org.apache.shenyu.k8s.cache.IngressCache;
import org.apache.shenyu.k8s.cache.IngressSelectorCache;
import org.apache.shenyu.k8s.cache.ServiceIngressCache;
import org.apache.shenyu.k8s.common.IngressBackendPort;
import org.apache.shenyu.k8s.common.IngressConfiguration;
import org.apache.shenyu.k8s.common.IngressConstants;
import org.apache.shenyu.k8s.common.ServiceIngressRelation;
import org.apache.shenyu.k8s.common.ShenyuMemoryConfig;
import org.apache.shenyu.k8s.parser.IngressPluginDefinition;
import org.apache.shenyu.k8s.parser.IngressParser;
import org.apache.shenyu.k8s.reconciler.IngressReconciler;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.containsString;
import static org.hamcrest.Matchers.not;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test for {@link IngressReconciler}.
 */
public final class IngressReconcilerTest {

    private static final String NAMESPACE = "reconciler-namespace";

    private static final String INGRESS_NAME = "reconciler-ingress";

    private static final String SERVICE_NAME = "reconciler-service";

    private static final int BACKEND_PORT = 8080;

    private static final int ENDPOINT_PORT = 9090;

    private static final int WS_PORT_A = 8001;

    private static final int WS_PORT_B = 8002;

    private static final String SERVICE_A = "reconciler-service-a";

    private static final String SERVICE_B = "reconciler-service-b";

    private Indexer<V1Ingress> ingressIndexer;

    private Indexer<V1Service> serviceIndexer;

    private Indexer<V1Endpoints> endpointsIndexer;

    private ShenyuCacheRepository shenyuCacheRepository;

    private IngressReconciler ingressReconciler;

    private final List<SelectorData> savedSelectorData = new ArrayList<>();

    @BeforeEach
    @SuppressWarnings("unchecked")
    public void init() {
        SharedIndexInformer<V1Ingress> ingressInformer = mock(SharedIndexInformer.class);
        ingressIndexer = mock(Indexer.class);
        when(ingressInformer.getIndexer()).thenReturn(ingressIndexer);

        SharedIndexInformer<V1Service> serviceInformer = mock(SharedIndexInformer.class);
        serviceIndexer = mock(Indexer.class);
        when(serviceInformer.getIndexer()).thenReturn(serviceIndexer);

        SharedIndexInformer<V1Endpoints> endpointsInformer = mock(SharedIndexInformer.class);
        endpointsIndexer = mock(Indexer.class);
        when(endpointsInformer.getIndexer()).thenReturn(endpointsIndexer);
        V1Endpoints endpoints = new V1EndpointsBuilder()
                .withKind("Endpoints")
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("10.0.0.1"))
                        .withPorts(new CoreV1EndpointPort().port(ENDPOINT_PORT).protocol("TCP"))
                        .build())
                .build();
        when(endpointsIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(endpoints);

        shenyuCacheRepository = mock(ShenyuCacheRepository.class);
        when(shenyuCacheRepository.findRuleDataList(anyString())).thenReturn(Collections.emptyList());
        doAnswer(invocation -> {
            savedSelectorData.add(invocation.getArgument(0));
            return null;
        }).when(shenyuCacheRepository).saveOrUpdateSelectorData(any());
        when(shenyuCacheRepository.findSelectorDataList(anyString())).thenAnswer(invocation -> new ArrayList<>(savedSelectorData));

        SharedIndexInformer<V1Secret> secretInformer = mock(SharedIndexInformer.class);
        ingressReconciler = new IngressReconciler(ingressInformer, secretInformer, shenyuCacheRepository,
                new ShenyuSniAsyncMapping(), new IngressParser(serviceInformer, endpointsInformer), mock(ApiClient.class));

        clearCaches();
    }

    @AfterEach
    public void tearDown() {
        clearCaches();
    }

    private void clearCaches() {
        IngressCache.getInstance().remove(NAMESPACE, INGRESS_NAME);
        IngressSelectorCache.getInstance().remove(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName());
        IngressSelectorCache.getInstance().remove(NAMESPACE, INGRESS_NAME, PluginEnum.WEB_SOCKET.getName());
        IngressSelectorCache.getInstance().remove(NAMESPACE, INGRESS_NAME, "fake");
        ServiceIngressCache.getInstance().removeAllIngressName(NAMESPACE, SERVICE_NAME);
        ServiceIngressCache.getInstance().removeAllIngressName(NAMESPACE, SERVICE_A);
        ServiceIngressCache.getInstance().removeAllIngressName(NAMESPACE, SERVICE_B);
    }

    @Test
    public void testReconcileNewIngressSavesConfigAndRefreshesUpstreamFromEndpoints() {
        mockIngress(shenyuAnnotations(new HashMap<>()), "/test", "Exact", null);

        Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(false), result);
        assertNotNull(IngressCache.getInstance().get(NAMESPACE, INGRESS_NAME));
        List<ServiceIngressRelation> ingressRelations = ServiceIngressCache.getInstance().getIngressName(NAMESPACE, SERVICE_NAME);
        assertNotNull(ingressRelations);
        assertTrue(ingressRelations.stream().anyMatch(relation -> relation.isSameIngress(NAMESPACE, INGRESS_NAME)));
        verify(shenyuCacheRepository).saveOrUpdateRuleData(any());

        // the selector is first saved with the ingress backend port and then refreshed with the endpoints port
        assertEquals(2, savedSelectorData.size());
        assertEquals(PluginEnum.DIVIDE.getName(), savedSelectorData.get(0).getPluginName());
        assertThat(savedSelectorData.get(0).getHandle(), containsString("10.0.0.1:" + BACKEND_PORT));
        assertThat(savedSelectorData.get(1).getHandle(), containsString("10.0.0.1:" + ENDPOINT_PORT));
        assertEquals(savedSelectorData.get(0).getId(), savedSelectorData.get(1).getId());
    }

    @Test
    public void testReconcileWebSocketIngressEnablesPluginAndUsesWebSocketUpstream() {
        Map<String, String> annotations = new HashMap<>();
        annotations.put(IngressConstants.PLUGIN_WEB_SOCKET_ENABLED, "true");
        mockIngress(shenyuAnnotations(annotations), "/test", "Prefix", null);

        Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(false), result);
        ArgumentCaptor<PluginData> pluginCaptor = ArgumentCaptor.forClass(PluginData.class);
        verify(shenyuCacheRepository, atLeastOnce()).saveOrUpdatePluginData(pluginCaptor.capture());
        assertTrue(pluginCaptor.getAllValues().stream()
                .anyMatch(pluginData -> PluginEnum.WEB_SOCKET.getName().equals(pluginData.getName())));

        SelectorData savedSelector = savedSelectorData.get(savedSelectorData.size() - 1);
        assertEquals(PluginEnum.WEB_SOCKET.getName(), savedSelector.getPluginName());
        assertThat(savedSelector.getHandle(), containsString("\"protocol\":\"ws://\""));
        assertThat(savedSelector.getHandle(), containsString("10.0.0.1:" + ENDPOINT_PORT));
    }

    @Test
    public void testReconcileSkipsIngressOfAnotherIngressClass() {
        Map<String, String> annotations = new HashMap<>();
        annotations.put(IngressConstants.K8S_INGRESS_CLASS_ANNOTATION_KEY, "nginx");
        mockIngress(annotations, "/test", "Prefix", null);

        Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(false), result);
        verify(shenyuCacheRepository, never()).saveOrUpdateSelectorData(any());
        assertNull(IngressCache.getInstance().get(NAMESPACE, INGRESS_NAME));
    }

    @Test
    public void testUnownedIngressCannotEnableGlobalPlugin() {
        Map<String, String> annotations = new HashMap<>();
        annotations.put(IngressConstants.K8S_INGRESS_CLASS_ANNOTATION_KEY, "nginx");
        annotations.put(IngressConstants.PLUGIN_WEB_SOCKET_ENABLED, "true");
        mockIngress(annotations, "/test", "Prefix", null);
        clearInvocations(shenyuCacheRepository);

        ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        verify(shenyuCacheRepository, never()).saveOrUpdatePluginData(any());
    }

    @Test
    public void testReconcileAcceptsIngressClassNameFromSpec() {
        mockIngress(new HashMap<>(), "/test", "Prefix", IngressConstants.SHENYU_INGRESS_CLASS);

        Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(false), result);
        verify(shenyuCacheRepository, atLeastOnce()).saveOrUpdateSelectorData(any());
        assertNotNull(IngressCache.getInstance().get(NAMESPACE, INGRESS_NAME));
    }

    @Test
    public void testReconcileIngressWithoutRulesSavesItsDefaultBackend() {
        mockIngressWithOnlyADefaultBackend();
        try {
            Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

            assertEquals(new Result(false), result);
            assertFalse(savedSelectorData.isEmpty(), "the default backend must be saved as the global default");
            SelectorData globalDefault = savedSelectorData.get(savedSelectorData.size() - 1);
            assertEquals(PluginEnum.DIVIDE.getName(), globalDefault.getPluginName());
            assertThat(globalDefault.getHandle(), containsString("10.0.0.1:"));
            assertNotNull(IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName()));
            assertNotNull(IngressCache.getInstance().get(NAMESPACE, INGRESS_NAME));
        } finally {
            // deleting the ingress releases the global default backend, which the reconciler keeps for every instance
            when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(null);
            ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));
        }
        assertNull(IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName()));
    }

    @Test
    public void testReconcileUpdatesConfigWhenIngressChanged() {
        mockIngress(shenyuAnnotations(new HashMap<>()), "/test", "Exact", null);
        ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));
        assertEquals(2, savedSelectorData.size());

        mockIngress(shenyuAnnotations(new HashMap<>()), "/test-changed", "Exact", null);
        Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(false), result);
        verify(shenyuCacheRepository, atLeastOnce())
                .deleteSelectorData(eq(PluginEnum.DIVIDE.getName()), eq(savedSelectorData.get(0).getId()));
        // the stale config is deleted and the changed ingress is saved again with a refreshed upstream handle
        assertEquals(4, savedSelectorData.size());
    }

    @Test
    public void testReconcileDeletedIngressRemovesConfig() {
        mockIngress(shenyuAnnotations(new HashMap<>()), "/test", "Exact", null);
        ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(null);
        Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(false), result);
        verify(shenyuCacheRepository, atLeastOnce())
                .deleteSelectorData(eq(PluginEnum.DIVIDE.getName()), eq(savedSelectorData.get(0).getId()));
        assertNull(IngressCache.getInstance().get(NAMESPACE, INGRESS_NAME));
        assertNull(IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName()));
        assertTrue(ServiceIngressCache.getInstance().getIngressName(NAMESPACE, SERVICE_NAME).isEmpty());
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testExternalPluginReconcileAndDeleteUseExternalPluginName() {
        IngressParser parser = new IngressParser(mockInformer(), mockInformer(), Collections.singletonList(new FakeIngressPluginDefinition()));
        ingressReconciler = new IngressReconciler(mockIngressInformer(), mockInformer(), shenyuCacheRepository,
                new ShenyuSniAsyncMapping(), parser, mock(ApiClient.class));
        Map<String, String> annotations = shenyuAnnotations(new HashMap<>());
        annotations.put("shenyu.apache.org/plugin-fake-enabled", "true");
        mockIngress(annotations, "/fake", "Exact", null);

        Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(false), result);
        ArgumentCaptor<PluginData> pluginCaptor = ArgumentCaptor.forClass(PluginData.class);
        verify(shenyuCacheRepository, atLeastOnce()).saveOrUpdatePluginData(pluginCaptor.capture());
        assertTrue(pluginCaptor.getAllValues().stream().anyMatch(pluginData -> "fake".equals(pluginData.getName())));
        assertNotNull(IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, "fake"));
        assertNull(IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName()));

        when(shenyuCacheRepository.findRuleDataList(anyString())).thenReturn(Collections.singletonList(RuleData.builder().id("rule-id").build()));
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(null);
        ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        verify(shenyuCacheRepository, atLeastOnce()).deleteSelectorData(eq("fake"), anyString());
        assertNull(IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, "fake"));
    }

    @Test
    public void testReconcileMultiServiceDivideIngressScopesSelectorsToOwningService() {
        mockEndpoints(SERVICE_A, "10.0.0.1", BACKEND_PORT);
        mockEndpoints(SERVICE_B, "10.0.0.2", ENDPOINT_PORT);
        V1IngressRule rule = new V1IngressRuleBuilder().withNewHttp().withPaths(
                        pathToService("/svc-a", SERVICE_A, BACKEND_PORT),
                        pathToService("/svc-b", SERVICE_B, ENDPOINT_PORT))
                .endHttp().build();
        mockIngressWithRule(shenyuAnnotations(new HashMap<>()), rule, null);

        Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(false), result);
        Map<String, String> latestHandleByPath = latestSelectorHandlesByName();
        assertThat(latestHandleByPath.get("/svc-a"), containsString("10.0.0.1:" + BACKEND_PORT));
        assertThat(latestHandleByPath.get("/svc-a"), not(containsString("10.0.0.2")));
        assertThat(latestHandleByPath.get("/svc-b"), containsString("10.0.0.2:" + ENDPOINT_PORT));
        assertThat(latestHandleByPath.get("/svc-b"), not(containsString("10.0.0.1")));
    }

    @Test
    public void testReconcileSameServiceMultiPortDivideIngressPreservesSelectorPorts() {
        mockEndpointsWithPorts(SERVICE_NAME, "10.0.0.5", BACKEND_PORT, ENDPOINT_PORT);
        V1IngressRule rule = new V1IngressRuleBuilder().withNewHttp().withPaths(
                        pathToService("/api", SERVICE_NAME, BACKEND_PORT),
                        pathToService("/admin", SERVICE_NAME, ENDPOINT_PORT))
                .endHttp().build();
        mockIngressWithRule(shenyuAnnotations(new HashMap<>()), rule, null);

        Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(false), result);
        Map<String, String> latestHandleByPath = latestSelectorHandlesByName();
        assertThat(latestHandleByPath.get("/api"), containsString("10.0.0.5:" + BACKEND_PORT));
        assertThat(latestHandleByPath.get("/api"), not(containsString(":" + ENDPOINT_PORT)));
        assertThat(latestHandleByPath.get("/admin"), containsString("10.0.0.5:" + ENDPOINT_PORT));
        assertThat(latestHandleByPath.get("/admin"), not(containsString(":" + BACKEND_PORT)));
    }

    @Test
    public void testReconcileMultiServiceWebSocketIngressScopesSelectorsToOwningService() {
        mockEndpoints(SERVICE_A, "10.0.0.11", WS_PORT_A);
        mockEndpoints(SERVICE_B, "10.0.0.12", WS_PORT_B);
        Map<String, String> annotations = new HashMap<>();
        annotations.put(IngressConstants.PLUGIN_WEB_SOCKET_ENABLED, "true");
        V1IngressRule rule = new V1IngressRuleBuilder().withNewHttp().withPaths(
                        pathToService("/ws-a", SERVICE_A, WS_PORT_A),
                        pathToService("/ws-b", SERVICE_B, WS_PORT_B))
                .endHttp().build();
        mockIngressWithRule(shenyuAnnotations(annotations), rule, null);

        Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(false), result);
        Map<String, String> latestHandleByPath = latestSelectorHandlesByName();
        assertThat(latestHandleByPath.get("/ws-a"), containsString("10.0.0.11:" + WS_PORT_A));
        assertThat(latestHandleByPath.get("/ws-a"), not(containsString("10.0.0.12")));
        assertThat(latestHandleByPath.get("/ws-b"), containsString("10.0.0.12:" + WS_PORT_B));
        assertThat(latestHandleByPath.get("/ws-b"), not(containsString("10.0.0.11")));
    }

    @Test
    public void testPathWithoutServiceBackendInheritsDefaultBackendBinding() {
        mockEndpoints(SERVICE_A, "10.0.0.21", BACKEND_PORT);
        mockEndpoints(SERVICE_B, "10.0.0.22", ENDPOINT_PORT);
        V1IngressRule rule = new V1IngressRuleBuilder().withNewHttp().withPaths(
                        new V1HTTPIngressPathBuilder()
                                .withPath("/fallback")
                                .withPathType("Prefix")
                                .withNewBackend().withNewResource().withName("custom-res").withKind("Custom").endResource().endBackend()
                                .build(),
                        pathToService("/svc-b", SERVICE_B, ENDPOINT_PORT))
                .endHttp().build();
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName(INGRESS_NAME).withNamespace(NAMESPACE)
                .withAnnotations(shenyuAnnotations(new HashMap<>())).withLabels(new HashMap<>()).endMetadata()
                .withNewSpec()
                .withDefaultBackend(new V1IngressBackendBuilder()
                        .withNewService().withName(SERVICE_A).withNewPort().withNumber(BACKEND_PORT).endPort().endService()
                        .build())
                .withRules(rule)
                .endSpec()
                .withKind("Ingress")
                .build();
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(ingress);

        ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        String fallbackSelectorId = savedSelectorData.stream()
                .filter(selector -> "/fallback".equals(selector.getName()))
                .map(SelectorData::getId)
                .findFirst().orElseThrow();
        IngressBackendPort expectedPort = IngressBackendPort.from(new V1ServiceBackendPort().number(BACKEND_PORT));
        assertEquals(new IngressSelectorCache.SelectorBackend(SERVICE_A, expectedPort),
                IngressSelectorCache.getInstance().getBackend(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName(), fallbackSelectorId));
        Map<String, String> latestHandleByPath = latestSelectorHandlesByName();
        assertThat(latestHandleByPath.get("/fallback"), containsString("10.0.0.21:" + BACKEND_PORT));
        assertThat(latestHandleByPath.get("/fallback"), not(containsString("10.0.0.22")));
        assertThat(latestHandleByPath.get("/svc-b"), containsString("10.0.0.22:" + ENDPOINT_PORT));
        assertThat(latestHandleByPath.get("/svc-b"), not(containsString("10.0.0.21")));
    }

    @Test
    public void testNamedServiceWithEmptyEndpointsFallsBackThenSelfHealsOnPrimaryEndpoints() {
        mockEndpoints(SERVICE_A, "10.0.0.31", BACKEND_PORT);
        V1IngressRule rule = new V1IngressRuleBuilder().withNewHttp().withPaths(
                        pathToService("/missing-ep", SERVICE_B, ENDPOINT_PORT))
                .endHttp().build();
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName(INGRESS_NAME).withNamespace(NAMESPACE)
                .withAnnotations(shenyuAnnotations(new HashMap<>())).withLabels(new HashMap<>()).endMetadata()
                .withNewSpec()
                .withDefaultBackend(new V1IngressBackendBuilder()
                        .withNewService().withName(SERVICE_A).withNewPort().withNumber(BACKEND_PORT).endPort().endService()
                        .build())
                .withRules(rule)
                .endSpec()
                .withKind("Ingress")
                .build();
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(ingress);

        ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        String selectorId = savedSelectorData.stream()
                .filter(selector -> "/missing-ep".equals(selector.getName()))
                .map(SelectorData::getId)
                .findFirst().orElseThrow();
        IngressBackendPort primaryPort = IngressBackendPort.from(new V1ServiceBackendPort().number(ENDPOINT_PORT));
        IngressBackendPort defaultPort = IngressBackendPort.from(new V1ServiceBackendPort().number(BACKEND_PORT));
        assertEquals(new IngressSelectorCache.SelectorBackend(SERVICE_B, primaryPort, SERVICE_A, defaultPort),
                IngressSelectorCache.getInstance().getBackend(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName(), selectorId));
        assertThat(latestSelectorHandlesByName().get("/missing-ep"), containsString("10.0.0.31:" + BACKEND_PORT));
        assertTrue(ServiceIngressCache.getInstance().getIngressName(NAMESPACE, SERVICE_A).stream()
                .anyMatch(relation -> relation.isSameIngress(NAMESPACE, INGRESS_NAME)));
        assertTrue(ServiceIngressCache.getInstance().getIngressName(NAMESPACE, SERVICE_B).stream()
                .anyMatch(relation -> relation.isSameIngress(NAMESPACE, INGRESS_NAME)));

        // Once SERVICE_B gains endpoints, EndpointsReconciler self-heals the selector back to SERVICE_B.
        mockEndpoints(SERVICE_B, "10.0.0.32", ENDPOINT_PORT);
        SharedIndexInformer<V1Ingress> epIngressInformer = mock(SharedIndexInformer.class);
        when(epIngressInformer.getIndexer()).thenReturn(ingressIndexer);
        SharedIndexInformer<V1Endpoints> epEndpointsInformer = mock(SharedIndexInformer.class);
        when(epEndpointsInformer.getIndexer()).thenReturn(endpointsIndexer);
        new org.apache.shenyu.k8s.reconciler.EndpointsReconciler(
                epIngressInformer, epEndpointsInformer, shenyuCacheRepository, mock(ApiClient.class))
                .reconcile(new Request(NAMESPACE, SERVICE_B));
        assertThat(latestSelectorHandlesByName().get("/missing-ep"), containsString("10.0.0.32:" + ENDPOINT_PORT));
        assertThat(latestSelectorHandlesByName().get("/missing-ep"), not(containsString("10.0.0.31")));
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testReconcileSameServiceMultiPortResolvesNamedTargetPortsAndTracksServiceChanges() {
        V1Service service = new V1ServiceBuilder()
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withNewSpec()
                .withPorts(
                        new V1ServicePortBuilder().withPort(BACKEND_PORT).withName("api").withProtocol("TCP").withTargetPort(new IntOrString(18080)).build(),
                        new V1ServicePortBuilder().withPort(ENDPOINT_PORT).withName("grpc").withProtocol("TCP").withTargetPort(new IntOrString(19090)).build())
                .endSpec()
                .build();
        when(serviceIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(service);
        V1Endpoints endpoints = new V1EndpointsBuilder()
                .withKind("Endpoints")
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("10.0.0.50"))
                        .withPorts(
                                new CoreV1EndpointPort().port(18080).name("api").protocol("TCP"),
                                new CoreV1EndpointPort().port(19090).name("grpc").protocol("TCP"))
                        .build())
                .build();
        when(endpointsIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(endpoints);

        V1IngressRule rule = new V1IngressRuleBuilder().withNewHttp().withPaths(
                        pathToService("/api", SERVICE_NAME, BACKEND_PORT),
                        pathToService("/grpc", SERVICE_NAME, ENDPOINT_PORT))
                .endHttp().build();
        mockIngressWithRule(shenyuAnnotations(new HashMap<>()), rule, null);

        ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        Map<String, String> latestHandleByPath = latestSelectorHandlesByName();
        assertThat(latestHandleByPath.get("/api"), containsString("10.0.0.50:18080"));
        assertThat(latestHandleByPath.get("/api"), not(containsString(":19090")));
        assertThat(latestHandleByPath.get("/grpc"), containsString("10.0.0.50:19090"));
        assertThat(latestHandleByPath.get("/grpc"), not(containsString(":18080")));

        // Updating Service targetPorts without modifying Ingress must resolve the new targetPorts dynamically.
        V1Service updatedService = new V1ServiceBuilder()
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withNewSpec()
                .withPorts(
                        new V1ServicePortBuilder().withPort(BACKEND_PORT).withName("api").withProtocol("TCP").withTargetPort(new IntOrString(28080)).build(),
                        new V1ServicePortBuilder().withPort(ENDPOINT_PORT).withName("grpc").withProtocol("TCP").withTargetPort(new IntOrString(18080)).build())
                .endSpec()
                .build();
        when(serviceIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(updatedService);
        V1Endpoints updatedEndpoints = new V1EndpointsBuilder()
                .withKind("Endpoints")
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("10.0.0.50"))
                        .withPorts(
                                new CoreV1EndpointPort().port(18080).name("grpc").protocol("TCP"),
                                new CoreV1EndpointPort().port(28080).name("api").protocol("TCP"))
                        .build())
                .build();
        when(endpointsIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(updatedEndpoints);

        SharedIndexInformer<V1Ingress> epIngressInformer = mock(SharedIndexInformer.class);
        when(epIngressInformer.getIndexer()).thenReturn(ingressIndexer);
        SharedIndexInformer<V1Endpoints> epEndpointsInformer = mock(SharedIndexInformer.class);
        when(epEndpointsInformer.getIndexer()).thenReturn(endpointsIndexer);
        SharedIndexInformer<V1Service> epServiceInformer = mock(SharedIndexInformer.class);
        when(epServiceInformer.getIndexer()).thenReturn(serviceIndexer);
        new org.apache.shenyu.k8s.reconciler.EndpointsReconciler(
                epIngressInformer, epEndpointsInformer, epServiceInformer, shenyuCacheRepository, mock(ApiClient.class))
                .reconcile(new Request(NAMESPACE, SERVICE_NAME));

        Map<String, String> afterServiceUpdate = latestSelectorHandlesByName();
        assertThat(afterServiceUpdate.get("/api"), containsString("10.0.0.50:28080"));
        assertThat(afterServiceUpdate.get("/api"), not(containsString(":18080")));
        assertThat(afterServiceUpdate.get("/grpc"), containsString("10.0.0.50:18080"));
        assertThat(afterServiceUpdate.get("/grpc"), not(containsString(":28080")));
    }

    @Test
    public void testPathWithNullServiceNameRefreshesFromDefaultBackend() {
        mockEndpoints(SERVICE_A, "10.0.0.41", BACKEND_PORT);
        V1IngressRule rule = new V1IngressRuleBuilder().withNewHttp().withPaths(
                        new V1HTTPIngressPathBuilder()
                                .withPath("/null-name")
                                .withPathType("Prefix")
                                .withNewBackend().withNewService().withNewPort().withNumber(ENDPOINT_PORT).endPort().endService().endBackend()
                                .build())
                .endHttp().build();
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName(INGRESS_NAME).withNamespace(NAMESPACE)
                .withAnnotations(shenyuAnnotations(new HashMap<>())).withLabels(new HashMap<>()).endMetadata()
                .withNewSpec()
                .withDefaultBackend(new V1IngressBackendBuilder()
                        .withNewService().withName(SERVICE_A).withNewPort().withNumber(BACKEND_PORT).endPort().endService()
                        .build())
                .withRules(rule)
                .endSpec()
                .withKind("Ingress")
                .build();
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(ingress);

        ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        List<ServiceIngressRelation> relations = ServiceIngressCache.getInstance().getIngressName(NAMESPACE, SERVICE_A);
        assertEquals(1, relations.size());
        assertEquals(INGRESS_NAME, relations.get(0).getIngressName());
        assertThat(latestSelectorHandlesByName().get("/null-name"), containsString("10.0.0.41:" + BACKEND_PORT));
    }

    private void mockIngressWithRule(final Map<String, String> annotations, final V1IngressRule rule,
                                     final String ingressClassName) {
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName(INGRESS_NAME).withNamespace(NAMESPACE)
                .withAnnotations(annotations).withLabels(new HashMap<>()).endMetadata()
                .withNewSpec().withRules(rule).withIngressClassName(ingressClassName).endSpec()
                .withKind("Ingress")
                .build();
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(ingress);
    }

    private V1HTTPIngressPath pathToService(final String path,
                                            final String serviceName,
                                            final int port) {
        return new V1HTTPIngressPathBuilder()
                .withPath(path)
                .withPathType("Exact")
                .withNewBackend()
                    .withNewService().withName(serviceName).withNewPort().withNumber(port).endPort().endService()
                .endBackend()
                .build();
    }

    private void mockEndpoints(final String serviceName, final String ip, final int port) {
        mockEndpointsWithPorts(serviceName, ip, port);
    }

    private void mockEndpointsWithPorts(final String serviceName, final String ip, final int... ports) {
        V1EndpointSubsetBuilder subsetBuilder = new V1EndpointSubsetBuilder()
                .withAddresses(new V1EndpointAddress().ip(ip));
        for (int port : ports) {
            subsetBuilder.addToPorts(new CoreV1EndpointPort().port(port).protocol("TCP"));
        }
        V1Endpoints endpoints = new V1EndpointsBuilder()
                .withKind("Endpoints")
                .withNewMetadata().withNamespace(NAMESPACE).withName(serviceName).endMetadata()
                .withSubsets(subsetBuilder.build())
                .build();
        when(endpointsIndexer.getByKey(NAMESPACE + "/" + serviceName)).thenReturn(endpoints);
    }

    private Map<String, String> latestSelectorHandlesByName() {
        Map<String, String> handles = new HashMap<>();
        for (SelectorData selector : savedSelectorData) {
            handles.put(selector.getName(), selector.getHandle());
        }
        return handles;
    }

    private Map<String, String> shenyuAnnotations(final Map<String, String> annotations) {
        Map<String, String> allAnnotations = new HashMap<>();
        allAnnotations.put(IngressConstants.K8S_INGRESS_CLASS_ANNOTATION_KEY, IngressConstants.SHENYU_INGRESS_CLASS);
        allAnnotations.putAll(annotations);
        return allAnnotations;
    }

    private void mockIngress(final Map<String, String> annotations, final String path,
                             final String pathType, final String ingressClassName) {
        V1IngressRule rule = new V1IngressRuleBuilder().withNewHttp().withPaths(new V1HTTPIngressPathBuilder()
                        .withPath(path)
                        .withPathType(pathType)
                        .withNewBackend()
                            .withNewService().withName(SERVICE_NAME).withNewPort().withNumber(BACKEND_PORT).endPort().endService()
                        .endBackend()
                        .build())
                .endHttp().build();
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName(INGRESS_NAME).withNamespace(NAMESPACE)
                .withAnnotations(annotations).withLabels(new HashMap<>()).endMetadata()
                .withNewSpec().withRules(rule).withIngressClassName(ingressClassName).endSpec()
                .withKind("Ingress")
                .build();
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(ingress);
    }

    private void mockIngressWithOnlyADefaultBackend() {
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName(INGRESS_NAME).withNamespace(NAMESPACE)
                .withAnnotations(shenyuAnnotations(new HashMap<>())).endMetadata()
                .withNewSpec()
                    .withDefaultBackend(new V1IngressBackendBuilder()
                            .withNewService().withName(SERVICE_NAME).withNewPort().withNumber(BACKEND_PORT).endPort().endService()
                            .build())
                .endSpec()
                .withKind("Ingress")
                .build();
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(ingress);
    }

    @SuppressWarnings("unchecked")
    private SharedIndexInformer<V1Ingress> mockIngressInformer() {
        SharedIndexInformer<V1Ingress> ingressInformer = mock(SharedIndexInformer.class);
        ingressIndexer = mock(Indexer.class);
        when(ingressInformer.getIndexer()).thenReturn(ingressIndexer);
        return ingressInformer;
    }

    @SuppressWarnings("unchecked")
    private SharedIndexInformer mockInformer() {
        SharedIndexInformer informer = mock(SharedIndexInformer.class);
        when(informer.getIndexer()).thenReturn(mock(Indexer.class));
        return informer;
    }

    private static final class FakeIngressPluginDefinition implements IngressPluginDefinition {

        @Override
        public boolean matchesIngress(final V1Ingress ingress) {
            return "true".equals(ingress.getMetadata().getAnnotations().get("shenyu.apache.org/plugin-fake-enabled"));
        }

        @Override
        public String pluginName() {
            return "fake";
        }

        @Override
        public String contextPath(final V1Ingress ingress) {
            return "/fake";
        }

        @Override
        public PluginData pluginData(final V1Ingress ingress, final Request request, final Lister<V1Endpoints> endpointsLister) {
            return PluginData.builder().id("9000").name("fake").config("{}").role(PluginRoleEnum.SYS.getName()).enabled(true).sort(9000).build();
        }

        @Override
        public ShenyuMemoryConfig parse(final V1Ingress ingress, final CoreV1Api coreV1Api,
                                        final Lister<V1Service> serviceLister, final Lister<V1Endpoints> endpointsLister) {
            ShenyuMemoryConfig config = new ShenyuMemoryConfig();
            SelectorData selectorData = SelectorData.builder().pluginName("fake").name("fake").enabled(true).build();
            config.setRouteConfigList(Collections.singletonList(new IngressConfiguration(selectorData, Collections.emptyList(), Collections.emptyList())));
            return config;
        }
    }
}

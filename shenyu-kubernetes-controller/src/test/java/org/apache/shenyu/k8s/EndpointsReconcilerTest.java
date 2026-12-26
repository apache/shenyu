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

import io.kubernetes.client.extended.controller.reconciler.Request;
import io.kubernetes.client.extended.controller.reconciler.Result;
import io.kubernetes.client.informer.SharedIndexInformer;
import io.kubernetes.client.informer.cache.Indexer;
import io.kubernetes.client.openapi.ApiClient;
import io.kubernetes.client.openapi.models.CoreV1EndpointPort;
import io.kubernetes.client.openapi.models.V1EndpointAddress;
import io.kubernetes.client.openapi.models.V1EndpointSubsetBuilder;
import io.kubernetes.client.openapi.models.V1Endpoints;
import io.kubernetes.client.openapi.models.V1EndpointsBuilder;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1IngressBuilder;
import io.kubernetes.client.openapi.models.V1ServiceBackendPort;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.k8s.cache.IngressSelectorCache;
import org.apache.shenyu.k8s.cache.ServiceIngressCache;
import org.apache.shenyu.k8s.common.IngressConstants;
import org.apache.shenyu.k8s.common.IngressBackendPort;
import org.apache.shenyu.k8s.common.ServiceIngressRelation;
import org.apache.shenyu.k8s.reconciler.EndpointsReconciler;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.containsString;
import static org.hamcrest.Matchers.not;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Endpoints reconciler test.
 */
public final class EndpointsReconcilerTest {

    private SharedIndexInformer<V1Ingress> ingressInformer;

    private SharedIndexInformer<V1Endpoints> endpointsInformer;

    private Indexer<V1Endpoints> endpointsIndexer;

    private ShenyuCacheRepository shenyuCacheRepository;

    private final List<Runnable> cleanups = new ArrayList<>();

    @AfterEach
    public void tearDown() {
        cleanups.forEach(Runnable::run);
        cleanups.clear();
    }

    @BeforeEach
    public void init() {
        ingressInformer = mock(SharedIndexInformer.class);
        endpointsInformer = mock(SharedIndexInformer.class);
        Indexer<V1Ingress> ingressIndexer = mock(Indexer.class);
        endpointsIndexer = mock(Indexer.class);
        when(ingressInformer.getIndexer()).thenReturn(ingressIndexer);
        when(endpointsInformer.getIndexer()).thenReturn(endpointsIndexer);
        shenyuCacheRepository = mock(ShenyuCacheRepository.class);
        when(shenyuCacheRepository.findSelectorDataList(PluginEnum.DIVIDE.getName())).thenReturn(Collections.emptyList());
    }

    /**
     * test websocket selector update.
     */
    @Test
    public void testUpdateWebSocketSelector() {
        String namespace = "endpoint-websocket-ns";
        String serviceName = "endpoint-websocket-service";
        String ingressName = "endpoint-websocket-ingress";
        String selectorId = "endpoint-websocket-selector";
        mockEndpoints(namespace, serviceName, endpointPort(8001, null));
        ServiceIngressCache.getInstance().putIngressName(namespace, serviceName,
                new ServiceIngressRelation(namespace, ingressName, backendPort(8001)));
        IngressSelectorCache.getInstance().put(namespace, ingressName, PluginEnum.WEB_SOCKET.getName(), selectorId,
                new IngressSelectorCache.SelectorBackend(serviceName, backendPort(8001)));
        mockWebSocketSelectors(selectorId);

        Result result = newReconciler().reconcile(new Request(namespace, serviceName));

        Assertions.assertEquals(new Result(false), result);
        ArgumentCaptor<SelectorData> selectorCaptor = ArgumentCaptor.forClass(SelectorData.class);
        verify(shenyuCacheRepository).saveOrUpdateSelectorData(selectorCaptor.capture());
        SelectorData updatedSelector = selectorCaptor.getValue();
        Assertions.assertEquals(PluginEnum.WEB_SOCKET.getName(), updatedSelector.getPluginName());
        assertThat(updatedSelector.getHandle(), containsString("\"protocol\":\"ws://\""));
        assertThat(updatedSelector.getHandle(), containsString("\"upstreamUrl\":\"127.0.0.1:8001\""));
    }

    /**
     * test websocket selectors of two ingresses keep the service port each ingress selects.
     */
    @Test
    public void testUpdateMultiPortSelectors() {
        String namespace = "endpoint-multi-port-ns";
        String serviceName = "endpoint-multi-port-service";
        String firstIngress = "endpoint-multi-port-ingress-1";
        String secondIngress = "endpoint-multi-port-ingress-2";
        mockEndpoints(namespace, serviceName, endpointPort(8001, null), endpointPort(8002, null));
        ServiceIngressCache.getInstance().putIngressName(namespace, serviceName,
                new ServiceIngressRelation(namespace, firstIngress, backendPort(8001)));
        ServiceIngressCache.getInstance().putIngressName(namespace, serviceName,
                new ServiceIngressRelation(namespace, secondIngress, backendPort(8002)));
        String firstSelectorId = "endpoint-multi-port-selector-1";
        IngressSelectorCache.getInstance().put(namespace, firstIngress, PluginEnum.WEB_SOCKET.getName(), firstSelectorId,
                new IngressSelectorCache.SelectorBackend(serviceName, backendPort(8001)));
        String secondSelectorId = "endpoint-multi-port-selector-2";
        IngressSelectorCache.getInstance().put(namespace, secondIngress, PluginEnum.WEB_SOCKET.getName(), secondSelectorId,
                new IngressSelectorCache.SelectorBackend(serviceName, backendPort(8002)));
        mockWebSocketSelectors(firstSelectorId, secondSelectorId);

        Result result = newReconciler().reconcile(new Request(namespace, serviceName));

        Assertions.assertEquals(new Result(false), result);
        Map<String, String> handleBySelectorId = captureUpdatedHandles(2);
        assertThat(handleBySelectorId.get(firstSelectorId), containsString("\"upstreamUrl\":\"127.0.0.1:8001\""));
        assertThat(handleBySelectorId.get(firstSelectorId), not(containsString(":8002")));
        assertThat(handleBySelectorId.get(secondSelectorId), containsString("\"upstreamUrl\":\"127.0.0.1:8002\""));
        assertThat(handleBySelectorId.get(secondSelectorId), not(containsString(":8001")));
    }

    /**
     * test the service port can be selected by name.
     */
    @Test
    public void testUpdateSelectorWithNamedBackendPort() {
        String namespace = "endpoint-named-port-ns";
        String serviceName = "endpoint-named-port-service";
        String ingressName = "endpoint-named-port-ingress";
        String selectorId = "endpoint-named-port-selector";
        mockEndpoints(namespace, serviceName, endpointPort(8001, null), endpointPort(8003, "ws"));
        ServiceIngressCache.getInstance().putIngressName(namespace, serviceName,
                new ServiceIngressRelation(namespace, ingressName, namedBackendPort("ws")));
        IngressSelectorCache.getInstance().put(namespace, ingressName, PluginEnum.WEB_SOCKET.getName(), selectorId,
                new IngressSelectorCache.SelectorBackend(serviceName, namedBackendPort("ws")));
        mockWebSocketSelectors(selectorId);

        Result result = newReconciler().reconcile(new Request(namespace, serviceName));

        Assertions.assertEquals(new Result(false), result);
        Map<String, String> handleBySelectorId = captureUpdatedHandles(1);
        assertThat(handleBySelectorId.get(selectorId), containsString("\"upstreamUrl\":\"127.0.0.1:8003\""));
    }

    /**
     * test the first TCP port is used when no endpoint port matches the selected service port,
     * a service may map the selected port to a different target port.
     */
    @Test
    public void testUpdateSelectorWithUnmatchedBackendPort() {
        String namespace = "endpoint-unmatched-port-ns";
        String serviceName = "endpoint-unmatched-port-service";
        String ingressName = "endpoint-unmatched-port-ingress";
        String selectorId = "endpoint-unmatched-port-selector";
        mockEndpoints(namespace, serviceName, endpointPort(8001, null), endpointPort(8002, null));
        ServiceIngressCache.getInstance().putIngressName(namespace, serviceName,
                new ServiceIngressRelation(namespace, ingressName, backendPort(9000)));
        IngressSelectorCache.getInstance().put(namespace, ingressName, PluginEnum.WEB_SOCKET.getName(), selectorId,
                new IngressSelectorCache.SelectorBackend(serviceName, backendPort(9000)));
        mockWebSocketSelectors(selectorId);

        Result result = newReconciler().reconcile(new Request(namespace, serviceName));

        Assertions.assertEquals(new Result(false), result);
        Map<String, String> handleBySelectorId = captureUpdatedHandles(1);
        assertThat(handleBySelectorId.get(selectorId), containsString("\"upstreamUrl\":\"127.0.0.1:8001\""));
    }

    /**
     * test divide selector update preserves ingress protocol.
     */
    @Test
    public void testUpdateDivideSelectorProtocol() {
        SharedIndexInformer<V1Ingress> ingressInformer = mock(SharedIndexInformer.class);
        SharedIndexInformer<V1Endpoints> endpointsInformer = mock(SharedIndexInformer.class);
        Indexer<V1Ingress> ingressIndexer = mock(Indexer.class);
        Indexer<V1Endpoints> endpointsIndexer = mock(Indexer.class);
        when(ingressInformer.getIndexer()).thenReturn(ingressIndexer);
        when(endpointsInformer.getIndexer()).thenReturn(endpointsIndexer);

        String namespace = "endpoint-divide-ns";
        String serviceName = "endpoint-divide-service";
        String ingressName = "endpoint-divide-ingress";
        String selectorId = "endpoint-divide-selector";
        V1Endpoints endpoints = new V1EndpointsBuilder().withKind("Endpoints")
                .withNewMetadata().withNamespace(namespace).withName(serviceName).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("127.0.0.1"))
                        .withPorts(new CoreV1EndpointPort().port(8001).protocol("TCP"), new CoreV1EndpointPort().port(8443).protocol("TCP"))
                        .build())
                .build();
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata()
                .withNamespace(namespace)
                .withName(ingressName)
                .addToAnnotations(IngressConstants.UPSTREAMS_PROTOCOL_ANNOTATION_KEY, "https://")
                .endMetadata()
                .build();
        when(endpointsIndexer.getByKey(namespace + "/" + serviceName)).thenReturn(endpoints);
        when(ingressIndexer.getByKey(namespace + "/" + ingressName)).thenReturn(ingress);

        ServiceIngressCache.getInstance().putIngressName(namespace, serviceName,
                new ServiceIngressRelation(namespace, ingressName, backendPort(8443)));
        IngressSelectorCache.getInstance().put(namespace, ingressName, PluginEnum.DIVIDE.getName(), selectorId,
                new IngressSelectorCache.SelectorBackend(serviceName, backendPort(8443)));

        ShenyuCacheRepository shenyuCacheRepository = mock(ShenyuCacheRepository.class);
        SelectorData selectorData = SelectorData.builder()
                .id(selectorId)
                .pluginId(String.valueOf(PluginEnum.DIVIDE.getCode()))
                .pluginName(PluginEnum.DIVIDE.getName())
                .name("/**")
                .handle("[]")
                .enabled(true)
                .build();
        when(shenyuCacheRepository.findSelectorDataList(PluginEnum.DIVIDE.getName())).thenReturn(Collections.singletonList(selectorData));
        when(shenyuCacheRepository.findSelectorDataList(PluginEnum.WEB_SOCKET.getName())).thenReturn(Collections.emptyList());

        EndpointsReconciler endpointsReconciler = new EndpointsReconciler(ingressInformer, endpointsInformer, shenyuCacheRepository, mock(ApiClient.class));
        Result result = endpointsReconciler.reconcile(new Request(namespace, serviceName));

        Assertions.assertEquals(new Result(false), result);
        ArgumentCaptor<SelectorData> selectorCaptor = ArgumentCaptor.forClass(SelectorData.class);
        verify(shenyuCacheRepository).saveOrUpdateSelectorData(selectorCaptor.capture());
        SelectorData updatedSelector = selectorCaptor.getValue();
        Assertions.assertEquals(PluginEnum.DIVIDE.getName(), updatedSelector.getPluginName());
        assertThat(updatedSelector.getHandle(), containsString("\"protocol\":\"https://\""));
        assertThat(updatedSelector.getHandle(), containsString("\"upstreamUrl\":\"127.0.0.1:8443\""));
    }

    @Test
    public void testUpdateMultiServiceDivideIngressTouchesOnlyOwningSelector() {
        final String namespace = "endpoint-multi-svc-divide-ns";
        final String ingressName = "endpoint-multi-svc-divide-ingress";
        final String serviceA = "svc-a";
        final String serviceB = "svc-b";
        final String selectorA = "sel-svc-a";
        final String selectorB = "sel-svc-b";
        registerCleanup(namespace, ingressName, PluginEnum.DIVIDE.getName(), serviceA, serviceB);

        mockEndpoints(namespace, serviceA, endpointPort(8080, null));
        ServiceIngressCache.getInstance().putIngressName(namespace, serviceA,
                new ServiceIngressRelation(namespace, ingressName, backendPort(8080)));
        IngressSelectorCache.getInstance().put(namespace, ingressName, PluginEnum.DIVIDE.getName(), selectorA,
                new IngressSelectorCache.SelectorBackend(serviceA, backendPort(8080)));
        IngressSelectorCache.getInstance().put(namespace, ingressName, PluginEnum.DIVIDE.getName(), selectorB,
                new IngressSelectorCache.SelectorBackend(serviceB, backendPort(9090)));
        when(shenyuCacheRepository.findSelectorDataList(PluginEnum.DIVIDE.getName()))
                .thenReturn(List.of(selector(selectorA, PluginEnum.DIVIDE), selector(selectorB, PluginEnum.DIVIDE)));
        when(shenyuCacheRepository.findSelectorDataList(PluginEnum.WEB_SOCKET.getName()))
                .thenReturn(Collections.emptyList());

        Result result = newReconciler().reconcile(new Request(namespace, serviceA));

        Assertions.assertEquals(new Result(false), result);
        Map<String, String> updated = captureUpdatedHandles(1);
        Assertions.assertTrue(updated.containsKey(selectorA));
        Assertions.assertFalse(updated.containsKey(selectorB));
        assertThat(updated.get(selectorA), containsString("\"upstreamUrl\":\"127.0.0.1:8080\""));
    }

    @Test
    public void testUpdateSameServiceMultiPortDivideSelectorsKeepOwnPorts() {
        final String namespace = "endpoint-multi-port-divide-ns";
        final String ingressName = "endpoint-multi-port-divide-ingress";
        final String serviceName = "shared-svc";
        final String apiSelector = "sel-api";
        final String adminSelector = "sel-admin";
        registerCleanup(namespace, ingressName, PluginEnum.DIVIDE.getName(), serviceName);

        mockEndpoints(namespace, serviceName, endpointPort(8080, null), endpointPort(9090, null));
        ServiceIngressCache.getInstance().putIngressName(namespace, serviceName,
                new ServiceIngressRelation(namespace, ingressName, backendPort(8080)));
        IngressSelectorCache.getInstance().put(namespace, ingressName, PluginEnum.DIVIDE.getName(), apiSelector,
                new IngressSelectorCache.SelectorBackend(serviceName, backendPort(8080)));
        IngressSelectorCache.getInstance().put(namespace, ingressName, PluginEnum.DIVIDE.getName(), adminSelector,
                new IngressSelectorCache.SelectorBackend(serviceName, backendPort(9090)));
        when(shenyuCacheRepository.findSelectorDataList(PluginEnum.DIVIDE.getName()))
                .thenReturn(List.of(selector(apiSelector, PluginEnum.DIVIDE), selector(adminSelector, PluginEnum.DIVIDE)));
        when(shenyuCacheRepository.findSelectorDataList(PluginEnum.WEB_SOCKET.getName()))
                .thenReturn(Collections.emptyList());

        Result result = newReconciler().reconcile(new Request(namespace, serviceName));

        Assertions.assertEquals(new Result(false), result);
        Map<String, String> updated = captureUpdatedHandles(2);
        assertThat(updated.get(apiSelector), containsString("\"upstreamUrl\":\"127.0.0.1:8080\""));
        assertThat(updated.get(apiSelector), not(containsString(":9090")));
        assertThat(updated.get(adminSelector), containsString("\"upstreamUrl\":\"127.0.0.1:9090\""));
        assertThat(updated.get(adminSelector), not(containsString(":8080")));
    }

    @Test
    public void testUpdateMultiServiceWebSocketIngressTouchesOnlyOwningSelector() {
        final String namespace = "endpoint-multi-svc-ws-ns";
        final String ingressName = "endpoint-multi-svc-ws-ingress";
        final String wsServiceA = "ws-a";
        final String wsServiceB = "ws-b";
        final String selectorA = "sel-ws-a";
        final String selectorB = "sel-ws-b";
        registerCleanup(namespace, ingressName, PluginEnum.WEB_SOCKET.getName(), wsServiceA, wsServiceB);

        mockEndpoints(namespace, wsServiceA, endpointPort(8001, null));
        ServiceIngressCache.getInstance().putIngressName(namespace, wsServiceA,
                new ServiceIngressRelation(namespace, ingressName, backendPort(8001)));
        IngressSelectorCache.getInstance().put(namespace, ingressName, PluginEnum.WEB_SOCKET.getName(), selectorA,
                new IngressSelectorCache.SelectorBackend(wsServiceA, backendPort(8001)));
        IngressSelectorCache.getInstance().put(namespace, ingressName, PluginEnum.WEB_SOCKET.getName(), selectorB,
                new IngressSelectorCache.SelectorBackend(wsServiceB, backendPort(8002)));
        mockWebSocketSelectors(selectorA, selectorB);

        Result result = newReconciler().reconcile(new Request(namespace, wsServiceA));

        Assertions.assertEquals(new Result(false), result);
        Map<String, String> updated = captureUpdatedHandles(1);
        Assertions.assertTrue(updated.containsKey(selectorA));
        Assertions.assertFalse(updated.containsKey(selectorB));
        assertThat(updated.get(selectorA), containsString("\"upstreamUrl\":\"127.0.0.1:8001\""));
    }

    @Test
    public void testFallbackSelfHealsWhenPrimaryEndpointsArriveAndIgnoresDefaultUpdatesWhenHealthy() {
        final String namespace = "endpoint-fallback-heal-ns";
        final String ingressName = "endpoint-fallback-heal-ingress";
        final String primaryService = "svc-primary";
        final String defaultService = "svc-default";
        final String selectorId = "sel-heal";
        registerCleanup(namespace, ingressName, PluginEnum.DIVIDE.getName(), primaryService, defaultService);

        ServiceIngressCache.getInstance().putIngressName(namespace, primaryService,
                new ServiceIngressRelation(namespace, ingressName, backendPort(8080)));
        ServiceIngressCache.getInstance().putIngressName(namespace, defaultService,
                new ServiceIngressRelation(namespace, ingressName, backendPort(9090)));
        IngressSelectorCache.getInstance().put(namespace, ingressName, PluginEnum.DIVIDE.getName(), selectorId,
                new IngressSelectorCache.SelectorBackend(primaryService, backendPort(8080), defaultService, backendPort(9090)));
        when(shenyuCacheRepository.findSelectorDataList(PluginEnum.DIVIDE.getName()))
                .thenReturn(List.of(selector(selectorId, PluginEnum.DIVIDE)));
        when(shenyuCacheRepository.findSelectorDataList(PluginEnum.WEB_SOCKET.getName()))
                .thenReturn(Collections.emptyList());

        // 1. Primary has no endpoints yet; defaultBackend event refreshes selector with fallback endpoints.
        mockEndpoints(namespace, defaultService, endpointPort(9090, null));
        newReconciler().reconcile(new Request(namespace, defaultService));
        assertThat(captureUpdatedHandles(1).get(selectorId), containsString("127.0.0.1:9090"));

        // 2. Primary gains endpoints; primary event self-heals selector back to primary Service.
        mockEndpoints(namespace, primaryService, endpointPort(8080, null));
        newReconciler().reconcile(new Request(namespace, primaryService));
        ArgumentCaptor<SelectorData> captor = ArgumentCaptor.forClass(SelectorData.class);
        verify(shenyuCacheRepository, times(2)).saveOrUpdateSelectorData(captor.capture());
        assertThat(captor.getAllValues().get(1).getHandle(), containsString("127.0.0.1:8080"));

        // 3. Subsequent defaultBackend update must not overwrite healthy primary upstreams.
        newReconciler().reconcile(new Request(namespace, defaultService));
        verify(shenyuCacheRepository, times(2)).saveOrUpdateSelectorData(captor.capture());
    }

    @Test
    public void testPrimaryLosingEndpointsFallsBackToDefaultBackend() {
        final String namespace = "endpoint-fallback-drop-ns";
        final String ingressName = "endpoint-fallback-drop-ingress";
        final String primaryService = "svc-primary";
        final String defaultService = "svc-default";
        final String selectorId = "sel-drop";
        registerCleanup(namespace, ingressName, PluginEnum.DIVIDE.getName(), primaryService, defaultService);

        ServiceIngressCache.getInstance().putIngressName(namespace, primaryService,
                new ServiceIngressRelation(namespace, ingressName, backendPort(8080)));
        ServiceIngressCache.getInstance().putIngressName(namespace, defaultService,
                new ServiceIngressRelation(namespace, ingressName, backendPort(9090)));
        IngressSelectorCache.getInstance().put(namespace, ingressName, PluginEnum.DIVIDE.getName(), selectorId,
                new IngressSelectorCache.SelectorBackend(primaryService, backendPort(8080), defaultService, backendPort(9090)));
        when(shenyuCacheRepository.findSelectorDataList(PluginEnum.DIVIDE.getName()))
                .thenReturn(List.of(selector(selectorId, PluginEnum.DIVIDE)));
        when(shenyuCacheRepository.findSelectorDataList(PluginEnum.WEB_SOCKET.getName()))
                .thenReturn(Collections.emptyList());

        V1Endpoints emptyPrimary = new V1EndpointsBuilder().withKind("Endpoints")
                .withNewMetadata().withNamespace(namespace).withName(primaryService).endMetadata()
                .build();
        when(endpointsIndexer.getByKey(namespace + "/" + primaryService)).thenReturn(emptyPrimary);
        mockEndpoints(namespace, defaultService, endpointPort(9090, null));

        newReconciler().reconcile(new Request(namespace, primaryService));

        assertThat(captureUpdatedHandles(1).get(selectorId), containsString("127.0.0.1:9090"));
    }

    private void registerCleanup(final String namespace,
                                 final String ingressName,
                                 final String pluginName,
                                 final String... serviceNames) {
        cleanups.add(() -> {
            IngressSelectorCache.getInstance().remove(namespace, ingressName, pluginName);
            for (String serviceName : serviceNames) {
                ServiceIngressCache.getInstance().removeAllIngressName(namespace, serviceName);
            }
        });
    }

    private SelectorData selector(final String selectorId, final PluginEnum pluginEnum) {
        return SelectorData.builder()
                .id(selectorId)
                .pluginId(String.valueOf(pluginEnum.getCode()))
                .pluginName(pluginEnum.getName())
                .name("/**")
                .handle("[]")
                .enabled(true)
                .build();
    }

    private EndpointsReconciler newReconciler() {
        return new EndpointsReconciler(ingressInformer, endpointsInformer, shenyuCacheRepository, mock(ApiClient.class));
    }

    private void mockEndpoints(final String namespace, final String serviceName, final CoreV1EndpointPort... ports) {
        V1Endpoints endpoints = new V1EndpointsBuilder().withKind("Endpoints")
                .withNewMetadata().withNamespace(namespace).withName(serviceName).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("127.0.0.1"))
                        .withPorts(ports)
                        .build())
                .build();
        when(endpointsIndexer.getByKey(namespace + "/" + serviceName)).thenReturn(endpoints);
    }

    private void mockWebSocketSelectors(final String... selectorIds) {
        List<SelectorData> selectorDataList = Arrays.stream(selectorIds)
                .map(selectorId -> SelectorData.builder()
                        .id(selectorId)
                        .pluginId(String.valueOf(PluginEnum.WEB_SOCKET.getCode()))
                        .pluginName(PluginEnum.WEB_SOCKET.getName())
                        .name("/**")
                        .handle("[]")
                        .enabled(true)
                        .build())
                .collect(Collectors.toList());
        when(shenyuCacheRepository.findSelectorDataList(PluginEnum.WEB_SOCKET.getName())).thenReturn(selectorDataList);
    }

    private Map<String, String> captureUpdatedHandles(final int expectedUpdates) {
        ArgumentCaptor<SelectorData> selectorCaptor = ArgumentCaptor.forClass(SelectorData.class);
        verify(shenyuCacheRepository, times(expectedUpdates)).saveOrUpdateSelectorData(selectorCaptor.capture());
        return selectorCaptor.getAllValues().stream()
                .collect(Collectors.toMap(SelectorData::getId, SelectorData::getHandle, (first, second) -> second));
    }

    private CoreV1EndpointPort endpointPort(final int port, final String name) {
        CoreV1EndpointPort endpointPort = new CoreV1EndpointPort().port(port).protocol("TCP");
        if (Objects.nonNull(name)) {
            endpointPort.setName(name);
        }
        return endpointPort;
    }

    private IngressBackendPort backendPort(final int port) {
        return IngressBackendPort.from(new V1ServiceBackendPort().number(port));
    }

    private IngressBackendPort namedBackendPort(final String name) {
        return IngressBackendPort.from(new V1ServiceBackendPort().name(name));
    }
}

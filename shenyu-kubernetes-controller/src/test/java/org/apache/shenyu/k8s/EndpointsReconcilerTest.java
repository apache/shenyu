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
import io.kubernetes.client.openapi.models.CoreV1EndpointPort;
import io.kubernetes.client.openapi.models.V1EndpointAddress;
import io.kubernetes.client.openapi.models.V1EndpointSubsetBuilder;
import io.kubernetes.client.openapi.models.V1Endpoints;
import io.kubernetes.client.openapi.models.V1EndpointsBuilder;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1IngressBuilder;
import io.kubernetes.client.openapi.models.V1Service;
import io.kubernetes.client.openapi.models.V1ServiceBackendPort;
import io.kubernetes.client.openapi.models.V1ServiceBuilder;
import io.kubernetes.client.openapi.models.V1ServicePort;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.k8s.cache.IngressCache;
import org.apache.shenyu.k8s.cache.IngressSelectorCache;
import org.apache.shenyu.k8s.cache.ServiceIngressCache;
import org.apache.shenyu.k8s.common.BackendTarget;
import org.apache.shenyu.k8s.common.IngressBackendPort;
import org.apache.shenyu.k8s.common.IngressConstants;
import org.apache.shenyu.k8s.common.PublishedUpstream;
import org.apache.shenyu.k8s.common.ServiceIngressRelation;
import org.apache.shenyu.k8s.reconciler.EndpointsReconciler;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Endpoints reconciler test.
 */
public final class EndpointsReconcilerTest {

    private final List<Runnable> cleanups = new ArrayList<>();

    private SharedIndexInformer<V1Endpoints> endpointsInformer;

    private SharedIndexInformer<V1Service> serviceInformer;

    private Indexer<V1Endpoints> endpointsIndexer;

    private Indexer<V1Service> serviceIndexer;

    private ShenyuCacheRepository shenyuCacheRepository;

    @BeforeEach
    @SuppressWarnings("unchecked")
    public void init() {
        endpointsInformer = mock(SharedIndexInformer.class);
        serviceInformer = mock(SharedIndexInformer.class);
        endpointsIndexer = mock(Indexer.class);
        serviceIndexer = mock(Indexer.class);
        when(endpointsInformer.getIndexer()).thenReturn(endpointsIndexer);
        when(serviceInformer.getIndexer()).thenReturn(serviceIndexer);
        shenyuCacheRepository = mock(ShenyuCacheRepository.class);
    }

    @AfterEach
    public void tearDown() {
        cleanups.forEach(Runnable::run);
        cleanups.clear();
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testUpdateWebSocketSelector() {
        String namespace = "endpoint-websocket-ns";
        String serviceName = "endpoint-websocket-service";
        String ingressName = "endpoint-websocket-ingress";
        final String selectorId = "endpoint-websocket-selector";
        registerIngress(namespace, ingressName, Map.of());
        registerRelation(namespace, serviceName, ingressName, backendPort(8001));
        mockService(namespace, serviceName, new V1ServicePort().name("ws").port(8001).protocol("TCP"));
        mockEndpoints(namespace, serviceName, endpointPort(8001, "ws"));
        registerBinding(namespace, ingressName, PluginEnum.WEB_SOCKET.getName(), selectorId,
                new IngressSelectorCache.SelectorBinding(new BackendTarget(serviceName, backendPort(8001))));
        mockSelector(PluginEnum.WEB_SOCKET.getName(), selectorId);

        Result result = newReconciler().reconcile(new Request(namespace, serviceName));

        Assertions.assertEquals(new Result(false), result);
        ArgumentCaptor<SelectorData> selectorCaptor = ArgumentCaptor.forClass(SelectorData.class);
        ArgumentCaptor<List<PublishedUpstream>> upstreamCaptor = ArgumentCaptor.forClass(List.class);
        verify(shenyuCacheRepository).saveOrUpdateSelectorData(selectorCaptor.capture(), upstreamCaptor.capture());
        SelectorData updatedSelector = selectorCaptor.getValue();
        Assertions.assertEquals(PluginEnum.WEB_SOCKET.getName(), updatedSelector.getPluginName());
        Assertions.assertEquals("[]", updatedSelector.getHandle());
        Assertions.assertEquals(List.of(PublishedUpstream.of("127.0.0.1:8001", "ws://", 100)), upstreamCaptor.getValue());
    }

    @Test
    public void testUpdateMultiPortSelectors() {
        String namespace = "endpoint-multi-port-ns";
        String serviceName = "endpoint-multi-port-service";
        String firstIngress = "endpoint-multi-port-ingress-1";
        String secondIngress = "endpoint-multi-port-ingress-2";
        final String firstSelectorId = "endpoint-multi-port-selector-1";
        final String secondSelectorId = "endpoint-multi-port-selector-2";
        registerIngress(namespace, firstIngress, Map.of());
        registerIngress(namespace, secondIngress, Map.of());
        registerRelation(namespace, serviceName, firstIngress, backendPort(8001));
        registerRelation(namespace, serviceName, secondIngress, backendPort(8002));
        mockService(namespace, serviceName,
                new V1ServicePort().name("first").port(8001).protocol("TCP"),
                new V1ServicePort().name("second").port(8002).protocol("TCP"));
        mockEndpoints(namespace, serviceName, endpointPort(8001, "first"), endpointPort(8002, "second"));
        registerBinding(namespace, firstIngress, PluginEnum.WEB_SOCKET.getName(), firstSelectorId,
                new IngressSelectorCache.SelectorBinding(new BackendTarget(serviceName, backendPort(8001))));
        registerBinding(namespace, secondIngress, PluginEnum.WEB_SOCKET.getName(), secondSelectorId,
                new IngressSelectorCache.SelectorBinding(new BackendTarget(serviceName, backendPort(8002))));
        mockSelector(PluginEnum.WEB_SOCKET.getName(), firstSelectorId);
        mockSelector(PluginEnum.WEB_SOCKET.getName(), secondSelectorId);

        Result result = newReconciler().reconcile(new Request(namespace, serviceName));

        Assertions.assertEquals(new Result(false), result);
        Map<String, List<PublishedUpstream>> upstreamsBySelectorId = captureUpdatedUpstreams(2);
        assertHasUrl(upstreamsBySelectorId.get(firstSelectorId), "127.0.0.1:8001");
        assertLacksPort(upstreamsBySelectorId.get(firstSelectorId), ":8002");
        assertHasUrl(upstreamsBySelectorId.get(secondSelectorId), "127.0.0.1:8002");
        assertLacksPort(upstreamsBySelectorId.get(secondSelectorId), ":8001");
    }

    @Test
    public void testUpdateSelectorWithNamedBackendPort() {
        String namespace = "endpoint-named-port-ns";
        String serviceName = "endpoint-named-port-service";
        String ingressName = "endpoint-named-port-ingress";
        final String selectorId = "endpoint-named-port-selector";
        registerIngress(namespace, ingressName, Map.of());
        registerRelation(namespace, serviceName, ingressName, namedBackendPort("ws"));
        mockService(namespace, serviceName,
                new V1ServicePort().name("http").port(8001).protocol("TCP"),
                new V1ServicePort().name("ws").port(8003).protocol("TCP"));
        mockEndpoints(namespace, serviceName, endpointPort(8001, "http"), endpointPort(8003, "ws"));
        registerBinding(namespace, ingressName, PluginEnum.WEB_SOCKET.getName(), selectorId,
                new IngressSelectorCache.SelectorBinding(new BackendTarget(serviceName, namedBackendPort("ws"))));
        mockSelector(PluginEnum.WEB_SOCKET.getName(), selectorId);

        Result result = newReconciler().reconcile(new Request(namespace, serviceName));

        Assertions.assertEquals(new Result(false), result);
        Map<String, List<PublishedUpstream>> upstreamsBySelectorId = captureUpdatedUpstreams(1);
        assertHasUrl(upstreamsBySelectorId.get(selectorId), "127.0.0.1:8003");
    }

    @Test
    public void testUpdateSelectorWithUnmatchedBackendPortClearsInsteadOfBorrowingFirstTcpPort() {
        String namespace = "endpoint-unmatched-port-ns";
        String serviceName = "endpoint-unmatched-port-service";
        String ingressName = "endpoint-unmatched-port-ingress";
        final String selectorId = "endpoint-unmatched-port-selector";
        registerIngress(namespace, ingressName, Map.of());
        registerRelation(namespace, serviceName, ingressName, backendPort(9000));
        mockService(namespace, serviceName,
                new V1ServicePort().name("first").port(8001).protocol("TCP"),
                new V1ServicePort().name("second").port(8002).protocol("TCP"));
        mockEndpoints(namespace, serviceName, endpointPort(8001, "first"), endpointPort(8002, "second"));
        registerBinding(namespace, ingressName, PluginEnum.WEB_SOCKET.getName(), selectorId,
                new IngressSelectorCache.SelectorBinding(new BackendTarget(serviceName, backendPort(9000))));
        mockSelector(PluginEnum.WEB_SOCKET.getName(), selectorId);

        Result result = newReconciler().reconcile(new Request(namespace, serviceName));

        Assertions.assertEquals(new Result(false), result);
        ArgumentCaptor<SelectorData> cleared = ArgumentCaptor.forClass(SelectorData.class);
        verify(shenyuCacheRepository).saveSelectorWithoutUpstreams(cleared.capture());
        Assertions.assertEquals("[]", cleared.getValue().getHandle());
        verify(shenyuCacheRepository, times(0)).saveOrUpdateSelectorData(any());
        verify(shenyuCacheRepository, times(0)).saveOrUpdateSelectorData(any(), any());
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testUpdateDivideSelectorProtocol() {
        String namespace = "endpoint-divide-ns";
        String serviceName = "endpoint-divide-service";
        String ingressName = "endpoint-divide-ingress";
        final String selectorId = "endpoint-divide-selector";
        registerIngress(namespace, ingressName, Map.of(IngressConstants.UPSTREAMS_PROTOCOL_ANNOTATION_KEY, "https://"));
        registerRelation(namespace, serviceName, ingressName, backendPort(8443));
        mockService(namespace, serviceName,
                new V1ServicePort().name("http").port(8001).protocol("TCP"),
                new V1ServicePort().name("https").port(8443).protocol("TCP"));
        mockEndpoints(namespace, serviceName, endpointPort(8001, "http"), endpointPort(8443, "https"));
        registerBinding(namespace, ingressName, PluginEnum.DIVIDE.getName(), selectorId,
                new IngressSelectorCache.SelectorBinding(new BackendTarget(serviceName, backendPort(8443))));
        mockSelector(PluginEnum.DIVIDE.getName(), selectorId);

        Result result = newReconciler().reconcile(new Request(namespace, serviceName));

        Assertions.assertEquals(new Result(false), result);
        ArgumentCaptor<SelectorData> selectorCaptor = ArgumentCaptor.forClass(SelectorData.class);
        ArgumentCaptor<List<PublishedUpstream>> upstreamCaptor = ArgumentCaptor.forClass(List.class);
        verify(shenyuCacheRepository).saveOrUpdateSelectorData(selectorCaptor.capture(), upstreamCaptor.capture());
        SelectorData updatedSelector = selectorCaptor.getValue();
        Assertions.assertEquals(PluginEnum.DIVIDE.getName(), updatedSelector.getPluginName());
        Assertions.assertEquals("[]", updatedSelector.getHandle());
        Assertions.assertEquals(List.of(PublishedUpstream.of("127.0.0.1:8443", "https://", 100)), upstreamCaptor.getValue());
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testDeletedEndpointsSwitchToFallbackOrClearWhenNoFallback() {
        String namespace = "endpoint-delete-ns";
        String primarySvc = "primary-svc";
        final String fallbackSvc = "fallback-svc";
        String ingressName = "delete-ingress";
        registerIngress(namespace, ingressName, Map.of());
        registerRelation(namespace, primarySvc, ingressName, backendPort(8080));
        mockService(namespace, primarySvc, new V1ServicePort().name("http").port(8080).protocol("TCP"));
        mockService(namespace, fallbackSvc, new V1ServicePort().name("fb").port(9090).protocol("TCP"));
        mockEndpoints(namespace, fallbackSvc, endpointPort(9090, "fb"));
        when(endpointsIndexer.getByKey(namespace + "/" + primarySvc)).thenReturn(null);
        registerBinding(namespace, ingressName, PluginEnum.DIVIDE.getName(), "sel-with-fb",
                new IngressSelectorCache.SelectorBinding(new BackendTarget(primarySvc, backendPort(8080)),
                        new BackendTarget(fallbackSvc, backendPort(9090))));
        registerBinding(namespace, ingressName, PluginEnum.DIVIDE.getName(), "sel-no-fb",
                new IngressSelectorCache.SelectorBinding(new BackendTarget(primarySvc, backendPort(8080))));
        mockSelector(PluginEnum.DIVIDE.getName(), "sel-with-fb");
        mockSelector(PluginEnum.DIVIDE.getName(), "sel-no-fb");

        Result result = newReconciler().reconcile(new Request(namespace, primarySvc));

        Assertions.assertEquals(new Result(false), result);
        verify(endpointsIndexer, org.mockito.Mockito.atLeastOnce()).getByKey(namespace + "/" + primarySvc);
        ArgumentCaptor<SelectorData> saved = ArgumentCaptor.forClass(SelectorData.class);
        ArgumentCaptor<List<PublishedUpstream>> upstreamCaptor = ArgumentCaptor.forClass(List.class);
        verify(shenyuCacheRepository).saveOrUpdateSelectorData(saved.capture(), upstreamCaptor.capture());
        Assertions.assertEquals("sel-with-fb", saved.getValue().getId());
        Assertions.assertEquals("[]", saved.getValue().getHandle());
        assertHasUrl(upstreamCaptor.getValue(), "127.0.0.1:9090");

        ArgumentCaptor<SelectorData> cleared = ArgumentCaptor.forClass(SelectorData.class);
        verify(shenyuCacheRepository).saveSelectorWithoutUpstreams(cleared.capture());
        Assertions.assertEquals("sel-no-fb", cleared.getValue().getId());
        Assertions.assertEquals("[]", cleared.getValue().getHandle());
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testServiceEventAfterEndpointsArrivalPopulatesSelector() {
        String namespace = "endpoint-order-ns";
        String serviceName = "order-svc";
        String ingressName = "order-ingress";
        final String selectorId = "order-selector";
        registerIngress(namespace, ingressName, Map.of());
        registerRelation(namespace, serviceName, ingressName, backendPort(80));
        mockEndpoints(namespace, serviceName, endpointPort(8080, "http"));
        registerBinding(namespace, ingressName, PluginEnum.DIVIDE.getName(), selectorId,
                new IngressSelectorCache.SelectorBinding(new BackendTarget(serviceName, backendPort(80))));
        mockSelector(PluginEnum.DIVIDE.getName(), selectorId);

        // Endpoints arrived before Service -> empty
        newReconciler().reconcile(new Request(namespace, serviceName));
        verify(shenyuCacheRepository).saveSelectorWithoutUpstreams(org.mockito.ArgumentMatchers.any());

        // Service arrives later with matching port -> populates selector
        mockService(namespace, serviceName, new V1ServicePort().name("http").port(80).targetPort(new IntOrString(8080)).protocol("TCP"));
        newReconciler().reconcile(new Request(namespace, serviceName));
        ArgumentCaptor<SelectorData> saved = ArgumentCaptor.forClass(SelectorData.class);
        ArgumentCaptor<List<PublishedUpstream>> upstreamCaptor = ArgumentCaptor.forClass(List.class);
        verify(shenyuCacheRepository).saveOrUpdateSelectorData(saved.capture(), upstreamCaptor.capture());
        Assertions.assertEquals("[]", saved.getValue().getHandle());
        assertHasUrl(upstreamCaptor.getValue(), "127.0.0.1:8080");
    }

    @Test
    public void testServicePortChangeWithoutEndpointsChangeReResolvesSelector() {
        String namespace = "svc-port-change-ns";
        String serviceName = "port-change-svc";
        String ingressName = "port-change-ingress";
        final String selectorId = "port-change-selector";
        registerIngress(namespace, ingressName, Map.of());
        registerRelation(namespace, serviceName, ingressName, backendPort(80));
        mockService(namespace, serviceName,
                new V1ServicePort().name("http").port(80).protocol("TCP"),
                new V1ServicePort().name("alt").port(8081).protocol("TCP"));
        mockEndpoints(namespace, serviceName, endpointPort(8080, "http"), endpointPort(9090, "alt"));
        registerBinding(namespace, ingressName, PluginEnum.DIVIDE.getName(), selectorId,
                new IngressSelectorCache.SelectorBinding(new BackendTarget(serviceName, backendPort(80))));
        mockSelector(PluginEnum.DIVIDE.getName(), selectorId);

        newReconciler().reconcile(new Request(namespace, serviceName));

        // Update only Service so port 80 now maps to name "alt"
        mockService(namespace, serviceName,
                new V1ServicePort().name("alt").port(80).protocol("TCP"));
        newReconciler().reconcile(new Request(namespace, serviceName));

        Map<String, List<PublishedUpstream>> upstreams = captureUpdatedUpstreams(2);
        assertHasUrl(upstreams.get(selectorId), "127.0.0.1:9090");
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testSingleIngressMultiServiceRefreshesOnlyAffectedSelector() {
        String namespace = "single-ing-multi-svc-ns";
        String ingressName = "shared-ingress";
        String serviceA = "svc-a";
        String serviceB = "svc-b";
        final String selA = "sel-svc-a";
        final String selB = "sel-svc-b";
        registerIngress(namespace, ingressName, Map.of());
        registerRelation(namespace, serviceA, ingressName, backendPort(8080));
        registerRelation(namespace, serviceB, ingressName, backendPort(9090));
        mockService(namespace, serviceA, new V1ServicePort().name("http").port(8080).protocol("TCP"));
        mockService(namespace, serviceB, new V1ServicePort().name("alt").port(9090).protocol("TCP"));
        mockEndpoints(namespace, serviceA, endpointPort(8080, "http"));
        mockEndpoints(namespace, serviceB, endpointPort(9090, "alt"));
        registerBinding(namespace, ingressName, PluginEnum.DIVIDE.getName(), selA,
                new IngressSelectorCache.SelectorBinding(new BackendTarget(serviceA, backendPort(8080))));
        registerBinding(namespace, ingressName, PluginEnum.DIVIDE.getName(), selB,
                new IngressSelectorCache.SelectorBinding(new BackendTarget(serviceB, backendPort(9090))));
        mockSelector(PluginEnum.DIVIDE.getName(), selA);
        mockSelector(PluginEnum.DIVIDE.getName(), selB);

        Result result = newReconciler().reconcile(new Request(namespace, serviceA));

        Assertions.assertEquals(new Result(false), result);
        ArgumentCaptor<SelectorData> saved = ArgumentCaptor.forClass(SelectorData.class);
        ArgumentCaptor<List<PublishedUpstream>> upstreamCaptor = ArgumentCaptor.forClass(List.class);
        verify(shenyuCacheRepository, times(1)).saveOrUpdateSelectorData(saved.capture(), upstreamCaptor.capture());
        Assertions.assertEquals(selA, saved.getValue().getId());
        Assertions.assertEquals("[]", saved.getValue().getHandle());
        assertHasUrl(upstreamCaptor.getValue(), "127.0.0.1:8080");
        assertLacksPort(upstreamCaptor.getValue(), ":9090");
    }

    @Test
    public void testSingleIngressSameServiceDifferentPortsIsolatesEachSelector() {
        String namespace = "single-ing-multi-port-ns";
        String ingressName = "multi-port-ingress";
        String serviceName = "multi-port-svc";
        final String selFirst = "sel-port-8080";
        final String selSecond = "sel-port-9090";
        registerIngress(namespace, ingressName, Map.of());
        registerRelation(namespace, serviceName, ingressName, backendPort(8080));
        mockService(namespace, serviceName,
                new V1ServicePort().name("p1").port(8080).protocol("TCP"),
                new V1ServicePort().name("p2").port(9090).protocol("TCP"));
        mockEndpoints(namespace, serviceName, endpointPort(8080, "p1"), endpointPort(9090, "p2"));
        registerBinding(namespace, ingressName, PluginEnum.DIVIDE.getName(), selFirst,
                new IngressSelectorCache.SelectorBinding(new BackendTarget(serviceName, backendPort(8080))));
        registerBinding(namespace, ingressName, PluginEnum.DIVIDE.getName(), selSecond,
                new IngressSelectorCache.SelectorBinding(new BackendTarget(serviceName, backendPort(9090))));
        mockSelector(PluginEnum.DIVIDE.getName(), selFirst);
        mockSelector(PluginEnum.DIVIDE.getName(), selSecond);

        Result result = newReconciler().reconcile(new Request(namespace, serviceName));

        Assertions.assertEquals(new Result(false), result);
        Map<String, List<PublishedUpstream>> upstreams = captureUpdatedUpstreams(2);
        assertHasUrl(upstreams.get(selFirst), "127.0.0.1:8080");
        assertLacksPort(upstreams.get(selFirst), ":9090");
        assertHasUrl(upstreams.get(selSecond), "127.0.0.1:9090");
        assertLacksPort(upstreams.get(selSecond), ":8080");
    }

    private EndpointsReconciler newReconciler() {
        return new EndpointsReconciler(endpointsInformer, serviceInformer, shenyuCacheRepository);
    }

    private void registerIngress(final String namespace, final String ingressName, final Map<String, String> annotations) {
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withNamespace(namespace).withName(ingressName).withAnnotations(annotations).endMetadata()
                .build();
        IngressCache.getInstance().put(namespace, ingressName, ingress);
        cleanups.add(() -> IngressCache.getInstance().remove(namespace, ingressName));
    }

    private void registerRelation(final String namespace, final String serviceName,
                                  final String ingressName, final IngressBackendPort port) {
        ServiceIngressCache.getInstance().putIngressName(namespace, serviceName,
                new ServiceIngressRelation(namespace, ingressName, port));
        cleanups.add(() -> ServiceIngressCache.getInstance().removeSpecifiedIngressName(namespace, serviceName, namespace, ingressName));
    }

    private void registerBinding(final String namespace, final String ingressName,
                                 final String pluginName, final String selectorId,
                                 final IngressSelectorCache.SelectorBinding binding) {
        IngressSelectorCache.getInstance().putBinding(namespace, ingressName, pluginName, selectorId, binding);
        cleanups.add(() -> IngressSelectorCache.getInstance().remove(namespace, ingressName, pluginName));
    }

    private void mockService(final String namespace, final String serviceName, final V1ServicePort... ports) {
        when(serviceIndexer.getByKey(namespace + "/" + serviceName)).thenReturn(new V1ServiceBuilder()
                .withNewMetadata().withNamespace(namespace).withName(serviceName).endMetadata()
                .withNewSpec().withPorts(ports).endSpec()
                .build());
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

    private void mockSelector(final String pluginName, final String selectorId) {
        SelectorData selectorData = SelectorData.builder()
                .id(selectorId)
                .pluginId(String.valueOf(PluginEnum.getPluginEnumByName(pluginName).getCode()))
                .pluginName(pluginName)
                .name("/**")
                .handle("[]")
                .enabled(true)
                .build();
        when(shenyuCacheRepository.findSelectorData(pluginName, selectorId)).thenReturn(selectorData);
    }

    @SuppressWarnings("unchecked")
    private Map<String, List<PublishedUpstream>> captureUpdatedUpstreams(final int expectedUpdates) {
        ArgumentCaptor<SelectorData> selectorCaptor = ArgumentCaptor.forClass(SelectorData.class);
        ArgumentCaptor<List<PublishedUpstream>> upstreamCaptor = ArgumentCaptor.forClass(List.class);
        verify(shenyuCacheRepository, times(expectedUpdates)).saveOrUpdateSelectorData(selectorCaptor.capture(), upstreamCaptor.capture());
        Map<String, List<PublishedUpstream>> result = new LinkedHashMap<>();
        for (int i = 0; i < selectorCaptor.getAllValues().size(); i++) {
            SelectorData selector = selectorCaptor.getAllValues().get(i);
            Assertions.assertEquals("[]", selector.getHandle());
            result.put(selector.getId(), upstreamCaptor.getAllValues().get(i));
        }
        return result;
    }

    private static void assertHasUrl(final List<PublishedUpstream> upstreams, final String expectedUrl) {
        Assertions.assertNotNull(upstreams);
        Assertions.assertTrue(upstreams.stream().anyMatch(upstream -> expectedUrl.equals(upstream.url())),
                "Expected upstream URL " + expectedUrl + " in " + upstreams);
    }

    private static void assertLacksPort(final List<PublishedUpstream> upstreams, final String unexpectedPort) {
        Assertions.assertNotNull(upstreams);
        Assertions.assertTrue(upstreams.stream().noneMatch(upstream -> upstream.url().contains(unexpectedPort)),
                "Did not expect port " + unexpectedPort + " in " + upstreams);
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

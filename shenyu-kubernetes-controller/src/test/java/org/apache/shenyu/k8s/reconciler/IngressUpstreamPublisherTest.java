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

package org.apache.shenyu.k8s.reconciler;

import io.kubernetes.client.custom.IntOrString;
import io.kubernetes.client.informer.cache.Indexer;
import io.kubernetes.client.informer.cache.Lister;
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
import org.apache.shenyu.k8s.cache.IngressSelectorCache;
import org.apache.shenyu.k8s.common.BackendTarget;
import org.apache.shenyu.k8s.common.IngressBackendPort;
import org.apache.shenyu.k8s.common.IngressConstants;
import org.apache.shenyu.k8s.common.PublishedUpstream;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoMoreInteractions;
import static org.mockito.Mockito.when;

/**
 * Tests for {@link IngressBackendResolver} and {@link IngressUpstreamPublisher}.
 */
public final class IngressUpstreamPublisherTest {

    private static final String NS = "pub-ns";

    private Indexer<V1Service> serviceIndexer;

    private Indexer<V1Endpoints> endpointsIndexer;

    private ShenyuCacheRepository repository;

    private IngressUpstreamPublisher publisher;

    @BeforeEach
    @SuppressWarnings("unchecked")
    public void setUp() {
        serviceIndexer = mock(Indexer.class);
        endpointsIndexer = mock(Indexer.class);
        repository = mock(ShenyuCacheRepository.class);
        IngressBackendResolver resolver = new IngressBackendResolver(new Lister<>(serviceIndexer), new Lister<>(endpointsIndexer));
        publisher = new IngressUpstreamPublisher(repository, resolver);
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testPrimaryFallbackAndEmptyConvergenceMatrix() {
        mockService("svc-a", new V1ServicePort().name("http").port(80).targetPort(new IntOrString(8080)).protocol("TCP"),
                new V1ServicePort().name("alt").port(90).targetPort(new IntOrString(9090)).protocol("TCP"));
        BackendTarget primary = new BackendTarget("svc-a", IngressBackendPort.from(new V1ServiceBackendPort().number(80)));
        BackendTarget fallback = new BackendTarget("svc-a", IngressBackendPort.from(new V1ServiceBackendPort().number(90)));
        IngressSelectorCache.SelectorBinding binding = new IngressSelectorCache.SelectorBinding(primary, fallback);
        V1Ingress ingress = ingress(Map.of());
        SelectorData selector = selector("sel-matrix", PluginEnum.DIVIDE.getName(), "[]");

        // Primary has addresses and fallback also has addresses -> primary wins
        mockEndpoints("svc-a",
                new V1EndpointSubsetBuilder().withAddresses(new V1EndpointAddress().ip("10.0.0.1"))
                        .withPorts(new CoreV1EndpointPort().name("http").port(8080).protocol("TCP"),
                                new CoreV1EndpointPort().name("alt").port(9090).protocol("TCP")).build());
        publisher.publish(selector, binding, ingress);
        ArgumentCaptor<SelectorData> saved = ArgumentCaptor.forClass(SelectorData.class);
        ArgumentCaptor<List<PublishedUpstream>> upstreams = ArgumentCaptor.forClass(List.class);
        verify(repository).saveOrUpdateSelectorData(saved.capture(), upstreams.capture());
        assertEquals("[]", saved.getValue().getHandle());
        assertEquals("10.0.0.1:8080", upstreams.getValue().get(0).url());

        // Primary port absent, fallback (same Service, different port) available -> fallback wins
        mockEndpoints("svc-a",
                new V1EndpointSubsetBuilder().withAddresses(new V1EndpointAddress().ip("10.0.0.2"))
                        .withPorts(new CoreV1EndpointPort().name("alt").port(9090).protocol("TCP")).build());
        publisher.publish(selector, binding, ingress);
        saved = ArgumentCaptor.forClass(SelectorData.class);
        upstreams = ArgumentCaptor.forClass(List.class);
        verify(repository, org.mockito.Mockito.times(2)).saveOrUpdateSelectorData(saved.capture(), upstreams.capture());
        assertEquals("[]", saved.getValue().getHandle());
        assertEquals("10.0.0.2:9090", upstreams.getValue().get(0).url());

        // Both primary and fallback empty -> clear via saveSelectorWithoutUpstreams
        when(endpointsIndexer.getByKey(NS + "/svc-a")).thenReturn(null);
        publisher.publish(selector, binding, ingress);
        ArgumentCaptor<SelectorData> cleared = ArgumentCaptor.forClass(SelectorData.class);
        verify(repository).saveSelectorWithoutUpstreams(cleared.capture());
        assertEquals("[]", cleared.getValue().getHandle());
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testDivideProtocolIndexIncrementsContinuouslyAcrossSubsets() {
        mockService("svc-a", new V1ServicePort().name("http").port(80).targetPort(new IntOrString(8080)).protocol("TCP"));
        mockEndpoints("svc-a",
                new V1EndpointSubsetBuilder().withAddresses(new V1EndpointAddress().ip("10.0.0.1"))
                        .withPorts(new CoreV1EndpointPort().name("http").port(8080).protocol("TCP")).build(),
                new V1EndpointSubsetBuilder().withAddresses(new V1EndpointAddress().ip("10.0.0.2"), new V1EndpointAddress().ip("10.0.0.3"))
                        .withPorts(new CoreV1EndpointPort().name("http").port(8080).protocol("TCP")).build());
        V1Ingress ingress = ingress(Map.of(IngressConstants.UPSTREAMS_PROTOCOL_ANNOTATION_KEY, "https://,http://,https://"));
        SelectorData selector = selector("sel-proto", PluginEnum.DIVIDE.getName(), "[]");
        IngressSelectorCache.SelectorBinding binding = new IngressSelectorCache.SelectorBinding(
                new BackendTarget("svc-a", IngressBackendPort.from(new V1ServiceBackendPort().number(80))));

        publisher.publish(selector, binding, ingress);

        ArgumentCaptor<SelectorData> captor = ArgumentCaptor.forClass(SelectorData.class);
        ArgumentCaptor<List<PublishedUpstream>> upstreamCaptor = ArgumentCaptor.forClass(List.class);
        verify(repository).saveOrUpdateSelectorData(captor.capture(), upstreamCaptor.capture());
        assertEquals("[]", captor.getValue().getHandle());
        List<PublishedUpstream> upstreams = upstreamCaptor.getValue();
        assertEquals(3, upstreams.size());
        assertEquals("https://", upstreams.get(0).protocol());
        assertEquals("http://", upstreams.get(1).protocol());
        assertEquals("https://", upstreams.get(2).protocol());
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testWebSocketAlwaysUsesWsProtocolAndWeight100IgnoringServiceAnnotations() {
        V1Service primaryService = new V1ServiceBuilder()
                .withNewMetadata().withNamespace(NS).withName("ws-svc")
                .withAnnotations(Map.of(IngressConstants.UPSTREAMS_PROTOCOL_ANNOTATION_KEY, "wss://,wss://")).endMetadata()
                .withNewSpec().withPorts(new V1ServicePort().name("ws").port(8001).protocol("TCP")).endSpec()
                .build();
        V1Service fallbackService = new V1ServiceBuilder()
                .withNewMetadata().withNamespace(NS).withName("ws-fb-svc")
                .withAnnotations(Map.of(IngressConstants.UPSTREAMS_PROTOCOL_ANNOTATION_KEY, "wss://")).endMetadata()
                .withNewSpec().withPorts(new V1ServicePort().name("ws").port(8002).protocol("TCP")).endSpec()
                .build();
        when(serviceIndexer.getByKey(NS + "/ws-svc")).thenReturn(primaryService);
        when(serviceIndexer.getByKey(NS + "/ws-fb-svc")).thenReturn(fallbackService);
        mockEndpoints("ws-svc",
                new V1EndpointSubsetBuilder().withAddresses(new V1EndpointAddress().ip("10.0.0.1"), new V1EndpointAddress().ip("10.0.0.2"))
                        .withPorts(new CoreV1EndpointPort().name("ws").port(8001).protocol("TCP")).build());
        mockEndpoints("ws-fb-svc",
                new V1EndpointSubsetBuilder().withAddresses(new V1EndpointAddress().ip("10.0.0.9"))
                        .withPorts(new CoreV1EndpointPort().name("ws").port(8002).protocol("TCP")).build());
        SelectorData selector = selector("sel-ws", PluginEnum.WEB_SOCKET.getName(), "[]");
        IngressSelectorCache.SelectorBinding binding = new IngressSelectorCache.SelectorBinding(
                new BackendTarget("ws-svc", IngressBackendPort.from(new V1ServiceBackendPort().number(8001))),
                new BackendTarget("ws-fb-svc", IngressBackendPort.from(new V1ServiceBackendPort().number(8002))));
        V1Ingress ingress = ingress(Map.of(IngressConstants.UPSTREAMS_PROTOCOL_ANNOTATION_KEY, "wss://"));

        publisher.publish(selector, binding, ingress);

        // Primary cleared -> fallback WebSocket upstream also uses ws:// and weight 100
        when(endpointsIndexer.getByKey(NS + "/ws-svc")).thenReturn(null);
        publisher.publish(selector, binding, ingress);

        ArgumentCaptor<SelectorData> captor = ArgumentCaptor.forClass(SelectorData.class);
        ArgumentCaptor<List<PublishedUpstream>> upstreamCaptor = ArgumentCaptor.forClass(List.class);
        verify(repository, org.mockito.Mockito.times(2)).saveOrUpdateSelectorData(captor.capture(), upstreamCaptor.capture());
        assertEquals("[]", captor.getAllValues().get(0).getHandle());
        assertEquals("[]", captor.getAllValues().get(1).getHandle());
        List<PublishedUpstream> primaryUpstreams = upstreamCaptor.getAllValues().get(0);
        assertEquals(2, primaryUpstreams.size());
        for (PublishedUpstream upstream : primaryUpstreams) {
            assertEquals("ws://", upstream.protocol());
            assertEquals(100, upstream.weight());
        }
        List<PublishedUpstream> fallbackUpstreams = upstreamCaptor.getAllValues().get(1);
        assertEquals(1, fallbackUpstreams.size());
        assertEquals("10.0.0.9:8002", fallbackUpstreams.get(0).url());
        assertEquals("ws://", fallbackUpstreams.get(0).protocol());
        assertEquals(100, fallbackUpstreams.get(0).weight());
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testRulelessDefaultBackendDivideHonorsIngressProtocolAnnotation() {
        mockService("default-svc", new V1ServicePort().name("http").port(80).targetPort(new IntOrString(8080)).protocol("TCP"));
        mockEndpoints("default-svc",
                new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("10.0.0.1"), new V1EndpointAddress().ip("10.0.0.2"))
                        .withPorts(new CoreV1EndpointPort().name("http").port(8080).protocol("TCP")).build());
        SelectorData selector = selector("sel-default", PluginEnum.DIVIDE.getName(), "[]");
        IngressSelectorCache.SelectorBinding binding = new IngressSelectorCache.SelectorBinding(
                new BackendTarget("default-svc", IngressBackendPort.from(new V1ServiceBackendPort().number(80))));

        publisher.publish(selector, binding,
                ingress(Map.of(IngressConstants.UPSTREAMS_PROTOCOL_ANNOTATION_KEY, "https://,http://")));

        ArgumentCaptor<SelectorData> captor = ArgumentCaptor.forClass(SelectorData.class);
        ArgumentCaptor<List<PublishedUpstream>> upstreamCaptor = ArgumentCaptor.forClass(List.class);
        verify(repository).saveOrUpdateSelectorData(captor.capture(), upstreamCaptor.capture());
        assertEquals("[]", captor.getValue().getHandle());
        List<PublishedUpstream> upstreams = upstreamCaptor.getValue();
        assertEquals(2, upstreams.size());
        assertEquals("https://", upstreams.get(0).protocol());
        assertEquals("http://", upstreams.get(1).protocol());
    }

    @Test
    public void testUnboundSelectorIsForwardedUnchanged() {
        SelectorData unbound = selector("sel-unbound", PluginEnum.CONTEXT_PATH.getName(), "{\"custom\":true}");

        publisher.publish(unbound, null, ingress(Map.of()));

        verify(repository).saveOrUpdateSelectorData(unbound);
        verifyNoMoreInteractions(repository);
    }

    private void mockService(final String name, final V1ServicePort... ports) {
        when(serviceIndexer.getByKey(NS + "/" + name)).thenReturn(new V1ServiceBuilder()
                .withNewMetadata().withNamespace(NS).withName(name).endMetadata()
                .withNewSpec().withPorts(ports).endSpec()
                .build());
    }

    private void mockEndpoints(final String name, final io.kubernetes.client.openapi.models.V1EndpointSubset... subsets) {
        when(endpointsIndexer.getByKey(NS + "/" + name)).thenReturn(new V1EndpointsBuilder()
                .withNewMetadata().withNamespace(NS).withName(name).endMetadata()
                .withSubsets(subsets)
                .build());
    }

    private static V1Ingress ingress(final Map<String, String> annotations) {
        return new V1IngressBuilder()
                .withNewMetadata().withNamespace(NS).withName("ing").withAnnotations(annotations).endMetadata()
                .build();
    }

    private static SelectorData selector(final String id, final String plugin, final String handle) {
        return SelectorData.builder()
                .id(id)
                .pluginName(plugin)
                .name("/path")
                .handle(handle)
                .namespaceId("ns-id")
                .build();
    }
}

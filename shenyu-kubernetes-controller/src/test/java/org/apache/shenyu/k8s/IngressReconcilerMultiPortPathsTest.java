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
import io.kubernetes.client.openapi.models.V1HTTPIngressPath;
import io.kubernetes.client.openapi.models.V1HTTPIngressPathBuilder;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1IngressBuilder;
import io.kubernetes.client.openapi.models.V1IngressRule;
import io.kubernetes.client.openapi.models.V1IngressRuleBuilder;
import io.kubernetes.client.openapi.models.V1Secret;
import io.kubernetes.client.openapi.models.V1Service;
import io.kubernetes.client.openapi.models.V1ServiceBuilder;
import io.kubernetes.client.openapi.models.V1ServicePort;
import org.apache.shenyu.common.config.ssl.ShenyuSniAsyncMapping;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.k8s.cache.IngressCache;
import org.apache.shenyu.k8s.cache.IngressSelectorCache;
import org.apache.shenyu.k8s.cache.ServiceIngressCache;
import org.apache.shenyu.k8s.common.PublishedUpstream;
import org.apache.shenyu.k8s.common.ServiceIngressRelation;
import org.apache.shenyu.k8s.parser.IngressParser;
import org.apache.shenyu.k8s.reconciler.EndpointsReconciler;
import org.apache.shenyu.k8s.reconciler.IngressReconciler;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test for an ingress that routes several paths to the same service while the paths select
 * different service ports.
 */
public final class IngressReconcilerMultiPortPathsTest {

    private static final String NAMESPACE = "multi-port-paths-ns";

    private static final String INGRESS_NAME = "multi-port-paths-ingress";

    private static final String SERVICE_NAME = "multi-port-paths-service";

    private static final String OTHER_SERVICE_NAME = "multi-port-other-service";

    private static final int FIRST_PORT = 8001;

    private static final int SECOND_PORT = 8002;

    private static final int OTHER_PORT = 9001;

    private Indexer<V1Ingress> ingressIndexer;

    private Indexer<V1Endpoints> endpointsIndexer;

    private SharedIndexInformer<V1Service> serviceInformer;

    private SharedIndexInformer<V1Endpoints> endpointsInformer;

    private ShenyuCacheRepository shenyuCacheRepository;

    private Map<String, SelectorData> selectorStore;

    private IngressReconciler ingressReconciler;

    @BeforeEach
    @SuppressWarnings("unchecked")
    public void init() {
        final SharedIndexInformer<V1Ingress> ingressInformer = mock(SharedIndexInformer.class);
        final SharedIndexInformer<V1Secret> secretInformer = mock(SharedIndexInformer.class);
        serviceInformer = mock(SharedIndexInformer.class);
        endpointsInformer = mock(SharedIndexInformer.class);
        shenyuCacheRepository = mock(ShenyuCacheRepository.class);
        selectorStore = new ConcurrentHashMap<>();
        doAnswer(inv -> {
            SelectorData data = inv.getArgument(0);
            selectorStore.put(data.getId(), data);
            return null;
        }).when(shenyuCacheRepository).saveOrUpdateSelectorData(any());
        doAnswer(inv -> {
            SelectorData data = inv.getArgument(0);
            selectorStore.put(data.getId(), data);
            return null;
        }).when(shenyuCacheRepository).saveOrUpdateSelectorData(any(), any());
        doAnswer(inv -> {
            SelectorData data = inv.getArgument(0);
            selectorStore.put(data.getId(), data);
            return null;
        }).when(shenyuCacheRepository).saveSelectorWithoutUpstreams(any());
        when(shenyuCacheRepository.findSelectorData(anyString(), anyString()))
                .thenAnswer(inv -> selectorStore.get(inv.getArgument(1)));

        ingressIndexer = mock(Indexer.class);
        V1IngressRule mockedRule = new V1IngressRuleBuilder().withNewHttp().withPaths(
                        path("/first-api", FIRST_PORT),
                        path("/second-api", SECOND_PORT))
                .endHttp().build();
        V1Ingress mockedIngress = new V1IngressBuilder().withNewMetadata().withName(INGRESS_NAME).withNamespace(NAMESPACE).endMetadata()
                .withNewSpec().withIngressClassName("shenyu").withRules(mockedRule).endSpec()
                .withKind("Ingress").build();
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(mockedIngress);
        when(ingressInformer.getIndexer()).thenReturn(ingressIndexer);

        Indexer<V1Service> serviceIndexer = mock(Indexer.class);
        when(serviceIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(new V1ServiceBuilder()
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withNewSpec().withPorts(
                        new V1ServicePort().name("first").port(FIRST_PORT).protocol("TCP"),
                        new V1ServicePort().name("second").port(SECOND_PORT).protocol("TCP"))
                .endSpec().build());
        when(serviceIndexer.getByKey(NAMESPACE + "/" + OTHER_SERVICE_NAME)).thenReturn(new V1ServiceBuilder()
                .withNewMetadata().withNamespace(NAMESPACE).withName(OTHER_SERVICE_NAME).endMetadata()
                .withNewSpec().withPorts(new V1ServicePort().name("other").port(OTHER_PORT).protocol("TCP"))
                .endSpec().build());
        when(serviceInformer.getIndexer()).thenReturn(serviceIndexer);

        endpointsIndexer = mock(Indexer.class);
        V1Endpoints mockedEndpoints = new V1EndpointsBuilder().withKind("Endpoints")
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("127.0.0.1"))
                        .withPorts(new CoreV1EndpointPort().name("first").port(FIRST_PORT).protocol("TCP"),
                                new CoreV1EndpointPort().name("second").port(SECOND_PORT).protocol("TCP"))
                        .build())
                .build();
        V1Endpoints otherEndpoints = new V1EndpointsBuilder().withKind("Endpoints")
                .withNewMetadata().withNamespace(NAMESPACE).withName(OTHER_SERVICE_NAME).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("127.0.0.2"))
                        .withPorts(new CoreV1EndpointPort().name("other").port(OTHER_PORT).protocol("TCP"))
                        .build())
                .build();
        when(endpointsIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(mockedEndpoints);
        when(endpointsIndexer.getByKey(NAMESPACE + "/" + OTHER_SERVICE_NAME)).thenReturn(otherEndpoints);
        when(endpointsInformer.getIndexer()).thenReturn(endpointsIndexer);

        IngressParser ingressParser = new IngressParser(serviceInformer, endpointsInformer);
        ingressReconciler = new IngressReconciler(ingressInformer, secretInformer, shenyuCacheRepository,
                new ShenyuSniAsyncMapping(), ingressParser, mock(ApiClient.class));
    }

    @AfterEach
    public void tearDown() {
        IngressCache.getInstance().remove(NAMESPACE, INGRESS_NAME);
        IngressSelectorCache.getInstance().remove(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName());
        ServiceIngressCache.getInstance().removeAllIngressName(NAMESPACE, SERVICE_NAME);
        ServiceIngressCache.getInstance().removeAllIngressName(NAMESPACE, OTHER_SERVICE_NAME);
    }

    /**
     * test that the paths of an ingress are cached as a single service relation that keeps the port of
     * the first path, the limitation documented on IngressReconciler#parseServiceFromIngress.
     */
    @Test
    public void testOnlyThePortOfTheFirstPathIsCached() {
        Result result = Assertions.assertDoesNotThrow(
                () -> ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME)));

        Assertions.assertEquals(new Result(false), result);
        List<String> selectorIds = IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName());
        Assertions.assertEquals(2, selectorIds.size());
        List<ServiceIngressRelation> relations = ServiceIngressCache.getInstance().getIngressName(NAMESPACE, SERVICE_NAME);
        Assertions.assertEquals(1, relations.size());
        Assertions.assertEquals(INGRESS_NAME, relations.get(0).getIngressName());
        Assertions.assertEquals(Integer.valueOf(FIRST_PORT), relations.get(0).getPort().getNumber());
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testInitialApplyRegistersBindingsForIsolatedServiceAndPortRefresh() {
        V1IngressRule rule = new V1IngressRuleBuilder().withNewHttp().withPaths(
                        path("/first-api", FIRST_PORT),
                        path("/second-api", SECOND_PORT),
                        pathFor(OTHER_SERVICE_NAME, "/other-api", OTHER_PORT))
                .endHttp().build();
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(new V1IngressBuilder()
                .withNewMetadata().withName(INGRESS_NAME).withNamespace(NAMESPACE).endMetadata()
                .withNewSpec().withIngressClassName("shenyu").withRules(rule).endSpec()
                .withKind("Ingress").build());

        Assertions.assertEquals(new Result(false), ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME)));
        List<String> selectorIds = IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName());
        Assertions.assertEquals(3, selectorIds.size());
        final String firstId = selectorIds.get(0);
        final String secondId = selectorIds.get(1);
        clearInvocations(shenyuCacheRepository);

        when(endpointsIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(new V1EndpointsBuilder().withKind("Endpoints")
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("10.0.0.9"))
                        .withPorts(new CoreV1EndpointPort().name("first").port(FIRST_PORT).protocol("TCP"),
                                new CoreV1EndpointPort().name("second").port(SECOND_PORT).protocol("TCP"))
                        .build())
                .build());
        new EndpointsReconciler(endpointsInformer, serviceInformer, shenyuCacheRepository)
                .reconcile(new Request(NAMESPACE, SERVICE_NAME));

        ArgumentCaptor<SelectorData> updated = ArgumentCaptor.forClass(SelectorData.class);
        ArgumentCaptor<List<PublishedUpstream>> upstreamCaptor = ArgumentCaptor.forClass(List.class);
        verify(shenyuCacheRepository, times(2)).saveOrUpdateSelectorData(updated.capture(), upstreamCaptor.capture());
        Map<String, List<PublishedUpstream>> upstreamsBySelector = new LinkedHashMap<>();
        for (int i = 0; i < updated.getAllValues().size(); i++) {
            SelectorData selector = updated.getAllValues().get(i);
            Assertions.assertEquals("[]", selector.getHandle());
            upstreamsBySelector.put(selector.getId(), upstreamCaptor.getAllValues().get(i));
        }
        Assertions.assertEquals(2, upstreamsBySelector.size());
        Assertions.assertTrue(upstreamsBySelector.get(firstId).stream().anyMatch(u -> ("10.0.0.9:" + FIRST_PORT).equals(u.url())));
        Assertions.assertTrue(upstreamsBySelector.get(firstId).stream().noneMatch(u -> u.url().contains(":" + SECOND_PORT)));
        Assertions.assertTrue(upstreamsBySelector.get(secondId).stream().anyMatch(u -> ("10.0.0.9:" + SECOND_PORT).equals(u.url())));
        Assertions.assertTrue(upstreamsBySelector.get(secondId).stream().noneMatch(u -> u.url().contains(":" + FIRST_PORT)));
    }

    private static V1HTTPIngressPath path(final String path, final int port) {
        return pathFor(SERVICE_NAME, path, port);
    }

    private static V1HTTPIngressPath pathFor(final String serviceName, final String path, final int port) {
        return new V1HTTPIngressPathBuilder().withPath(path).withPathType("ImplementationSpecific")
                .withNewBackend()
                    .withNewService().withName(serviceName).withNewPort().withNumber(port).endPort().endService()
                .endBackend().build();
    }
}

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
import io.kubernetes.client.openapi.models.V1IngressTLSBuilder;
import io.kubernetes.client.openapi.models.V1Secret;
import io.kubernetes.client.openapi.models.V1Service;
import io.kubernetes.client.openapi.models.V1ServiceBuilder;
import io.kubernetes.client.openapi.models.V1ServicePort;
import io.netty.util.concurrent.ImmediateEventExecutor;
import org.apache.shenyu.common.config.ssl.ShenyuSniAsyncMapping;
import org.apache.shenyu.common.config.ssl.SslCrtAndKeyStream;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.PluginRoleEnum;
import org.apache.shenyu.k8s.cache.IngressCache;
import org.apache.shenyu.k8s.cache.IngressSecretCache;
import org.apache.shenyu.k8s.cache.IngressSelectorCache;
import org.apache.shenyu.k8s.cache.ServiceIngressCache;
import org.apache.shenyu.k8s.common.IngressConfiguration;
import org.apache.shenyu.k8s.common.IngressConstants;
import org.apache.shenyu.k8s.common.ServiceIngressRelation;
import org.apache.shenyu.k8s.common.ShenyuMemoryConfig;
import org.apache.shenyu.k8s.parser.EndpointsUnavailableException;
import org.apache.shenyu.k8s.parser.IngressParser;
import org.apache.shenyu.k8s.parser.IngressPluginDefinition;
import org.apache.shenyu.k8s.reconciler.EndpointsReconciler;
import org.apache.shenyu.k8s.reconciler.IngressReconciler;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.apache.shenyu.plugin.base.condition.judge.PredicateJudgeFactory;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.stream.Stream;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.containsString;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTimeout;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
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

    private Indexer<V1Ingress> ingressIndexer;

    private Indexer<V1Service> serviceIndexer;

    private Indexer<V1Endpoints> endpointsIndexer;

    private SharedIndexInformer<V1Service> serviceInformer;

    private SharedIndexInformer<V1Endpoints> endpointsInformer;

    private ShenyuCacheRepository shenyuCacheRepository;

    private IngressReconciler ingressReconciler;

    private final List<SelectorData> savedSelectorData = new ArrayList<>();

    @BeforeEach
    @SuppressWarnings("unchecked")
    public void init() {
        savedSelectorData.clear();
        SharedIndexInformer<V1Ingress> ingressInformer = mock(SharedIndexInformer.class);
        ingressIndexer = mock(Indexer.class);
        when(ingressInformer.getIndexer()).thenReturn(ingressIndexer);

        serviceInformer = mock(SharedIndexInformer.class);
        serviceIndexer = mock(Indexer.class);
        when(serviceInformer.getIndexer()).thenReturn(serviceIndexer);
        when(serviceIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(new V1ServiceBuilder()
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withNewSpec().withPorts(new V1ServicePort().name("http").port(BACKEND_PORT)
                        .targetPort(new IntOrString(ENDPOINT_PORT)).protocol("TCP")).endSpec()
                .build());

        endpointsInformer = mock(SharedIndexInformer.class);
        endpointsIndexer = mock(Indexer.class);
        when(endpointsInformer.getIndexer()).thenReturn(endpointsIndexer);
        V1Endpoints endpoints = new V1EndpointsBuilder()
                .withKind("Endpoints")
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("10.0.0.1"))
                        .withPorts(new CoreV1EndpointPort().name("http").port(ENDPOINT_PORT).protocol("TCP"))
                        .build())
                .build();
        when(endpointsIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(endpoints);

        shenyuCacheRepository = mock(ShenyuCacheRepository.class);
        when(shenyuCacheRepository.findRuleDataList(anyString())).thenReturn(Collections.emptyList());
        doAnswer(invocation -> {
            SelectorData data = invocation.getArgument(0);
            savedSelectorData.add(data);
            return null;
        }).when(shenyuCacheRepository).saveOrUpdateSelectorData(any());
        doAnswer(invocation -> {
            SelectorData data = invocation.getArgument(0);
            savedSelectorData.add(data);
            return null;
        }).when(shenyuCacheRepository).saveSelectorWithoutUpstreams(any());
        when(shenyuCacheRepository.findSelectorDataList(anyString())).thenAnswer(invocation -> new ArrayList<>(savedSelectorData));
        when(shenyuCacheRepository.findSelectorData(anyString(), anyString())).thenAnswer(invocation -> {
            String plugin = invocation.getArgument(0);
            String id = invocation.getArgument(1);
            return savedSelectorData.stream()
                    .filter(s -> plugin.equals(s.getPluginName()) && id.equals(s.getId()))
                    .reduce((first, second) -> second)
                    .orElse(null);
        });

        SharedIndexInformer<V1Secret> secretInformer = mock(SharedIndexInformer.class);
        ingressReconciler = new IngressReconciler(ingressInformer, secretInformer, shenyuCacheRepository,
                new ShenyuSniAsyncMapping(), new IngressParser(serviceInformer, endpointsInformer), mock(ApiClient.class));

        IngressCache.getInstance().remove(NAMESPACE, INGRESS_NAME);
        IngressSelectorCache.getInstance().remove(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName());
        IngressSelectorCache.getInstance().remove(NAMESPACE, INGRESS_NAME, PluginEnum.WEB_SOCKET.getName());
        ServiceIngressCache.getInstance().removeAllIngressName(NAMESPACE, SERVICE_NAME);
    }

    @Test
    public void testReconcileNewIngressPublishesOnceWithResolvedEndpointPort() {
        mockIngress(shenyuAnnotations(new HashMap<>()), "/test", "Exact", null);

        Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(false), result);
        assertNotNull(IngressCache.getInstance().get(NAMESPACE, INGRESS_NAME));
        List<ServiceIngressRelation> ingressRelations = ServiceIngressCache.getInstance().getIngressName(NAMESPACE, SERVICE_NAME);
        assertNotNull(ingressRelations);
        assertTrue(ingressRelations.stream().anyMatch(relation -> relation.isSameIngress(NAMESPACE, INGRESS_NAME)));
        verify(shenyuCacheRepository).saveOrUpdateRuleData(any());

        // Published exactly once directly with the resolved endpoint port (no initial declared-port write)
        assertEquals(1, savedSelectorData.size());
        assertEquals(PluginEnum.DIVIDE.getName(), savedSelectorData.get(0).getPluginName());
        assertThat(savedSelectorData.get(0).getHandle(), containsString("10.0.0.1:" + ENDPOINT_PORT));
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
    public void testRemovingIngressClassCleansUpSelectorsRulesRelationsAndCache() throws IOException {
        final String domain = "class-exit.example.com";
        final ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        IngressParser parserWithTls = mock(IngressParser.class);
        when(parserWithTls.getServiceLister()).thenReturn(new Lister<>(serviceIndexer));
        when(parserWithTls.getEndpointsLister()).thenReturn(new Lister<>(endpointsIndexer));
        when(parserWithTls.findPluginDefinition(any())).thenReturn(Optional.empty());
        List<ShenyuMemoryConfig> configs = new IngressParser(serviceInformer, endpointsInformer)
                .parse(buildIngress(shenyuAnnotations(new HashMap<>()), "/test", "Prefix", IngressConstants.SHENYU_INGRESS_CLASS), null);
        configs.get(0).setTlsConfigList(List.of(new SslCrtAndKeyStream(domain,
                new ByteArrayInputStream(sslResource("/ssl/localhost-cert.pem")),
                new ByteArrayInputStream(sslResource("/ssl/localhost-key.pem")))));
        when(parserWithTls.parse(any(), any())).thenReturn(configs);

        final IngressReconciler localReconciler = new IngressReconciler(ingressInformerFor(ingressIndexer), mockInformer(),
                shenyuCacheRepository, mapping, parserWithTls, mock(ApiClient.class));
        V1Ingress owned = new V1IngressBuilder(buildIngress(new HashMap<>(), "/test", "Prefix", IngressConstants.SHENYU_INGRESS_CLASS))
                .editSpec().withTls(new V1IngressTLSBuilder().withSecretName("tls-secret").withHosts(domain).build()).endSpec()
                .build();
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(owned);
        when(shenyuCacheRepository.findRuleDataList(anyString())).thenReturn(List.of(RuleData.builder().id("rule-exit").build()));
        try {
            localReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));
            assertNotNull(IngressCache.getInstance().get(NAMESPACE, INGRESS_NAME));
            assertFalse(ServiceIngressCache.getInstance().getIngressName(NAMESPACE, SERVICE_NAME).isEmpty());
            assertTrue(mapping.map(domain, ImmediateEventExecutor.INSTANCE.newPromise()).isSuccess());

            IngressSecretCache.getInstance().markTlsDirty(NAMESPACE, INGRESS_NAME);
            mockIngress(new HashMap<>(), "/test", "Prefix", "nginx");
            Result result = localReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

            assertEquals(new Result(false), result);
            final String selectorId = savedSelectorData.get(0).getId();
            verify(shenyuCacheRepository).deleteRuleData(eq(PluginEnum.DIVIDE.getName()), eq(selectorId), eq("rule-exit"));
            verify(shenyuCacheRepository, atLeastOnce()).deleteSelectorData(eq(PluginEnum.DIVIDE.getName()), eq(selectorId));
            assertNull(IngressCache.getInstance().get(NAMESPACE, INGRESS_NAME));
            assertNull(IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName()));
            assertTrue(ServiceIngressCache.getInstance().getIngressName(NAMESPACE, SERVICE_NAME).isEmpty());
            assertNull(IngressSecretCache.getInstance().getDomainByIngress(NAMESPACE, INGRESS_NAME));
            assertFalse(IngressSecretCache.getInstance().isTlsDirty(NAMESPACE, INGRESS_NAME));
            assertFalse(mapping.map(domain, ImmediateEventExecutor.INSTANCE.newPromise()).isSuccess());
        } finally {
            IngressSecretCache.getInstance().consumeTlsDirty(NAMESPACE, INGRESS_NAME);
            IngressSecretCache.getInstance().removeDomainByIngress(NAMESPACE, INGRESS_NAME);
            IngressSecretCache.getInstance().releaseDomain(domain, NAMESPACE, INGRESS_NAME);
            IngressSecretCache.getInstance().removeTlsRevision(NAMESPACE, INGRESS_NAME, domain);
        }
    }

    @Test
    public void testTlsStreamIoExceptionLeavesOldStateAndRelationsUnchanged() throws IOException {
        final String otherService = "other-service";
        IngressParser parser = mock(IngressParser.class);
        when(parser.getServiceLister()).thenReturn(new Lister<>(serviceIndexer));
        when(parser.getEndpointsLister()).thenReturn(new Lister<>(endpointsIndexer));
        when(parser.findPluginDefinition(any())).thenReturn(Optional.empty());
        V1Ingress first = buildIngress(shenyuAnnotations(new HashMap<>()), "/first", "Exact", null);
        List<ShenyuMemoryConfig> firstConfigs = new IngressParser(serviceInformer, endpointsInformer).parse(first, null);
        when(parser.parse(any(), any())).thenReturn(firstConfigs);

        IngressReconciler localReconciler = new IngressReconciler(ingressInformerFor(ingressIndexer), mockInformer(),
                shenyuCacheRepository, new ShenyuSniAsyncMapping(), parser, mock(ApiClient.class));
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(first);
        localReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));
        final String oldSelectorId = savedSelectorData.get(0).getId();

        InputStream failingStream = mock(InputStream.class);
        when(failingStream.readAllBytes()).thenThrow(new IOException("tls read failure"));
        ShenyuMemoryConfig failingConfig = new ShenyuMemoryConfig();
        failingConfig.setRouteConfigList(firstConfigs.get(0).getRouteConfigList());
        failingConfig.setTlsConfigList(List.of(new SslCrtAndKeyStream("broken.example.com",
                failingStream, new ByteArrayInputStream(new byte[]{1}))));
        when(parser.parse(any(), any())).thenReturn(List.of(failingConfig));

        V1Ingress second = new V1IngressBuilder(first)
                .editSpec().editFirstRule().editHttp().editFirstPath()
                .editBackend().editService().withName(otherService).endService().endBackend()
                .endPath().endHttp().endRule().endSpec()
                .build();
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(second);

        Result retry = localReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(true), retry);
        verify(shenyuCacheRepository, never()).deleteSelectorData(anyString(), eq(oldSelectorId));
        assertFalse(ServiceIngressCache.getInstance().getIngressName(NAMESPACE, SERVICE_NAME).isEmpty());
        assertTrue(ServiceIngressCache.getInstance().getIngressName(NAMESPACE, otherService).isEmpty());
        assertEquals(first, IngressCache.getInstance().get(NAMESPACE, INGRESS_NAME));
    }

    @Test
    public void testTlsDirtyMarkedDuringParseRemainsDirtyAfterReconcile() {
        IngressParser parser = mock(IngressParser.class);
        when(parser.getServiceLister()).thenReturn(new Lister<>(serviceIndexer));
        when(parser.getEndpointsLister()).thenReturn(new Lister<>(endpointsIndexer));
        when(parser.findPluginDefinition(any())).thenReturn(Optional.empty());
        V1Ingress ingress = buildIngress(shenyuAnnotations(new HashMap<>()), "/dirty", "Exact", null);
        List<ShenyuMemoryConfig> configs = new IngressParser(serviceInformer, endpointsInformer).parse(ingress, null);
        when(parser.parse(any(), any())).thenReturn(configs);

        IngressReconciler localReconciler = new IngressReconciler(ingressInformerFor(ingressIndexer), mockInformer(),
                shenyuCacheRepository, new ShenyuSniAsyncMapping(), parser, mock(ApiClient.class));
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(ingress);
        try {
            localReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

            IngressSecretCache.getInstance().markTlsDirty(NAMESPACE, INGRESS_NAME);
            when(parser.parse(any(), any())).thenAnswer(invocation -> {
                IngressSecretCache.getInstance().markTlsDirty(NAMESPACE, INGRESS_NAME);
                return configs;
            });

            Result result = localReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

            assertEquals(new Result(false), result);
            assertTrue(IngressSecretCache.getInstance().isTlsDirty(NAMESPACE, INGRESS_NAME));
        } finally {
            IngressSecretCache.getInstance().consumeTlsDirty(NAMESPACE, INGRESS_NAME);
        }
    }

    @Test
    public void testUppercaseWebSocketAnnotationIndexesAndCleansUnderWebSocketPlugin() {
        Map<String, String> annotations = new HashMap<>();
        annotations.put(IngressConstants.PLUGIN_WEB_SOCKET_ENABLED, "TRUE");
        mockIngress(shenyuAnnotations(annotations), "/ws-upper", "Prefix", null);

        Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(false), result);
        assertEquals(1, IngressSelectorCache.getInstance().getBindings(NAMESPACE, INGRESS_NAME, PluginEnum.WEB_SOCKET.getName()).size());
        assertNull(IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName()));

        mockIngress(new HashMap<>(), "/ws-upper", "Prefix", "nginx");
        ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        verify(shenyuCacheRepository, atLeastOnce()).deleteSelectorData(eq(PluginEnum.WEB_SOCKET.getName()), anyString());
        assertNull(IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, PluginEnum.WEB_SOCKET.getName()));
    }

    @Test
    public void testRulelessDefaultBackendWithTlsActivatesCertificate() throws IOException {
        final String domain = "default-tls.example.com";
        final ShenyuSniAsyncMapping mapping = new ShenyuSniAsyncMapping();
        mockIngressWithOnlyADefaultBackend(NAMESPACE, INGRESS_NAME);
        V1Ingress base = ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME);
        V1Ingress withTls = new V1IngressBuilder(base)
                .editSpec().withTls(new V1IngressTLSBuilder().withSecretName("tls-default").withHosts(domain).build()).endSpec()
                .build();
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(withTls);

        IngressParser parser = mock(IngressParser.class);
        when(parser.getServiceLister()).thenReturn(new Lister<>(serviceIndexer));
        when(parser.getEndpointsLister()).thenReturn(new Lister<>(endpointsIndexer));
        when(parser.findPluginDefinition(any())).thenReturn(Optional.empty());
        List<ShenyuMemoryConfig> configs = new IngressParser(serviceInformer, endpointsInformer).parse(base, null);
        configs.get(0).setTlsConfigList(List.of(new SslCrtAndKeyStream(domain,
                new ByteArrayInputStream(sslResource("/ssl/localhost-cert.pem")),
                new ByteArrayInputStream(sslResource("/ssl/localhost-key.pem")))));
        when(parser.parse(any(), any())).thenReturn(configs);

        IngressReconciler localReconciler = new IngressReconciler(ingressInformerFor(ingressIndexer), mockInformer(),
                shenyuCacheRepository, mapping, parser, mock(ApiClient.class));
        try {
            Result result = localReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

            assertEquals(new Result(false), result);
            assertTrue(mapping.map(domain, ImmediateEventExecutor.INSTANCE.newPromise()).isSuccess());
        } finally {
            when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(null);
            localReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));
            IngressSecretCache.getInstance().releaseDomain(domain, NAMESPACE, INGRESS_NAME);
            IngressSecretCache.getInstance().removeTlsRevision(NAMESPACE, INGRESS_NAME, domain);
        }
    }

    @Test
    public void testDefaultBackendDoesNotOverrideFirstPathPortInServiceRelation() {
        V1Ingress ingress = new V1IngressBuilder(buildIngress(shenyuAnnotations(new HashMap<>()), "/api", "Prefix", null))
                .editSpec().withDefaultBackend(new V1IngressBackendBuilder()
                        .withNewService().withName(SERVICE_NAME).withNewPort().withNumber(9091).endPort().endService()
                        .build())
                .endSpec()
                .build();
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(ingress);

        Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(false), result);
        List<ServiceIngressRelation> relations = ServiceIngressCache.getInstance().getIngressName(NAMESPACE, SERVICE_NAME);
        assertEquals(1, relations.size());
        assertEquals(Integer.valueOf(BACKEND_PORT), relations.get(0).getPort().getNumber());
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
    public void testParseFailureLeavesOldConfigurationUnchanged() {
        IngressParser failingParser = mock(IngressParser.class);
        when(failingParser.getServiceLister()).thenReturn(new Lister<>(serviceIndexer));
        when(failingParser.getEndpointsLister()).thenReturn(new Lister<>(endpointsIndexer));
        when(failingParser.findPluginDefinition(any())).thenReturn(java.util.Optional.empty());
        List<ShenyuMemoryConfig> initial = new IngressParser(serviceInformer, endpointsInformer)
                .parse(buildIngress(shenyuAnnotations(new HashMap<>()), "/test", "Exact", null), null);
        when(failingParser.parse(any(), any())).thenReturn(initial);

        SharedIndexInformer<V1Ingress> localIngressInformer = mockIngressInformer();
        V1Ingress first = buildIngress(shenyuAnnotations(new HashMap<>()), "/test", "Exact", null);
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(first);
        IngressReconciler localReconciler = new IngressReconciler(localIngressInformer, mockInformer(), shenyuCacheRepository,
                new ShenyuSniAsyncMapping(), failingParser, mock(ApiClient.class));
        localReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));
        final String oldSelectorId = savedSelectorData.get(0).getId();

        // Update triggers parse(), which throws EndpointsUnavailableException
        V1Ingress second = buildIngress(shenyuAnnotations(new HashMap<>()), "/test-updated", "Exact", null);
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(second);
        when(failingParser.parse(any(), any())).thenThrow(new EndpointsUnavailableException(NAMESPACE, "primary-svc"));

        Result retry = localReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(true), retry);
        verify(shenyuCacheRepository, never()).deleteSelectorData(anyString(), eq(oldSelectorId));
        assertEquals(first, IngressCache.getInstance().get(NAMESPACE, INGRESS_NAME));
    }

    @Test
    public void testReconcileIngressWithoutRulesSavesClearsAndReleasesGlobalDefaultBackend() {
        String secondIngress = "second-default-ingress";
        mockIngressWithOnlyADefaultBackend(NAMESPACE, INGRESS_NAME);
        mockIngressWithOnlyADefaultBackend(NAMESPACE, secondIngress);
        try {
            Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

            assertEquals(new Result(false), result);
            assertFalse(savedSelectorData.isEmpty(), "the default backend must be saved as the global default");
            SelectorData globalDefault = savedSelectorData.get(savedSelectorData.size() - 1);
            assertEquals(PluginEnum.DIVIDE.getName(), globalDefault.getPluginName());
            assertThat(globalDefault.getHandle(), containsString("10.0.0.1:" + ENDPOINT_PORT));
            assertNotNull(IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName()));

            // Endpoints become empty -> global default backend selector is cleared
            when(endpointsIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(null);
            new EndpointsReconciler(endpointsInformer, serviceInformer, shenyuCacheRepository)
                    .reconcile(new Request(NAMESPACE, SERVICE_NAME));
            verify(shenyuCacheRepository).saveSelectorWithoutUpstreams(any());

            // Delete owner -> deletes the fixed-ID selector BEFORE releasing globalDefaultBackend
            when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(null);
            ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));
            verify(shenyuCacheRepository).deleteSelectorData(eq(PluginEnum.DIVIDE.getName()), eq(globalDefault.getId()));
            assertNull(IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName()));

            // New Ingress claims ownership
            ingressReconciler.reconcile(new Request(NAMESPACE, secondIngress));
            assertNotNull(IngressSelectorCache.getInstance().get(NAMESPACE, secondIngress, PluginEnum.DIVIDE.getName()));
        } finally {
            when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(null);
            when(ingressIndexer.getByKey(NAMESPACE + "/" + secondIngress)).thenReturn(null);
            ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));
            ingressReconciler.reconcile(new Request(NAMESPACE, secondIngress));
        }
    }

    @Test
    public void testReconcileUpdatesConfigWhenIngressChanged() {
        mockIngress(shenyuAnnotations(new HashMap<>()), "/test", "Exact", null);
        ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));
        assertEquals(1, savedSelectorData.size());

        mockIngress(shenyuAnnotations(new HashMap<>()), "/test-changed", "Exact", null);
        Result result = ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));

        assertEquals(new Result(false), result);
        verify(shenyuCacheRepository, atLeastOnce())
                .deleteSelectorData(eq(PluginEnum.DIVIDE.getName()), eq(savedSelectorData.get(0).getId()));
        assertEquals(2, savedSelectorData.size());
    }

    @Test
    public void testContextPathCleanupOnUpdateAndDelete() {
        final Request request = new Request(NAMESPACE, INGRESS_NAME);
        mockIngress(shenyuAnnotations(Map.of(IngressConstants.PLUGIN_CONTEXT_PATH_PATH, "/old")), "/test", "Prefix", null);
        ingressReconciler.reconcile(request);
        SelectorData oldContext = savedSelector(PluginEnum.CONTEXT_PATH);
        final SelectorData oldDivide = savedSelector(PluginEnum.DIVIDE);
        when(shenyuCacheRepository.findRuleDataList(oldContext.getId()))
                .thenReturn(Collections.singletonList(RuleData.builder().id("old-rule").pluginName(oldContext.getPluginName()).build()));

        savedSelectorData.clear();
        mockIngress(shenyuAnnotations(Map.of(IngressConstants.PLUGIN_CONTEXT_PATH_PATH, "/new")), "/test", "Prefix", null);
        ingressReconciler.reconcile(request);
        verify(shenyuCacheRepository).deleteRuleData(PluginEnum.CONTEXT_PATH.getName(), oldContext.getId(), "old-rule");
        verify(shenyuCacheRepository).deleteSelectorData(PluginEnum.CONTEXT_PATH.getName(), oldContext.getId());
        verify(shenyuCacheRepository).deleteSelectorData(PluginEnum.DIVIDE.getName(), oldDivide.getId());

        // The selector still belongs to contextPath even when its rules have already gone.
        final SelectorData newContext = savedSelector(PluginEnum.CONTEXT_PATH);
        final SelectorData newDivide = savedSelector(PluginEnum.DIVIDE);
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(null);
        ingressReconciler.reconcile(request);
        verify(shenyuCacheRepository).deleteSelectorData(PluginEnum.CONTEXT_PATH.getName(), newContext.getId());
        verify(shenyuCacheRepository).deleteSelectorData(PluginEnum.DIVIDE.getName(), newDivide.getId());
        assertNull(IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, PluginEnum.DIVIDE.getName()));
    }

    private SelectorData savedSelector(final PluginEnum plugin) {
        return savedSelectorData.stream().filter(selector -> plugin.getName().equals(selector.getPluginName())).findFirst().orElseThrow();
    }

    @Test
    public void testCleanupPreservesSelectorRegisteredDuringDeletion() {
        final Request request = new Request(NAMESPACE, INGRESS_NAME);
        final String plugin = PluginEnum.DIVIDE.getName();
        final IngressSelectorCache cache = IngressSelectorCache.getInstance();
        mockIngress(shenyuAnnotations(new HashMap<>()), "/test", "Exact", null);
        ingressReconciler.reconcile(request);
        String oldId = savedSelector(PluginEnum.DIVIDE).getId();
        doAnswer(invocation -> {
            cache.put(NAMESPACE, INGRESS_NAME, plugin, "new-id", PluginEnum.CONTEXT_PATH.getName());
            return null;
        }).when(shenyuCacheRepository).deleteSelectorData(plugin, oldId);

        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(null);
        ingressReconciler.reconcile(request);

        assertEquals(Map.of("new-id", PluginEnum.CONTEXT_PATH.getName()), cache.getSelectorPlugins(NAMESPACE, INGRESS_NAME, plugin));
    }

    @Test
    public void testFailedCleanupKeepsSelectorForRetry() {
        final Request request = new Request(NAMESPACE, INGRESS_NAME);
        final String plugin = PluginEnum.DIVIDE.getName();
        mockIngress(shenyuAnnotations(new HashMap<>()), "/test", "Exact", null);
        ingressReconciler.reconcile(request);
        String oldId = savedSelector(PluginEnum.DIVIDE).getId();
        doThrow(new IllegalStateException("delete failed")).doNothing().when(shenyuCacheRepository).deleteSelectorData(plugin, oldId);

        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(null);
        assertThrows(IllegalStateException.class, () -> ingressReconciler.reconcile(request));
        assertEquals(List.of(oldId), IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, plugin));

        ingressReconciler.reconcile(request);
        assertNull(IngressSelectorCache.getInstance().get(NAMESPACE, INGRESS_NAME, plugin));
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

    /**
     * The gateway takes the lowest sort, so the order of the paths in the Ingress must not decide.
     */
    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    public void testMostSpecificPathGetsTheRequest(final boolean reversed) {
        List<V1HTTPIngressPath> paths = new ArrayList<>(List.of(
                pathWithBackend("Exact", "/orders/latest", 1),
                pathWithBackend("ImplementationSpecific", "/orders/latest/**", 2),
                pathWithBackend("ImplementationSpecific", "/orders/*", 3),
                pathWithBackend("ImplementationSpecific", "/orders/**", 4),
                pathWithBackend("Prefix", "/orders", 5),
                pathWithBackend("ImplementationSpecific", "/**", 6),
                pathWithBackend("Prefix", "/", 7)));
        if (reversed) {
            Collections.reverse(paths);
        }

        reconcileRules(new V1IngressRuleBuilder().withNewHttp().withPaths(paths).endHttp().build());

        assertEquals(List.of("/orders/latest", "/orders/latest/**", "/orders/*", "/orders/**", "/orders", "/", "/**"),
                selectorsBySort().map(selector -> pathCondition(selector).getParamValue()).distinct().toList());
        assertThat(routedHandle("/orders/latest"), containsString("10.0.1.1:"));
        assertThat(routedHandle("/orders/latest/7"), containsString("10.0.1.2:"));
        assertThat(routedHandle("/orders/7"), containsString("10.0.1.3:"));
        assertThat(routedHandle("/orders/7/items"), containsString("10.0.1.4:"));
        assertThat(routedHandle("/customers"), containsString("10.0.1.7:"));
    }

    /**
     * Both paths match the request, and the broader one is declared first. With an equal sort it would get the request.
     */
    @ParameterizedTest
    @CsvSource(delimiter = '|', value = {
        "Exact                  | /orders/new             | ImplementationSpecific | /orders/{orderId} | /orders/new",
        "Exact                  | /orders                 | ImplementationSpecific | /orders           | /orders",
        "Exact                  | /api                    | Prefix                 | '/api '           | /api",
        "Prefix                 | /orders/12              | ImplementationSpecific | /orders/???       | /orders/123",
        "Prefix                 | /orders/                | ImplementationSpecific | /orders/**        | /orders/7",
        "ImplementationSpecific | /orders/                | ImplementationSpecific | /orders/*         | /orders/",
        "ImplementationSpecific | /orders/*/detail        | ImplementationSpecific | /orders/*/*detail | /orders/42/detail",
        "ImplementationSpecific | /orders/v?              | ImplementationSpecific | /orders/v*        | /orders/v1",
        "ImplementationSpecific | /orders/{id:[0-9]{2}}   | ImplementationSpecific | /orders/{name}    | /orders/42",
        "ImplementationSpecific | /orders/{name}          | ImplementationSpecific | /orders/*         | /orders/42",
        "ImplementationSpecific | /orders/**/detail       | Prefix                 | /orders/          | /orders/42/detail",
        "ImplementationSpecific | /**/health              | Prefix                 | /                 | /orders/health",
        "ImplementationSpecific | /{tenant}/**            | ImplementationSpecific | /**               | /shop/orders"
    })
    public void testNarrowerPathGetsTheRequest(final String type, final String path, final String broaderType, final String broaderPath, final String requestPath) {
        reconcileRules(new V1IngressRuleBuilder().withNewHttp()
                .withPaths(pathWithBackend(broaderType, broaderPath, 2), pathWithBackend(type, path, 1)).endHttp().build());

        assertTrue(selectorsBySort().filter(selector -> PredicateJudgeFactory.judge(pathCondition(selector), requestPath))
                .anyMatch(selector -> selector.getHandle().contains("10.0.1.2:")));
        assertThat(routedHandle(requestPath), containsString("10.0.1.1:"));
    }

    /**
     * The sorts of HTTPRoute selectors start above 1 << 27, also for the least specific Ingress path.
     */
    @Test
    public void testSortStaysInTheRangeOfIngressSelectors() {
        final String longPath = "/" + "a".repeat(3000);
        reconcileRules(new V1IngressRuleBuilder().withNewHttp().withPaths(pathWithBackend("Prefix", "/", 1), pathWithBackend("ImplementationSpecific", "/**", 2)).endHttp().build(),
                new V1IngressRuleBuilder().withHost("shop.example.com").withNewHttp().withPaths(pathWithBackend("Exact", longPath, 3)).endHttp().build());

        assertEquals(List.of(longPath, "/", "/**"), selectorsBySort().map(selector -> pathCondition(selector).getParamValue()).distinct().toList());
        assertTrue(selectorsBySort().allMatch(selector -> selector.getSort() > 0 && selector.getSort() <= 1 << 27));
    }

    @Test
    public void testPathWithManyBracesIsSortedInTime() {
        final String path = "/{" + "{a}".repeat(28);
        final V1IngressRule rule = new V1IngressRuleBuilder().withNewHttp()
                .withPaths(pathWithBackend("ImplementationSpecific", path, 1), pathWithBackend("Exact", "/orders", 2)).endHttp().build();

        assertTimeout(Duration.ofSeconds(5), () -> reconcileRules(rule));

        assertEquals(List.of("/orders", path), selectorsBySort().map(selector -> pathCondition(selector).getParamValue()).distinct().toList());
    }

    /**
     * With shenyu.matchSortFirst the sort decides before the number of conditions, and a host still comes first.
     */
    @Test
    public void testHostComesBeforeALongerPath() {
        reconcileRules(new V1IngressRuleBuilder().withNewHttp().withPaths(pathWithBackend("Exact", "/orders/latest", 1)).endHttp().build(),
                new V1IngressRuleBuilder().withHost("shop.example.com").withNewHttp().withPaths(pathWithBackend("Prefix", "/", 2)).endHttp().build());

        assertEquals(List.of("/", "/orders/latest"), selectorsBySort().map(selector -> pathCondition(selector).getParamValue()).distinct().toList());
    }

    private V1HTTPIngressPath pathWithBackend(final String pathType, final String path, final int backend) {
        final String service = "backend-" + backend;
        when(serviceIndexer.getByKey(NAMESPACE + "/" + service)).thenReturn(new V1ServiceBuilder()
                .withNewMetadata().withNamespace(NAMESPACE).withName(service).endMetadata()
                .withNewSpec().withPorts(new V1ServicePort().name("http").port(BACKEND_PORT)
                        .targetPort(new IntOrString(ENDPOINT_PORT)).protocol("TCP")).endSpec()
                .build());
        when(endpointsIndexer.getByKey(NAMESPACE + "/" + service)).thenReturn(new V1EndpointsBuilder()
                .withNewMetadata().withNamespace(NAMESPACE).withName(service).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip("10.0.1." + backend))
                        .withPorts(new CoreV1EndpointPort().name("http").port(ENDPOINT_PORT).protocol("TCP"))
                        .build())
                .build());
        return new V1HTTPIngressPathBuilder().withPath(path).withPathType(pathType)
                .withNewBackend().withNewService().withName(service).withNewPort().withNumber(BACKEND_PORT).endPort().endService().endBackend()
                .build();
    }

    private void reconcileRules(final V1IngressRule... rules) {
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME)).thenReturn(new V1IngressBuilder().withKind("Ingress")
                .withNewMetadata().withName(INGRESS_NAME).withNamespace(NAMESPACE).withAnnotations(shenyuAnnotations(new HashMap<>())).endMetadata()
                .withNewSpec().withRules(rules).endSpec().build());
        ingressReconciler.reconcile(new Request(NAMESPACE, INGRESS_NAME));
    }

    private Stream<SelectorData> selectorsBySort() {
        return savedSelectorData.stream().sorted(Comparator.comparing(SelectorData::getSort));
    }

    private String routedHandle(final String requestPath) {
        return selectorsBySort().filter(selector -> PredicateJudgeFactory.judge(pathCondition(selector), requestPath)).findFirst().orElseThrow().getHandle();
    }

    private static ConditionData pathCondition(final SelectorData selector) {
        return selector.getConditionList().stream().filter(condition -> ParamTypeEnum.URI.getName().equals(condition.getParamType())).findFirst().orElseThrow();
    }

    private Map<String, String> shenyuAnnotations(final Map<String, String> annotations) {
        Map<String, String> allAnnotations = new HashMap<>();
        allAnnotations.put(IngressConstants.K8S_INGRESS_CLASS_ANNOTATION_KEY, IngressConstants.SHENYU_INGRESS_CLASS);
        allAnnotations.putAll(annotations);
        return allAnnotations;
    }

    private V1Ingress buildIngress(final Map<String, String> annotations, final String path,
                                   final String pathType, final String ingressClassName) {
        V1IngressRule rule = new V1IngressRuleBuilder().withNewHttp().withPaths(new V1HTTPIngressPathBuilder()
                        .withPath(path)
                        .withPathType(pathType)
                        .withNewBackend()
                            .withNewService().withName(SERVICE_NAME).withNewPort().withNumber(BACKEND_PORT).endPort().endService()
                        .endBackend()
                        .build())
                .endHttp().build();
        return new V1IngressBuilder()
                .withNewMetadata().withName(INGRESS_NAME).withNamespace(NAMESPACE)
                .withAnnotations(annotations).withLabels(new HashMap<>()).endMetadata()
                .withNewSpec().withRules(rule).withIngressClassName(ingressClassName).endSpec()
                .withKind("Ingress")
                .build();
    }

    private void mockIngress(final Map<String, String> annotations, final String path,
                             final String pathType, final String ingressClassName) {
        when(ingressIndexer.getByKey(NAMESPACE + "/" + INGRESS_NAME))
                .thenReturn(buildIngress(annotations, path, pathType, ingressClassName));
    }

    private void mockIngressWithOnlyADefaultBackend(final String namespace, final String ingressName) {
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName(ingressName).withNamespace(namespace)
                .withAnnotations(shenyuAnnotations(new HashMap<>())).endMetadata()
                .withNewSpec()
                    .withDefaultBackend(new V1IngressBackendBuilder()
                            .withNewService().withName(SERVICE_NAME).withNewPort().withNumber(BACKEND_PORT).endPort().endService()
                            .build())
                .endSpec()
                .withKind("Ingress")
                .build();
        when(ingressIndexer.getByKey(namespace + "/" + ingressName)).thenReturn(ingress);
    }

    @SuppressWarnings("unchecked")
    private SharedIndexInformer<V1Ingress> mockIngressInformer() {
        SharedIndexInformer<V1Ingress> ingressInformer = mock(SharedIndexInformer.class);
        ingressIndexer = mock(Indexer.class);
        when(ingressInformer.getIndexer()).thenReturn(ingressIndexer);
        return ingressInformer;
    }

    @SuppressWarnings("unchecked")
    private SharedIndexInformer<V1Ingress> ingressInformerFor(final Indexer<V1Ingress> indexer) {
        SharedIndexInformer<V1Ingress> ingressInformer = mock(SharedIndexInformer.class);
        when(ingressInformer.getIndexer()).thenReturn(indexer);
        return ingressInformer;
    }

    private static byte[] sslResource(final String path) throws IOException {
        try (InputStream inputStream = Objects.requireNonNull(IngressReconcilerTest.class.getResourceAsStream(path))) {
            return inputStream.readAllBytes();
        }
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

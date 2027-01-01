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

package org.apache.shenyu.k8s.parser;

import io.kubernetes.client.extended.controller.reconciler.Request;
import io.kubernetes.client.informer.SharedIndexInformer;
import io.kubernetes.client.informer.cache.Indexer;
import io.kubernetes.client.informer.cache.Lister;
import io.kubernetes.client.openapi.apis.CoreV1Api;
import io.kubernetes.client.openapi.models.V1EndpointAddress;
import io.kubernetes.client.openapi.models.V1EndpointSubsetBuilder;
import io.kubernetes.client.openapi.models.V1Endpoints;
import io.kubernetes.client.openapi.models.V1EndpointsBuilder;
import io.kubernetes.client.openapi.models.V1HTTPIngressPathBuilder;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1IngressBackendBuilder;
import io.kubernetes.client.openapi.models.V1IngressBuilder;
import io.kubernetes.client.openapi.models.V1IngressRule;
import io.kubernetes.client.openapi.models.V1IngressRuleBuilder;
import io.kubernetes.client.openapi.models.V1Service;
import org.apache.commons.lang3.tuple.Pair;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.PluginRoleEnum;
import org.apache.shenyu.k8s.common.IngressConfiguration;
import org.apache.shenyu.k8s.common.IngressConstants;
import org.apache.shenyu.k8s.common.ShenyuMemoryConfig;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Test for {@link IngressParser}.
 */
public class IngressParserTest {

    private static final String NAMESPACE = "dispatch-namespace";

    private static final String SERVICE_NAME = "dispatch-service";

    private IngressParser ingressParser;

    @BeforeEach
    @SuppressWarnings("unchecked")
    public void setUp() {
        SharedIndexInformer<V1Service> serviceInformer = mock(SharedIndexInformer.class);
        when(serviceInformer.getIndexer()).thenReturn(mock(Indexer.class));

        Indexer<V1Endpoints> endpointsIndexer = mock(Indexer.class);
        SharedIndexInformer<V1Endpoints> endpointsInformer = mock(SharedIndexInformer.class);
        when(endpointsInformer.getIndexer()).thenReturn(endpointsIndexer);

        V1Endpoints endpoints = new V1EndpointsBuilder()
                .withNewMetadata().withNamespace(NAMESPACE).withName(SERVICE_NAME).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder().withAddresses(new V1EndpointAddress().ip("10.0.0.1")).build())
                .build();
        when(endpointsIndexer.getByKey(NAMESPACE + "/" + SERVICE_NAME)).thenReturn(endpoints);

        ingressParser = new IngressParser(serviceInformer, endpointsInformer);
    }

    @Test
    public void testDispatchToDivideWhenNoPluginAnnotationEnabled() {
        List<ShenyuMemoryConfig> configs = parse(new HashMap<>(), "Exact");

        assertEquals(1, configs.size());
        assertEquals(Arrays.asList(PluginEnum.DIVIDE.getName()), pluginNames(configs));
    }

    @Test
    public void testDispatchAddsContextPathConfigForPrefixPath() {
        Map<String, String> annotations = new HashMap<>();
        annotations.put(IngressConstants.PLUGIN_CONTEXT_PATH_PATH, "/test");

        List<ShenyuMemoryConfig> configs = parse(annotations, "Prefix");

        assertEquals(2, configs.size());
        List<String> pluginNames = pluginNames(configs);
        assertTrue(pluginNames.contains(PluginEnum.CONTEXT_PATH.getName()));
        assertTrue(pluginNames.contains(PluginEnum.DIVIDE.getName()));
    }

    @Test
    public void testDispatchAddsSingleContextPathConfigForMultiplePrefixPathsInSingleRule() {
        V1IngressRule rule = new V1IngressRuleBuilder().withNewHttp().withPaths(
                new V1HTTPIngressPathBuilder()
                        .withPath("/alpha")
                        .withPathType("Prefix")
                        .withNewBackend()
                            .withNewService().withName(SERVICE_NAME).withNewPort().withNumber(9090).endPort().endService()
                        .endBackend()
                        .build(),
                new V1HTTPIngressPathBuilder()
                        .withPath("/beta")
                        .withPathType("Prefix")
                        .withNewBackend()
                            .withNewService().withName(SERVICE_NAME).withNewPort().withNumber(9090).endPort().endService()
                        .endBackend()
                        .build())
                .endHttp().build();
        Map<String, String> annotations = new HashMap<>();
        annotations.put(IngressConstants.K8S_INGRESS_CLASS_ANNOTATION_KEY, IngressConstants.SHENYU_INGRESS_CLASS);
        annotations.put(IngressConstants.PLUGIN_CONTEXT_PATH_PATH, "/test");
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName("multi-prefix-rule").withNamespace(NAMESPACE)
                .withAnnotations(annotations).withLabels(new HashMap<>()).endMetadata()
                .withNewSpec().withRules(rule).endSpec()
                .withKind("Ingress")
                .build();

        List<ShenyuMemoryConfig> configs = ingressParser.parse(ingress, mock(CoreV1Api.class));

        assertEquals(2, configs.size());
        long contextPathRouteCount = pluginNames(configs).stream()
                .filter(PluginEnum.CONTEXT_PATH.getName()::equals)
                .count();
        assertEquals(2L, contextPathRouteCount);
    }

    @Test
    public void testDispatchAddsSingleContextPathConfigForMultiplePrefixRules() {
        V1IngressRule firstRule = new V1IngressRuleBuilder().withHost("a.example.com").withNewHttp().withPaths(
                new V1HTTPIngressPathBuilder()
                        .withPath("/alpha")
                        .withPathType("Prefix")
                        .withNewBackend()
                            .withNewService().withName(SERVICE_NAME).withNewPort().withNumber(9090).endPort().endService()
                        .endBackend()
                        .build())
                .endHttp().build();
        V1IngressRule secondRule = new V1IngressRuleBuilder().withHost("b.example.com").withNewHttp().withPaths(
                new V1HTTPIngressPathBuilder()
                        .withPath("/beta")
                        .withPathType("Prefix")
                        .withNewBackend()
                            .withNewService().withName(SERVICE_NAME).withNewPort().withNumber(9090).endPort().endService()
                        .endBackend()
                        .build())
                .endHttp().build();
        Map<String, String> annotations = new HashMap<>();
        annotations.put(IngressConstants.K8S_INGRESS_CLASS_ANNOTATION_KEY, IngressConstants.SHENYU_INGRESS_CLASS);
        annotations.put(IngressConstants.PLUGIN_CONTEXT_PATH_PATH, "/test");
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName("multi-prefix-rules").withNamespace(NAMESPACE)
                .withAnnotations(annotations).withLabels(new HashMap<>()).endMetadata()
                .withNewSpec().withRules(firstRule, secondRule).endSpec()
                .withKind("Ingress")
                .build();

        List<ShenyuMemoryConfig> configs = ingressParser.parse(ingress, mock(CoreV1Api.class));

        assertEquals(2, configs.size());
        long contextPathRouteCount = pluginNames(configs).stream()
                .filter(PluginEnum.CONTEXT_PATH.getName()::equals)
                .count();
        assertEquals(2L, contextPathRouteCount);
    }

    @Test
    public void testDispatchToDubboWhenEnabled() {
        Map<String, String> annotations = new HashMap<>();
        annotations.put(IngressConstants.PLUGIN_DUBBO_ENABLED, "true");

        List<ShenyuMemoryConfig> configs = parse(annotations, "Exact");

        assertEquals(1, configs.size());
        assertEquals(Arrays.asList(PluginEnum.DUBBO.getName()), pluginNames(configs));
    }

    @Test
    public void testDispatchToWebSocketWhenEnabled() {
        Map<String, String> annotations = new HashMap<>();
        annotations.put(IngressConstants.PLUGIN_WEB_SOCKET_ENABLED, "true");

        List<ShenyuMemoryConfig> configs = parse(annotations, "Exact");

        assertEquals(1, configs.size());
        assertEquals(Arrays.asList(PluginEnum.WEB_SOCKET.getName()), pluginNames(configs));
    }

    @Test
    public void testDispatchToGrpcWhenEnabled() {
        Map<String, String> annotations = new HashMap<>();
        annotations.put(IngressConstants.PLUGIN_GRPC_ENABLED, "true");

        List<ShenyuMemoryConfig> configs = parse(annotations, "Exact");

        assertEquals(1, configs.size());
        assertEquals(Arrays.asList(PluginEnum.GRPC.getName()), pluginNames(configs));
    }

    @Test
    public void testDispatchToSofaWhenEnabled() {
        Map<String, String> annotations = new HashMap<>();
        annotations.put(IngressConstants.PLUGIN_SOFA_ENABLED, "true");

        List<ShenyuMemoryConfig> configs = parse(annotations, "Exact");

        assertEquals(1, configs.size());
        assertEquals(Arrays.asList(PluginEnum.SOFA.getName()), pluginNames(configs));
    }

    @Test
    public void testDispatchToExternalDefinitionWhenMatched() {
        ingressParser = new IngressParser(mockInformer(), mockInformer(), Collections.singletonList(new FakeIngressPluginDefinition()));
        Map<String, String> annotations = new HashMap<>();
        annotations.put("shenyu.apache.org/plugin-fake-enabled", "true");
        annotations.put(IngressConstants.PLUGIN_DUBBO_ENABLED, "true");

        List<ShenyuMemoryConfig> configs = parse(annotations, "Exact");

        assertEquals(1, configs.size());
        assertEquals(Collections.singletonList("fake"), pluginNames(configs));
    }

    @Test
    public void testDispatchToDivideWhenAllPluginAnnotationsDisabled() {
        Map<String, String> annotations = new HashMap<>();
        for (String key : Arrays.asList(IngressConstants.PLUGIN_DUBBO_ENABLED, IngressConstants.PLUGIN_WEB_SOCKET_ENABLED,
                IngressConstants.PLUGIN_BRPC_ENABLED, IngressConstants.PLUGIN_GRPC_ENABLED, IngressConstants.PLUGIN_SOFA_ENABLED)) {
            annotations.put(key, "false");
        }

        List<ShenyuMemoryConfig> configs = parse(annotations, "Exact");

        assertEquals(1, configs.size());
        assertEquals(Arrays.asList(PluginEnum.DIVIDE.getName()), pluginNames(configs));
    }

    @Test
    public void testDispatchToDivideForAnIngressWithOnlyADefaultBackend() {
        // an ingress without rules routes every request to its defaultBackend, which becomes the global default
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName("default-backend-ingress").withNamespace(NAMESPACE).endMetadata()
                .withNewSpec()
                    .withDefaultBackend(new V1IngressBackendBuilder()
                            .withNewService().withName(SERVICE_NAME).withNewPort().withNumber(9090).endPort().endService()
                            .build())
                .endSpec()
                .withKind("Ingress")
                .build();

        List<ShenyuMemoryConfig> configs = ingressParser.parse(ingress, mock(CoreV1Api.class));

        assertEquals(1, configs.size());
        Pair<Pair<String, String>, IngressConfiguration> defaultBackend = configs.get(0).getGlobalDefaultBackend();
        assertEquals(NAMESPACE + "/default-backend-ingress", defaultBackend.getLeft().getLeft());
        assertEquals(SERVICE_NAME, defaultBackend.getLeft().getRight());
    }

    @Test
    public void testDispatchToDivideNextToARuleWhichNamesAHostOnly() {
        // a rule may name a host without an http block. It has no path to strip, and the other rules are routed as before.
        V1IngressRule hostOnlyRule = new V1IngressRuleBuilder().withHost("demo.example.com").build();
        V1IngressRule prefixRule = new V1IngressRuleBuilder().withNewHttp().withPaths(new V1HTTPIngressPathBuilder()
                        .withPath("/test")
                        .withPathType("Prefix")
                        .withNewBackend()
                            .withNewService().withName(SERVICE_NAME).withNewPort().withNumber(9090).endPort().endService()
                        .endBackend()
                        .build())
                .endHttp().build();
        Map<String, String> annotations = new HashMap<>();
        annotations.put(IngressConstants.K8S_INGRESS_CLASS_ANNOTATION_KEY, IngressConstants.SHENYU_INGRESS_CLASS);
        annotations.put(IngressConstants.PLUGIN_CONTEXT_PATH_PATH, "/test");
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName("host-only-ingress").withNamespace(NAMESPACE)
                .withAnnotations(annotations).withLabels(new HashMap<>()).endMetadata()
                .withNewSpec().withRules(hostOnlyRule, prefixRule).endSpec()
                .withKind("Ingress")
                .build();

        List<ShenyuMemoryConfig> configs = ingressParser.parse(ingress, mock(CoreV1Api.class));

        assertEquals(2, configs.size());
        List<String> pluginNames = pluginNames(configs);
        assertTrue(pluginNames.contains(PluginEnum.CONTEXT_PATH.getName()));
        assertTrue(pluginNames.contains(PluginEnum.DIVIDE.getName()));
    }

    private List<ShenyuMemoryConfig> parse(final Map<String, String> annotations, final String pathType) {
        Map<String, String> allAnnotations = new HashMap<>();
        allAnnotations.put(IngressConstants.K8S_INGRESS_CLASS_ANNOTATION_KEY, IngressConstants.SHENYU_INGRESS_CLASS);
        allAnnotations.putAll(annotations);

        V1IngressRule rule = new V1IngressRuleBuilder().withNewHttp().withPaths(new V1HTTPIngressPathBuilder()
                        .withPath("/test")
                        .withPathType(pathType)
                        .withNewBackend()
                            .withNewService().withName(SERVICE_NAME).withNewPort().withNumber(9090).endPort().endService()
                        .endBackend()
                        .build())
                .endHttp().build();
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName("dispatch-ingress").withNamespace(NAMESPACE)
                .withAnnotations(allAnnotations).withLabels(new HashMap<>()).endMetadata()
                .withNewSpec().withRules(rule).endSpec()
                .withKind("Ingress")
                .build();

        return ingressParser.parse(ingress, mock(CoreV1Api.class));
    }

    private List<String> pluginNames(final List<ShenyuMemoryConfig> configs) {
        return configs.stream()
                .map(ShenyuMemoryConfig::getRouteConfigList)
                .filter(Objects::nonNull)
                .flatMap(List::stream)
                .map(IngressConfiguration::getSelectorData)
                .filter(Objects::nonNull)
                .map(SelectorData::getPluginName)
                .collect(Collectors.toList());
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

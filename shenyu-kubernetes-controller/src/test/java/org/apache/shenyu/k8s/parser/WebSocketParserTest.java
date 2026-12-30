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

import io.kubernetes.client.openapi.apis.CoreV1Api;
import io.kubernetes.client.openapi.models.V1HTTPIngressPathBuilder;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1IngressBuilder;
import io.kubernetes.client.openapi.models.V1IngressRule;
import io.kubernetes.client.openapi.models.V1IngressRuleBuilder;
import io.kubernetes.client.openapi.models.V1IngressTLS;
import io.kubernetes.client.openapi.models.V1IngressTLSBuilder;
import io.kubernetes.client.openapi.models.V1Secret;
import io.kubernetes.client.openapi.models.V1SecretBuilder;
import io.kubernetes.client.openapi.models.V1ServiceBackendPort;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.k8s.common.BackendTarget;
import org.apache.shenyu.k8s.common.IngressBackendPort;
import org.apache.shenyu.k8s.common.IngressConfiguration;
import org.apache.shenyu.k8s.common.ShenyuMemoryConfig;
import org.junit.jupiter.api.Test;

import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.containsString;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Test for {@link WebSocketParser}.
 */
public class WebSocketParserTest {

    private static final String NAMESPACE = "ws-namespace";

    private static final String SERVICE_NAME = "ws-service";

    @Test
    public void testParseIngressRuleToWebSocketSelectorRuleAndBinding() {
        V1Ingress ingress = createIngress(createRule("www.example.com", "/ws", "Prefix", SERVICE_NAME, 8001),
                Collections.emptyMap(), null);

        ShenyuMemoryConfig config = new WebSocketParser().parse(ingress, null);

        List<IngressConfiguration> routeConfigList = config.getRouteConfigList();
        assertNotNull(routeConfigList);
        assertEquals(1, routeConfigList.size());

        SelectorData selectorData = routeConfigList.get(0).getSelectorData();
        assertNotNull(selectorData);
        assertEquals(PluginEnum.WEB_SOCKET.getName(), selectorData.getPluginName());
        assertEquals(String.valueOf(PluginEnum.WEB_SOCKET.getCode()), selectorData.getPluginId());
        assertEquals("/ws", selectorData.getName());
        assertEquals("[]", selectorData.getHandle());
        assertEquals(2, selectorData.getConditionList().size());
        assertEquals("www.example.com", selectorData.getConditionList().get(0).getParamValue());
        assertEquals(ParamTypeEnum.DOMAIN.getName(), selectorData.getConditionList().get(0).getParamType());
        assertEquals(OperatorEnum.EQ.getAlias(), selectorData.getConditionList().get(0).getOperator());
        assertEquals("/ws", selectorData.getConditionList().get(1).getParamValue());
        assertEquals(ParamTypeEnum.URI.getName(), selectorData.getConditionList().get(1).getParamType());
        assertEquals(OperatorEnum.STARTS_WITH.getAlias(), selectorData.getConditionList().get(1).getOperator());

        assertEquals(new BackendTarget(SERVICE_NAME, IngressBackendPort.from(new V1ServiceBackendPort().number(8001))),
                routeConfigList.get(0).getPrimaryBackend());
        assertNull(routeConfigList.get(0).getFallbackBackend());

        List<RuleData> ruleDataList = routeConfigList.get(0).getRuleDataList();
        assertEquals(1, ruleDataList.size());
        assertEquals("/ws", ruleDataList.get(0).getName());
        assertEquals(PluginEnum.WEB_SOCKET.getName(), ruleDataList.get(0).getPluginName());
        assertThat(ruleDataList.get(0).getHandle(), containsString("\"timeout\":3000"));
    }

    @Test
    public void testPathTypeToOperatorMapping() {
        assertEquals(OperatorEnum.EQ.getAlias(), parseFirstPathConditionOperator("Exact"));
        assertEquals(OperatorEnum.STARTS_WITH.getAlias(), parseFirstPathConditionOperator("Prefix"));
        assertEquals(OperatorEnum.MATCH.getAlias(), parseFirstPathConditionOperator("ImplementationSpecific"));
        assertEquals(OperatorEnum.MATCH.getAlias(), parseFirstPathConditionOperator("Unknown"));
    }

    @Test
    public void testParseIngressRuleWithoutHost() {
        V1Ingress ingress = createIngress(createRule(null, "/ws", "Prefix", SERVICE_NAME, 8001),
                Collections.emptyMap(), null);

        ShenyuMemoryConfig config = new WebSocketParser().parse(ingress, null);

        List<ConditionData> conditionList = config.getRouteConfigList().get(0).getSelectorData().getConditionList();
        assertEquals(1, conditionList.size());
        assertEquals(ParamTypeEnum.URI.getName(), conditionList.get(0).getParamType());
    }

    @Test
    public void testParseIngressRuleSkipsPathWithoutPath() {
        V1IngressRule rule = new V1IngressRuleBuilder()
                .withNewHttp().withPaths(new V1HTTPIngressPathBuilder().withNewBackend().withNewService()
                        .withName(SERVICE_NAME).withNewPort().withNumber(8001).endPort().endService().endBackend().build())
                .endHttp().build();
        V1Ingress ingress = createIngress(rule, Collections.emptyMap(), null);

        ShenyuMemoryConfig config = new WebSocketParser().parse(ingress, null);

        List<IngressConfiguration> routeConfigList = config.getRouteConfigList();
        assertNotNull(routeConfigList);
        assertEquals(0, routeConfigList.size());
    }

    @Test
    public void testParseIngressRuleRecordsFallbackBackendTarget() {
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName("ws-ingress").withNamespace(NAMESPACE).withAnnotations(Collections.emptyMap()).endMetadata()
                .withNewSpec()
                .withNewDefaultBackend().withNewService().withName(SERVICE_NAME).withNewPort().withNumber(8001).endPort().endService().endDefaultBackend()
                .withRules(createRule(null, "/ws", "Prefix", "primary-ws", 8002))
                .endSpec()
                .build();

        ShenyuMemoryConfig config = new WebSocketParser().parse(ingress, null);

        IngressConfiguration route = config.getRouteConfigList().get(0);
        assertEquals("[]", route.getSelectorData().getHandle());
        assertEquals(new BackendTarget("primary-ws", IngressBackendPort.from(new V1ServiceBackendPort().number(8002))),
                route.getPrimaryBackend());
        assertEquals(new BackendTarget(SERVICE_NAME, IngressBackendPort.from(new V1ServiceBackendPort().number(8001))),
                route.getFallbackBackend());
    }

    @Test
    public void testParseTlsConfigurations() throws Exception {
        CoreV1Api coreV1Api = mock(CoreV1Api.class);
        Map<String, byte[]> secretData = new HashMap<>();
        secretData.put("tls.crt", "crt".getBytes());
        secretData.put("tls.key", "key".getBytes());
        V1Secret secret = new V1SecretBuilder()
                .withNewMetadata().withName("ws-tls-secret").withNamespace(NAMESPACE).endMetadata()
                .withData(secretData)
                .build();
        when(coreV1Api.readNamespacedSecret(eq("ws-tls-secret"), eq(NAMESPACE), anyString())).thenReturn(secret);

        V1Ingress ingress = createIngress(createRule(null, "/ws", "Prefix", SERVICE_NAME, 8001),
                Collections.emptyMap(),
                new V1IngressTLSBuilder().withHosts(Arrays.asList("www.example.com")).withSecretName("ws-tls-secret").build());

        ShenyuMemoryConfig config = new WebSocketParser().parse(ingress, coreV1Api);

        assertNotNull(config.getTlsConfigList());
        assertEquals(1, config.getTlsConfigList().size());
        assertEquals("www.example.com", config.getTlsConfigList().get(0).getDomain());
    }

    @Test
    public void testParseWithoutSpecReturnsEmptyConfig() {
        V1Ingress ingress = new V1IngressBuilder()
                .withNewMetadata().withName("ws-ingress").withNamespace(NAMESPACE).endMetadata()
                .build();

        ShenyuMemoryConfig config = new WebSocketParser().parse(ingress, null);

        assertNull(config.getRouteConfigList());
        assertNull(config.getGlobalDefaultBackend());
    }

    private String parseFirstPathConditionOperator(final String pathType) {
        V1Ingress ingress = createIngress(createRule(null, "/ws", pathType, SERVICE_NAME, 8001),
                Collections.emptyMap(), null);
        ShenyuMemoryConfig config = new WebSocketParser().parse(ingress, null);
        return config.getRouteConfigList().get(0).getSelectorData().getConditionList().get(0).getOperator();
    }

    private V1IngressRule createRule(final String host, final String path, final String pathType,
                                     final String serviceName, final int port) {
        V1HTTPIngressPathBuilder ingressPathBuilder = new V1HTTPIngressPathBuilder()
                .withPath(path)
                .withPathType(pathType)
                .withNewBackend()
                    .withNewService().withName(serviceName).withNewPort().withNumber(port).endPort().endService()
                .endBackend();
        return new V1IngressRuleBuilder().withHost(host).withNewHttp().withPaths(ingressPathBuilder.build()).endHttp().build();
    }

    private V1Ingress createIngress(final V1IngressRule rule, final Map<String, String> annotations, final V1IngressTLS tls) {
        V1IngressBuilder builder = new V1IngressBuilder()
                .withNewMetadata().withName("ws-ingress").withNamespace(NAMESPACE).withAnnotations(annotations).endMetadata()
                .withNewSpec().withRules(rule).endSpec();
        if (Objects.nonNull(tls)) {
            builder.editSpec().withTls(tls).endSpec();
        }
        return builder.build();
    }
}

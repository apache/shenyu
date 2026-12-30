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

import io.kubernetes.client.openapi.ApiException;
import io.kubernetes.client.openapi.apis.CoreV1Api;
import io.kubernetes.client.openapi.models.V1HTTPIngressPath;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1IngressBackend;
import io.kubernetes.client.openapi.models.V1IngressRule;
import io.kubernetes.client.openapi.models.V1IngressTLS;
import io.kubernetes.client.openapi.models.V1Secret;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.tuple.Pair;
import org.apache.shenyu.common.config.ssl.SslCrtAndKeyStream;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.impl.WebSocketRuleHandle;
import org.apache.shenyu.common.enums.LoadBalanceEnum;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.k8s.common.BackendTarget;
import org.apache.shenyu.k8s.common.IngressConfiguration;
import org.apache.shenyu.k8s.common.IngressConstants;
import org.apache.shenyu.k8s.common.ShenyuMemoryConfig;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.ByteArrayInputStream;
import java.io.InputStream;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;

/**
 * Parser of Ingress WebSocket Annotations. Produces routing structures and backend bindings only;
 * live endpoint addresses are resolved by the reconciler under the Ingress lock.
 */
public class WebSocketParser implements K8sResourceParser<V1Ingress> {

    private static final Logger LOG = LoggerFactory.getLogger(IngressParser.class);

    /**
     * Instantiates a new WebSocket ingress parser.
     */
    public WebSocketParser() {
    }

    /**
     * Parse ingress to ShenyuMemoryConfig.
     *
     * @param ingress ingress resource
     * @param coreV1Api coreV1Api
     * @return ShenyuMemoryConfig
     */
    @Override
    public ShenyuMemoryConfig parse(final V1Ingress ingress, final CoreV1Api coreV1Api) {
        ShenyuMemoryConfig res = new ShenyuMemoryConfig();

        if (Objects.nonNull(ingress.getSpec())) {
            V1IngressBackend webSocketBackend = ingress.getSpec().getDefaultBackend();
            List<V1IngressRule> rules = ingress.getSpec().getRules();
            List<V1IngressTLS> tlsList = ingress.getSpec().getTls();

            String namespace = Objects.requireNonNull(ingress.getMetadata()).getNamespace();
            BackendTarget defaultTarget = BackendTarget.from(IngressParserSupport.extractServiceBackend(webSocketBackend));

            if (Objects.isNull(rules) || CollectionUtils.isEmpty(rules)) {
                if (Objects.nonNull(defaultTarget)) {
                    IngressConfiguration defaultRouteConfig = getDefaultRouteConfig(
                            ingress.getMetadata().getAnnotations(), defaultTarget);
                    res.setGlobalDefaultBackend(Pair.of(Pair.of(namespace + "/" + ingress.getMetadata().getName(), defaultTarget.serviceName()),
                            defaultRouteConfig));
                }
            } else {
                List<IngressConfiguration> routeList = new ArrayList<>(rules.size());
                for (V1IngressRule ingressRule : rules) {
                    routeList.addAll(parseIngressRule(ingressRule, defaultTarget, ingress.getMetadata().getAnnotations()));
                }
                res.setRouteConfigList(routeList);
            }

            // Parse tls
            if (Objects.nonNull(tlsList) && CollectionUtils.isNotEmpty(tlsList)) {
                List<SslCrtAndKeyStream> sslList = new ArrayList<>();
                for (V1IngressTLS tls : tlsList) {
                    String secretName = tls.getSecretName();
                    List<String> hosts = tls.getHosts();
                    if (Objects.nonNull(secretName) && CollectionUtils.isNotEmpty(hosts)) {
                        try {
                            V1Secret secret = coreV1Api.readNamespacedSecret(secretName, namespace, "ture");
                            if (Objects.nonNull(secret.getData())) {
                                InputStream keyCertChainInputStream = new ByteArrayInputStream(secret.getData().get("tls.crt"));
                                InputStream keyInputStream = new ByteArrayInputStream(secret.getData().get("tls.key"));
                                hosts.forEach(host ->
                                        sslList.add(new SslCrtAndKeyStream(host, keyCertChainInputStream, keyInputStream))
                                );
                            }
                        } catch (ApiException e) {
                            LOG.error("parse tls failed ", e);
                        }
                    }
                }
                res.setTlsConfigList(sslList);
            }
        }
        return res;
    }

    private List<IngressConfiguration> parseIngressRule(final V1IngressRule ingressRule,
                                                        final BackendTarget defaultTarget,
                                                        final Map<String, String> annotations) {
        List<IngressConfiguration> res = new ArrayList<>();
        ConditionData hostCondition = IngressParserSupport.buildHostCondition(ingressRule.getHost());
        if (Objects.isNull(ingressRule.getHttp()) || Objects.isNull(ingressRule.getHttp().getPaths())) {
            return res;
        }
        for (V1HTTPIngressPath path : ingressRule.getHttp().getPaths()) {
            IngressConfiguration config = parseIngressPath(path, hostCondition, defaultTarget, annotations);
            if (Objects.nonNull(config)) {
                res.add(config);
            }
        }
        return res;
    }

    private IngressConfiguration parseIngressPath(final V1HTTPIngressPath path,
                                                  final ConditionData hostCondition,
                                                  final BackendTarget defaultTarget,
                                                  final Map<String, String> annotations) {
        String pathPath = path.getPath();
        if (Objects.isNull(pathPath)) {
            return null;
        }
        List<ConditionData> conditionList = IngressParserSupport.buildPathConditions(hostCondition, pathPath, path.getPathType(), LOG);
        SelectorData selectorData = SelectorData.builder()
                .pluginId(String.valueOf(PluginEnum.WEB_SOCKET.getCode()))
                .pluginName(PluginEnum.WEB_SOCKET.getName())
                .name(pathPath)
                .matchMode(MatchModeEnum.AND.getCode())
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .enabled(true)
                .logged(false)
                .continued(true)
                .handle(IngressParserSupport.EMPTY_HANDLE)
                .conditionList(conditionList).build();
        RuleData ruleData = buildWebSocketRuleData(pathPath, conditionList, annotations);
        return IngressParserSupport.buildIngressConfiguration(selectorData, ruleData, path.getBackend(), defaultTarget);
    }

    private RuleData buildWebSocketRuleData(final String pathPath,
                                            final List<ConditionData> conditionList,
                                            final Map<String, String> annotations) {
        WebSocketRuleHandle webSocketRuleHandle = new WebSocketRuleHandle();
        if (Objects.nonNull(annotations)) {
            webSocketRuleHandle.setLoadBalance(annotations.getOrDefault(IngressConstants.LOADBALANCER_ANNOTATION_KEY, LoadBalanceEnum.RANDOM.getName()));
            webSocketRuleHandle.setRetry(Integer.parseInt(annotations.getOrDefault(IngressConstants.RETRY_ANNOTATION_KEY, "0")));
            webSocketRuleHandle.setTimeout(Long.parseLong(annotations.getOrDefault(IngressConstants.TIMEOUT_ANNOTATION_KEY, "3000")));
        }
        return RuleData.builder()
                .name(pathPath)
                .pluginName(PluginEnum.WEB_SOCKET.getName())
                .matchMode(MatchModeEnum.AND.getCode())
                .conditionDataList(conditionList)
                .handle(GsonUtils.getInstance().toJson(webSocketRuleHandle))
                .logged(false)
                .enabled(true).build();
    }

    private IngressConfiguration getDefaultRouteConfig(final Map<String, String> annotations,
                                                       final BackendTarget defaultTarget) {
        final ConditionData conditionData = new ConditionData();
        conditionData.setParamName("default");
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.PATH_PATTERN.getAlias());
        conditionData.setParamValue("/**");

        final SelectorData selectorData = SelectorData.builder()
                .name("default-selector")
                .sort(Integer.MAX_VALUE)
                .conditionList(Collections.singletonList(conditionData))
                .handle(IngressParserSupport.EMPTY_HANDLE)
                .enabled(true)
                .id(IngressConstants.ID)
                .pluginName(PluginEnum.WEB_SOCKET.getName())
                .pluginId(String.valueOf(PluginEnum.WEB_SOCKET.getCode()))
                .logged(false)
                .continued(true)
                .matchMode(MatchModeEnum.AND.getCode())
                .type(SelectorTypeEnum.FULL_FLOW.getCode()).build();

        WebSocketRuleHandle webSocketRuleHandle = new WebSocketRuleHandle();
        if (Objects.nonNull(annotations)) {
            webSocketRuleHandle.setLoadBalance(annotations.getOrDefault(IngressConstants.LOADBALANCER_ANNOTATION_KEY, LoadBalanceEnum.RANDOM.getName()));
            webSocketRuleHandle.setRetry(Integer.parseInt(annotations.getOrDefault(IngressConstants.RETRY_ANNOTATION_KEY, "0")));
            webSocketRuleHandle.setTimeout(Long.parseLong(annotations.getOrDefault(IngressConstants.TIMEOUT_ANNOTATION_KEY, "3000")));
        }
        final RuleData ruleData = RuleData.builder()
                .selectorId(IngressConstants.ID)
                .pluginName(PluginEnum.WEB_SOCKET.getName())
                .name("default-rule")
                .matchMode(MatchModeEnum.AND.getCode())
                .conditionDataList(Collections.singletonList(conditionData))
                .handle(GsonUtils.getInstance().toJson(webSocketRuleHandle))
                .logged(false)
                .enabled(true)
                .sort(Integer.MAX_VALUE).build();

        return IngressParserSupport.buildDefaultIngressConfiguration(selectorData, ruleData, defaultTarget);
    }
}

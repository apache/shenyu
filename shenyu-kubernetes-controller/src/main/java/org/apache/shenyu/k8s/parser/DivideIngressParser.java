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

import io.kubernetes.client.informer.cache.Lister;
import io.kubernetes.client.openapi.ApiException;
import io.kubernetes.client.openapi.apis.CoreV1Api;
import io.kubernetes.client.openapi.models.V1EndpointAddress;
import io.kubernetes.client.openapi.models.V1EndpointSubset;
import io.kubernetes.client.openapi.models.V1Endpoints;
import io.kubernetes.client.openapi.models.V1HTTPIngressPath;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1IngressBackend;
import io.kubernetes.client.openapi.models.V1IngressRule;
import io.kubernetes.client.openapi.models.V1IngressServiceBackend;
import io.kubernetes.client.openapi.models.V1IngressTLS;
import io.kubernetes.client.openapi.models.V1Secret;
import io.kubernetes.client.openapi.models.V1Service;
import io.kubernetes.client.openapi.models.V1ServiceBackendPort;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.lang3.tuple.Pair;
import org.apache.shenyu.common.config.ssl.SslCrtAndKeyStream;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.impl.DivideRuleHandle;
import org.apache.shenyu.common.dto.convert.selector.DivideUpstream;
import org.apache.shenyu.common.enums.LoadBalanceEnum;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.k8s.common.IngressBackendPort;
import org.apache.shenyu.k8s.common.IngressConfiguration;
import org.apache.shenyu.k8s.common.IngressConstants;
import org.apache.shenyu.k8s.common.IngressUtils;
import org.apache.shenyu.k8s.common.ShenyuMemoryConfig;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.ByteArrayInputStream;
import java.io.InputStream;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;

/**
 * Parser of Ingress Divide Annotations.
 */
public class DivideIngressParser implements K8sResourceParser<V1Ingress> {

    private static final Logger LOG = LoggerFactory.getLogger(DivideIngressParser.class);

    private final Lister<V1Service> serviceLister;

    private final Lister<V1Endpoints> endpointsLister;

    /**
     * IngressParser Constructor.
     *
     * @param serviceLister serviceLister
     * @param endpointsLister endpointsLister
     */
    public DivideIngressParser(final Lister<V1Service> serviceLister, final Lister<V1Endpoints> endpointsLister) {
        this.serviceLister = serviceLister;
        this.endpointsLister = endpointsLister;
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
            // Parse the default backend
            V1IngressBackend defaultBackend = ingress.getSpec().getDefaultBackend();
            List<V1IngressRule> rules = ingress.getSpec().getRules();
            List<V1IngressTLS> tlsList = ingress.getSpec().getTls();

            String namespace = Objects.requireNonNull(ingress.getMetadata()).getNamespace();
            List<DivideUpstream> defaultUpstreamList = parseDefaultService(defaultBackend, namespace, ingress.getMetadata().getAnnotations());
            V1IngressServiceBackend defaultServiceBackend = extractServiceBackend(defaultBackend);

            if (Objects.isNull(rules) || CollectionUtils.isEmpty(rules)) {
                // if rules is null, defaultBackend become global default
                if (Objects.nonNull(defaultServiceBackend)) {
                    IngressConfiguration defaultRouteConfig = getDefaultRouteConfig(
                            defaultUpstreamList, ingress.getMetadata().getAnnotations(), defaultServiceBackend);
                    res.setGlobalDefaultBackend(Pair.of(Pair.of(namespace + "/" + ingress.getMetadata().getName(), defaultServiceBackend.getName()),
                            defaultRouteConfig));
                }
            } else {
                // if rules is not null, defaultBackend is default in this ingress
                DefaultBackend defaultTarget = new DefaultBackend(defaultUpstreamList, defaultServiceBackend);
                List<IngressConfiguration> routeList = new ArrayList<>(rules.size());
                for (V1IngressRule ingressRule : rules) {
                    List<IngressConfiguration> routes = parseIngressRule(ingressRule, defaultTarget,
                            Objects.requireNonNull(ingress.getMetadata()).getNamespace(), ingress.getMetadata().getAnnotations());
                    routeList.addAll(routes);
                }
                res.setRouteConfigList(routeList);
            }

            // Parse tls
            if (Objects.nonNull(tlsList) && CollectionUtils.isNotEmpty(tlsList)) {
                List<SslCrtAndKeyStream> sslList = new ArrayList<>();
                for (V1IngressTLS tls : tlsList) {
                    if (Objects.nonNull(tls.getSecretName()) && Objects.nonNull(tls.getHosts()) && CollectionUtils.isNotEmpty(tls.getHosts())) {
                        try {
                            V1Secret secret = coreV1Api.readNamespacedSecret(tls.getSecretName(), namespace, "ture");
                            if (Objects.nonNull(secret.getData())) {
                                InputStream keyCertChainInputStream = new ByteArrayInputStream(secret.getData().get("tls.crt"));
                                InputStream keyInputStream = new ByteArrayInputStream(secret.getData().get("tls.key"));
                                tls.getHosts().forEach(host ->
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

    private List<DivideUpstream> parseDefaultService(final V1IngressBackend defaultBackend, final String namespace,
                                                     final Map<String, String> annotations) {
        List<DivideUpstream> defaultUpstreamList = new ArrayList<>();
        if (Objects.nonNull(defaultBackend) && Objects.nonNull(defaultBackend.getService())) {
            String serviceName = defaultBackend.getService().getName();
            // shenyu routes directly to the container
            V1Endpoints v1Endpoints = endpointsLister.namespace(namespace).get(serviceName);
            if (Objects.isNull(v1Endpoints)) {
                LOG.info("Endpoints {} not found for divide default backend", serviceName);
                return defaultUpstreamList;
            }
            List<V1EndpointSubset> subsets = v1Endpoints.getSubsets();
            if (Objects.isNull(subsets) || CollectionUtils.isEmpty(subsets)) {
                LOG.info("Endpoints {} do not have subsets", serviceName);
            } else {
                for (V1EndpointSubset subset : subsets) {
                    List<V1EndpointAddress> addresses = subset.getAddresses();
                    if (Objects.isNull(addresses) || CollectionUtils.isEmpty(addresses)) {
                        continue;
                    }
                    for (int i = 0; i < addresses.size(); i++) {
                        V1EndpointAddress address = addresses.get(i);
                        String upstreamIp = address.getIp();
                        String defaultPort = parsePort(defaultBackend.getService());
                        if (Objects.nonNull(defaultPort)) {
                            DivideUpstream upstream = new DivideUpstream();
                            upstream.setUpstreamUrl(upstreamIp + ":" + defaultPort);
                            upstream.setWeight(100);
                            upstream.setProtocol(IngressUtils.getUpstreamProtocol(annotations, i, "http://"));
                            upstream.setWarmup(0);
                            upstream.setStatus(true);
                            upstream.setUpstreamHost("");
                            defaultUpstreamList.add(upstream);
                        }
                    }
                }
            }
        }
        return defaultUpstreamList;
    }

    private List<IngressConfiguration> parseIngressRule(final V1IngressRule ingressRule,
                                                        final DefaultBackend defaultBackend,
                                                        final String namespace,
                                                        final Map<String, String> annotations) {
        List<IngressConfiguration> res = new ArrayList<>();
        ConditionData hostCondition = buildHostCondition(ingressRule.getHost());
        if (Objects.isNull(ingressRule.getHttp()) || Objects.isNull(ingressRule.getHttp().getPaths())) {
            return res;
        }
        for (V1HTTPIngressPath path : ingressRule.getHttp().getPaths()) {
            IngressConfiguration config = parseIngressPath(path, hostCondition, defaultBackend, namespace, annotations);
            if (Objects.nonNull(config)) {
                res.add(config);
            }
        }
        return res;
    }

    private ConditionData buildHostCondition(final String host) {
        if (Objects.isNull(host)) {
            return null;
        }
        ConditionData hostCondition = new ConditionData();
        hostCondition.setParamType(ParamTypeEnum.DOMAIN.getName());
        hostCondition.setOperator(OperatorEnum.EQ.getAlias());
        hostCondition.setParamValue(host);
        return hostCondition;
    }

    private IngressConfiguration parseIngressPath(final V1HTTPIngressPath path,
                                                  final ConditionData hostCondition,
                                                  final DefaultBackend defaultBackend,
                                                  final String namespace,
                                                  final Map<String, String> annotations) {
        String pathPath = path.getPath();
        if (Objects.isNull(pathPath)) {
            return null;
        }
        List<ConditionData> conditionList = buildPathConditions(hostCondition, pathPath, path.getPathType());
        SelectorData selectorData = SelectorData.builder()
                .pluginId(String.valueOf(PluginEnum.DIVIDE.getCode()))
                .pluginName(PluginEnum.DIVIDE.getName())
                .name(pathPath)
                .matchMode(MatchModeEnum.AND.getCode())
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .enabled(true)
                .logged(false)
                .continued(true)
                .conditionList(conditionList).build();
        List<DivideUpstream> upstreamList = parseUpstream(path.getBackend(), namespace, annotations);
        V1IngressServiceBackend owningBackend;
        if (upstreamList.isEmpty() && !defaultBackend.upstreams().isEmpty()) {
            upstreamList = defaultBackend.upstreams();
            owningBackend = defaultBackend.serviceBackend();
        } else {
            owningBackend = resolveOwningBackend(path.getBackend(), defaultBackend.serviceBackend());
        }
        selectorData.setHandle(GsonUtils.getInstance().toJson(upstreamList));
        RuleData ruleData = buildDivideRuleData(pathPath, conditionList, annotations);
        return buildIngressConfiguration(selectorData, ruleData, owningBackend);
    }

    private List<ConditionData> buildPathConditions(final ConditionData hostCondition,
                                                    final String pathPath,
                                                    final String pathType) {
        OperatorEnum operator;
        if ("ImplementationSpecific".equals(pathType)) {
            operator = OperatorEnum.MATCH;
        } else if ("Prefix".equals(pathType)) {
            operator = OperatorEnum.STARTS_WITH;
        } else if ("Exact".equals(pathType)) {
            operator = OperatorEnum.EQ;
        } else {
            LOG.info("Invalid path type, set it with match operator");
            operator = OperatorEnum.MATCH;
        }
        ConditionData pathCondition = new ConditionData();
        pathCondition.setOperator(operator.getAlias());
        pathCondition.setParamType(ParamTypeEnum.URI.getName());
        pathCondition.setParamValue(pathPath);
        List<ConditionData> conditionList = new ArrayList<>(2);
        if (Objects.nonNull(hostCondition)) {
            conditionList.add(hostCondition);
        }
        conditionList.add(pathCondition);
        return conditionList;
    }

    private RuleData buildDivideRuleData(final String pathPath,
                                         final List<ConditionData> conditionList,
                                         final Map<String, String> annotations) {
        DivideRuleHandle divideRuleHandle = new DivideRuleHandle();
        if (Objects.nonNull(annotations)) {
            divideRuleHandle.setLoadBalance(annotations.getOrDefault(IngressConstants.LOADBALANCER_ANNOTATION_KEY, LoadBalanceEnum.RANDOM.getName()));
            divideRuleHandle.setRetry(Integer.parseInt(annotations.getOrDefault(IngressConstants.RETRY_ANNOTATION_KEY, "3")));
            divideRuleHandle.setTimeout(Long.parseLong(annotations.getOrDefault(IngressConstants.TIMEOUT_ANNOTATION_KEY, "3000")));
            divideRuleHandle.setHeaderMaxSize(Long.parseLong(annotations.getOrDefault(IngressConstants.HEADER_MAX_SIZE_ANNOTATION_KEY, "10240")));
            divideRuleHandle.setRequestMaxSize(Long.parseLong(annotations.getOrDefault(IngressConstants.REQUEST_MAX_SIZE_ANNOTATION_KEY, "102400")));
        }
        return RuleData.builder()
                .name(pathPath)
                .pluginName(PluginEnum.DIVIDE.getName())
                .matchMode(MatchModeEnum.AND.getCode())
                .conditionDataList(conditionList)
                .handle(GsonUtils.getInstance().toJson(divideRuleHandle))
                .logged(false)
                .enabled(true).build();
    }

    private V1IngressServiceBackend extractServiceBackend(final V1IngressBackend backend) {
        if (Objects.isNull(backend) || Objects.isNull(backend.getService()) || Objects.isNull(backend.getService().getName())) {
            return null;
        }
        return backend.getService();
    }

    private V1IngressServiceBackend resolveOwningBackend(final V1IngressBackend pathBackend,
                                                         final V1IngressServiceBackend defaultServiceBackend) {
        V1IngressServiceBackend pathService = extractServiceBackend(pathBackend);
        return Objects.nonNull(pathService) ? pathService : defaultServiceBackend;
    }

    private IngressConfiguration buildIngressConfiguration(final SelectorData selectorData,
                                                           final RuleData ruleData,
                                                           final V1IngressServiceBackend owningBackend) {
        String serviceName = Objects.nonNull(owningBackend) ? owningBackend.getName() : null;
        IngressBackendPort port = Objects.nonNull(owningBackend) ? IngressBackendPort.from(owningBackend.getPort()) : null;
        return new IngressConfiguration(selectorData, Arrays.asList(ruleData), null, serviceName, port);
    }

    private String parsePort(final V1IngressServiceBackend service) {
        V1ServiceBackendPort servicePort = service.getPort();
        if (Objects.nonNull(servicePort)) {
            Integer portNumber = servicePort.getNumber();
            if (Objects.nonNull(portNumber) && portNumber > 0) {
                return String.valueOf(portNumber);
            } else {
                String servicePortName = servicePort.getName();
                if (Objects.nonNull(servicePortName)) {
                    String trim = servicePortName.trim();
                    if (StringUtils.isNoneBlank(trim)) {
                        return trim;
                    }
                }
            }
        }
        return null;
    }

    private List<DivideUpstream> parseUpstream(final V1IngressBackend backend, final String namespace, final Map<String, String> annotations) {
        List<DivideUpstream> upstreamList = new ArrayList<>();
        if (Objects.nonNull(backend) && Objects.nonNull(backend.getService()) && Objects.nonNull(backend.getService().getName())) {
            String serviceName = backend.getService().getName();
            // shenyu routes directly to the container
            V1Endpoints v1Endpoints = endpointsLister.namespace(namespace).get(serviceName);
            if (Objects.isNull(v1Endpoints)) {
                LOG.info("Endpoints {} not found for divide upstream", serviceName);
                return upstreamList;
            }
            List<V1EndpointSubset> subsets = v1Endpoints.getSubsets();
            if (Objects.isNull(subsets) || CollectionUtils.isEmpty(subsets)) {
                LOG.info("Endpoints {} do not have subsets", serviceName);
            } else {
                for (V1EndpointSubset subset : subsets) {
                    List<V1EndpointAddress> addresses = subset.getAddresses();
                    if (Objects.isNull(addresses) || addresses.isEmpty()) {
                        continue;
                    }
                    for (int i = 0; i < addresses.size(); i++) {
                        V1EndpointAddress address = addresses.get(i);
                        String upstreamIp = address.getIp();
                        String defaultPort = parsePort(backend.getService());
                        if (Objects.nonNull(defaultPort)) {
                            DivideUpstream upstream = new DivideUpstream();
                            upstream.setUpstreamUrl(upstreamIp + ":" + defaultPort);
                            upstream.setWeight(100);
                            upstream.setProtocol(IngressUtils.getUpstreamProtocol(annotations, i, "http://"));
                            upstream.setWarmup(0);
                            upstream.setStatus(true);
                            upstream.setUpstreamHost("");
                            upstreamList.add(upstream);
                        }
                    }
                }
            }
        }
        return upstreamList;
    }

    private IngressConfiguration getDefaultRouteConfig(final List<DivideUpstream> divideUpstream,
                                                       final Map<String, String> annotations,
                                                       final V1IngressServiceBackend defaultServiceBackend) {
        final ConditionData conditionData = new ConditionData();
        conditionData.setParamName("default");
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.PATH_PATTERN.getAlias());
        conditionData.setParamValue("/**");

        final SelectorData selectorData = SelectorData.builder()
                .name("default-selector")
                .sort(Integer.MAX_VALUE)
                .conditionList(Collections.singletonList(conditionData))
                .handle(GsonUtils.getInstance().toJson(divideUpstream))
                .enabled(true)
                .id(IngressConstants.ID)
                .pluginName(PluginEnum.DIVIDE.getName())
                .pluginId(String.valueOf(PluginEnum.DIVIDE.getCode()))
                .logged(false)
                .continued(true)
                .matchMode(MatchModeEnum.AND.getCode())
                .type(SelectorTypeEnum.FULL_FLOW.getCode()).build();

        DivideRuleHandle divideRuleHandle = new DivideRuleHandle();
        if (Objects.nonNull(annotations)) {
            divideRuleHandle.setLoadBalance(annotations.getOrDefault(IngressConstants.LOADBALANCER_ANNOTATION_KEY, LoadBalanceEnum.RANDOM.getName()));
            divideRuleHandle.setRetry(Integer.parseInt(annotations.getOrDefault(IngressConstants.RETRY_ANNOTATION_KEY, "3")));
            divideRuleHandle.setTimeout(Long.parseLong(annotations.getOrDefault(IngressConstants.TIMEOUT_ANNOTATION_KEY, "3000")));
            divideRuleHandle.setHeaderMaxSize(Long.parseLong(annotations.getOrDefault(IngressConstants.HEADER_MAX_SIZE_ANNOTATION_KEY, "10240")));
            divideRuleHandle.setRequestMaxSize(Long.parseLong(annotations.getOrDefault(IngressConstants.REQUEST_MAX_SIZE_ANNOTATION_KEY, "102400")));
        }
        final RuleData ruleData = RuleData.builder()
                .selectorId(IngressConstants.ID)
                .pluginName(PluginEnum.DIVIDE.getName())
                .name("default-rule")
                .matchMode(MatchModeEnum.AND.getCode())
                .conditionDataList(Collections.singletonList(conditionData))
                .handle(GsonUtils.getInstance().toJson(divideRuleHandle))
                .logged(false)
                .enabled(true)
                .sort(Integer.MAX_VALUE).build();

        return buildIngressConfiguration(selectorData, ruleData, defaultServiceBackend);
    }

    private record DefaultBackend(List<DivideUpstream> upstreams, V1IngressServiceBackend serviceBackend) {
    }
}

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

import io.kubernetes.client.informer.cache.Lister;
import io.kubernetes.client.openapi.models.CoreV1EndpointPort;
import io.kubernetes.client.openapi.models.V1EndpointAddress;
import io.kubernetes.client.openapi.models.V1EndpointSubset;
import io.kubernetes.client.openapi.models.V1Endpoints;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1Service;
import io.kubernetes.client.openapi.models.V1ServiceBackendPort;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.tuple.Pair;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.selector.DivideUpstream;
import org.apache.shenyu.common.dto.convert.selector.WebSocketUpstream;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.k8s.cache.IngressSelectorCache;
import org.apache.shenyu.k8s.common.IngressBackendPort;
import org.apache.shenyu.k8s.common.IngressUtils;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.slf4j.Logger;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;

/**
 * Shared helpers for refreshing Divide and WebSocket Ingress selectors from Kubernetes Endpoints.
 */
final class IngressUpstreamSupport {

    private static final int DEFAULT_WEIGHT = 100;

    private static final int DEFAULT_WARMUP = 0;

    private IngressUpstreamSupport() {
    }

    static void refreshIngressSelectors(final RefreshContext context,
                                        final List<SelectorData> totalSelectors) {
        List<String> selectorIdList = IngressSelectorCache.getInstance().getByService(
                context.namespace(), context.ingressName(), context.pluginName(), context.updatedServiceName());
        if (CollectionUtils.isEmpty(selectorIdList)) {
            return;
        }
        for (SelectorData selectorData : totalSelectors) {
            if (!selectorIdList.contains(selectorData.getId())) {
                continue;
            }
            refreshSingleSelector(context, selectorData);
        }
    }

    private static void refreshSingleSelector(final RefreshContext context,
                                              final SelectorData selectorData) {
        IngressSelectorCache.SelectorBackend backend = IngressSelectorCache.getInstance().getBackend(
                context.namespace(), context.ingressName(), context.pluginName(), selectorData.getId());
        if (Objects.isNull(backend)) {
            return;
        }
        boolean isPrimaryUpdate = backend.isPrimaryService(context.updatedServiceName());
        List<Pair<V1EndpointAddress, String>> primaryAddresses = resolveAddresses(
                context, backend.serviceName(), backend.port(), isPrimaryUpdate);
        if (!primaryAddresses.isEmpty()) {
            if (!isPrimaryUpdate) {
                // Primary Service already has healthy endpoints; ignore fallback Service events.
                return;
            }
            saveHandle(context, selectorData, primaryAddresses, backend.serviceName());
            return;
        }
        if (Objects.isNull(backend.fallbackServiceName())) {
            context.log().info("Cannot find endpoint addresses of the backend port {} for ingress {}/{}",
                    backend.port(), context.namespace(), context.ingressName());
            return;
        }
        boolean isFallbackUpdate = Objects.equals(context.updatedServiceName(), backend.fallbackServiceName());
        List<Pair<V1EndpointAddress, String>> fallbackAddresses = resolveAddresses(
                context, backend.fallbackServiceName(), backend.fallbackPort(), isFallbackUpdate);
        if (fallbackAddresses.isEmpty()) {
            context.log().info("Cannot find endpoint addresses of the backend port {} or fallback {} for ingress {}/{}",
                    backend.port(), backend.fallbackServiceName(), context.namespace(), context.ingressName());
            return;
        }
        saveHandle(context, selectorData, fallbackAddresses, backend.fallbackServiceName());
    }

    private static List<Pair<V1EndpointAddress, String>> resolveAddresses(final RefreshContext context,
                                                                          final String serviceName,
                                                                          final IngressBackendPort rawPort,
                                                                          final boolean matchesUpdatedService) {
        if (Objects.isNull(serviceName)) {
            return Collections.emptyList();
        }
        V1Endpoints endpoints = matchesUpdatedService
                ? context.updatedEndpoints()
                : lookupEndpoints(context.endpointsLister(), context.namespace(), serviceName);
        if (Objects.isNull(endpoints)) {
            return Collections.emptyList();
        }
        IngressBackendPort effectivePort = resolveEffectivePort(context.serviceLister(), context.namespace(), serviceName, rawPort);
        return endpointAddresses(endpoints, effectivePort);
    }

    private static IngressBackendPort resolveEffectivePort(final Lister<V1Service> serviceLister,
                                                           final String namespace,
                                                           final String serviceName,
                                                           final IngressBackendPort rawPort) {
        if (Objects.isNull(serviceLister) || Objects.isNull(rawPort)) {
            return rawPort;
        }
        V1Service service = serviceLister.namespace(namespace).get(serviceName);
        if (Objects.isNull(service)) {
            return rawPort;
        }
        V1ServiceBackendPort serviceBackendPort = new V1ServiceBackendPort()
                .name(rawPort.getName())
                .number(rawPort.getNumber());
        return IngressBackendPort.resolve(serviceBackendPort, service);
    }

    private static V1Endpoints lookupEndpoints(final Lister<V1Endpoints> endpointsLister,
                                               final String namespace,
                                               final String serviceName) {
        return Objects.nonNull(endpointsLister) ? endpointsLister.namespace(namespace).get(serviceName) : null;
    }

    private static void saveHandle(final RefreshContext context,
                                   final SelectorData selectorData,
                                   final List<Pair<V1EndpointAddress, String>> addresses,
                                   final String sourceService) {
        String handle = buildUpstreamHandle(addresses, context.pluginName(), context.ingress());
        context.repository().saveOrUpdateSelectorData(copySelectorWithHandle(selectorData, handle));
        context.log().info("Updated upstream handle for selector {} of plugin {} from endpoints {}/{}",
                selectorData.getId(), context.pluginName(), context.namespace(), sourceService);
    }

    static SelectorData copySelectorWithHandle(final SelectorData selectorData, final String handle) {
        return SelectorData.builder()
                .id(selectorData.getId())
                .pluginId(selectorData.getPluginId())
                .pluginName(selectorData.getPluginName())
                .name(selectorData.getName())
                .matchMode(selectorData.getMatchMode())
                .type(selectorData.getType())
                .sort(selectorData.getSort())
                .enabled(selectorData.getEnabled())
                .logged(selectorData.getLogged())
                .continued(selectorData.getContinued())
                .handle(handle)
                .conditionList(selectorData.getConditionList())
                .matchRestful(selectorData.getMatchRestful()).build();
    }

    static String buildUpstreamHandle(final List<Pair<V1EndpointAddress, String>> addresses,
                                      final String pluginName,
                                      final V1Ingress ingress) {
        if (CollectionUtils.isEmpty(addresses)) {
            return null;
        }
        if (PluginEnum.WEB_SOCKET.getName().equals(pluginName)) {
            List<WebSocketUpstream> res = new ArrayList<>();
            addresses.forEach(pair -> res.add(WebSocketUpstream.builder()
                    .upstreamUrl(pair.getLeft().getIp() + ":" + pair.getRight())
                    .weight(DEFAULT_WEIGHT)
                    .protocol("ws://")
                    .warmup(DEFAULT_WARMUP)
                    .status(true)
                    .host("")
                    .build()));
            return GsonUtils.getInstance().toJson(res);
        }
        Map<String, String> annotations = Objects.isNull(ingress) || Objects.isNull(ingress.getMetadata())
                ? null : ingress.getMetadata().getAnnotations();
        List<DivideUpstream> res = new ArrayList<>();
        for (int i = 0; i < addresses.size(); i++) {
            Pair<V1EndpointAddress, String> pair = addresses.get(i);
            DivideUpstream upstream = new DivideUpstream();
            upstream.setUpstreamUrl(pair.getLeft().getIp() + ":" + pair.getRight());
            upstream.setWeight(DEFAULT_WEIGHT);
            upstream.setProtocol(IngressUtils.getUpstreamProtocol(annotations, i, "http://"));
            upstream.setWarmup(DEFAULT_WARMUP);
            upstream.setStatus(true);
            upstream.setUpstreamHost("");
            res.add(upstream);
        }
        return GsonUtils.getInstance().toJson(res);
    }

    static List<Pair<V1EndpointAddress, String>> endpointAddresses(final V1Endpoints v1Endpoints,
                                                                   final IngressBackendPort backendPort) {
        List<Pair<V1EndpointAddress, String>> res = new ArrayList<>();
        List<V1EndpointSubset> subsets = v1Endpoints.getSubsets();
        if (CollectionUtils.isEmpty(subsets)) {
            return res;
        }
        for (V1EndpointSubset subset : subsets) {
            List<CoreV1EndpointPort> ports = subset.getPorts();
            List<V1EndpointAddress> addresses = subset.getAddresses();
            if (CollectionUtils.isEmpty(ports) || CollectionUtils.isEmpty(addresses)) {
                continue;
            }
            CoreV1EndpointPort endpointPort = IngressBackendPort.selectEndpointPort(ports, backendPort);
            if (Objects.isNull(endpointPort)) {
                continue;
            }
            String port = endpointPort.getPort() > 0
                    ? String.valueOf(endpointPort.getPort())
                    : endpointPort.getName();
            if (Objects.isNull(port)) {
                continue;
            }
            for (V1EndpointAddress address : addresses) {
                if (Objects.nonNull(address.getIp())) {
                    res.add(Pair.of(address, port));
                }
            }
        }
        return res;
    }

    record RefreshContext(String namespace,
                          String ingressName,
                          String pluginName,
                          String updatedServiceName,
                          V1Endpoints updatedEndpoints,
                          V1Ingress ingress,
                          Lister<V1Endpoints> endpointsLister,
                          Lister<V1Service> serviceLister,
                          ShenyuCacheRepository repository,
                          Logger log) {
    }
}

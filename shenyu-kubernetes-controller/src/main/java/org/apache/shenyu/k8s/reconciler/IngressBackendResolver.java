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
import io.kubernetes.client.openapi.models.V1Service;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.k8s.cache.IngressSelectorCache;
import org.apache.shenyu.k8s.common.BackendTarget;
import org.apache.shenyu.k8s.common.IngressBackendPort;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Objects;

/**
 * Single backend address resolver shared by initial Ingress publication and incremental
 * Endpoints / Service refreshes.
 */
final class IngressBackendResolver {

    private static final Logger LOG = LoggerFactory.getLogger(IngressBackendResolver.class);

    private final Lister<V1Service> serviceLister;

    private final Lister<V1Endpoints> endpointsLister;

    IngressBackendResolver(final Lister<V1Service> serviceLister, final Lister<V1Endpoints> endpointsLister) {
        this.serviceLister = serviceLister;
        this.endpointsLister = endpointsLister;
    }

    /**
     * Resolve upstream {@code ip:port} addresses for the given binding. Uses primary addresses
     * when available, otherwise falls back to the optional fallback backend, otherwise returns empty.
     *
     * @param namespace namespace of the Ingress and backend Services
     * @param binding selector backend binding
     * @return resolved {@code ip:port} list, never null
     */
    List<String> resolve(final String namespace, final IngressSelectorCache.SelectorBinding binding) {
        if (Objects.isNull(binding)) {
            return Collections.emptyList();
        }
        List<String> primary = resolveTarget(namespace, binding.primary());
        if (!primary.isEmpty()) {
            return primary;
        }
        if (Objects.nonNull(binding.fallback())) {
            return resolveTarget(namespace, binding.fallback());
        }
        return Collections.emptyList();
    }

    private List<String> resolveTarget(final String namespace, final BackendTarget target) {
        if (Objects.isNull(target) || Objects.isNull(target.serviceName())) {
            return Collections.emptyList();
        }
        V1Service service = Objects.nonNull(serviceLister)
                ? serviceLister.namespace(namespace).get(target.serviceName()) : null;
        if (Objects.isNull(service)) {
            LOG.info("Service {}/{} is unavailable when resolving backend port {}", namespace, target.serviceName(), target.port());
            return Collections.emptyList();
        }
        V1Endpoints endpoints = Objects.nonNull(endpointsLister)
                ? endpointsLister.namespace(namespace).get(target.serviceName()) : null;
        if (Objects.isNull(endpoints) || CollectionUtils.isEmpty(endpoints.getSubsets())) {
            return Collections.emptyList();
        }
        List<String> addresses = new ArrayList<>();
        for (V1EndpointSubset subset : endpoints.getSubsets()) {
            appendSubsetAddresses(addresses, subset, target.port(), service);
        }
        return addresses;
    }

    private void appendSubsetAddresses(final List<String> target,
                                       final V1EndpointSubset subset,
                                       final IngressBackendPort declared,
                                       final V1Service service) {
        List<CoreV1EndpointPort> ports = subset.getPorts();
        List<V1EndpointAddress> addresses = subset.getAddresses();
        if (CollectionUtils.isEmpty(ports) || CollectionUtils.isEmpty(addresses)) {
            return;
        }
        CoreV1EndpointPort endpointPort = IngressBackendPort.selectEndpointPort(ports, declared, service);
        if (Objects.isNull(endpointPort) || Objects.isNull(endpointPort.getPort()) || endpointPort.getPort() <= 0) {
            return;
        }
        for (V1EndpointAddress address : addresses) {
            if (Objects.nonNull(address.getIp())) {
                target.add(address.getIp() + ":" + endpointPort.getPort());
            }
        }
    }
}

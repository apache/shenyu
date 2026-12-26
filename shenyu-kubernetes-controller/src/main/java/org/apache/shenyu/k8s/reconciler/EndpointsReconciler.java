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

import io.kubernetes.client.extended.controller.reconciler.Reconciler;
import io.kubernetes.client.extended.controller.reconciler.Request;
import io.kubernetes.client.extended.controller.reconciler.Result;
import io.kubernetes.client.informer.SharedIndexInformer;
import io.kubernetes.client.informer.cache.Lister;
import io.kubernetes.client.openapi.ApiClient;
import io.kubernetes.client.openapi.models.V1Endpoints;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1Service;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.k8s.cache.ServiceIngressCache;
import org.apache.shenyu.k8s.common.ServiceIngressRelation;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.Arrays;
import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;

/**
 * The Reconciler of Endpoints.
 */
public class EndpointsReconciler implements Reconciler {

    private static final Logger LOG = LoggerFactory.getLogger(EndpointsReconciler.class);

    private static final Set<String> ENDPOINT_UPSTREAM_PLUGINS = new HashSet<>(Arrays.asList(PluginEnum.DIVIDE.getName(), PluginEnum.WEB_SOCKET.getName()));

    private final Lister<V1Ingress> ingressLister;

    private final Lister<V1Endpoints> endpointsLister;

    private final Lister<V1Service> serviceLister;

    private final ShenyuCacheRepository shenyuCacheRepository;

    private final ApiClient apiClient;

    /**
     * EndpointsReconciler Constructor.
     *
     * @param ingressInformer       ingressInformer
     * @param endpointsInformer     endpointsInformer
     * @param shenyuCacheRepository shenyuCacheRepository
     * @param apiClient             apiClient
     */
    public EndpointsReconciler(final SharedIndexInformer<V1Ingress> ingressInformer,
                               final SharedIndexInformer<V1Endpoints> endpointsInformer,
                               final ShenyuCacheRepository shenyuCacheRepository,
                               final ApiClient apiClient) {
        this(ingressInformer, endpointsInformer, null, shenyuCacheRepository, apiClient);
    }

    /**
     * EndpointsReconciler Constructor with live {@link V1Service} lookup for targetPort resolution.
     *
     * @param ingressInformer       ingressInformer
     * @param endpointsInformer     endpointsInformer
     * @param serviceInformer       serviceInformer, may be null
     * @param shenyuCacheRepository shenyuCacheRepository
     * @param apiClient             apiClient
     */
    public EndpointsReconciler(final SharedIndexInformer<V1Ingress> ingressInformer,
                               final SharedIndexInformer<V1Endpoints> endpointsInformer,
                               final SharedIndexInformer<V1Service> serviceInformer,
                               final ShenyuCacheRepository shenyuCacheRepository,
                               final ApiClient apiClient) {
        this.ingressLister = new Lister<>(ingressInformer.getIndexer());
        this.endpointsLister = new Lister<>(endpointsInformer.getIndexer());
        this.serviceLister = Objects.nonNull(serviceInformer) ? new Lister<>(serviceInformer.getIndexer()) : null;
        this.shenyuCacheRepository = shenyuCacheRepository;
        this.apiClient = apiClient;
    }

    /**
     * Reconcile cycle.
     *
     * @param request request
     * @return reconcile result
     */
    @Override
    public Result reconcile(final Request request) {
        List<ServiceIngressRelation> ingressList = ServiceIngressCache.getInstance().getIngressName(request.getNamespace(), request.getName());
        if (CollectionUtils.isEmpty(ingressList)) {
            return new Result(false);
        }

        V1Endpoints v1Endpoints = endpointsLister.namespace(request.getNamespace()).get(request.getName());
        if (Objects.isNull(v1Endpoints)) {
            // The deletion event is not processed, because deleting all upstreams in the Selector has
            // the same effect as not deleting them, and they cannot be accessed
            LOG.info("Cannot find endpoints {}", request);
            return new Result(false);
        }

        updateSelectors(ingressList, v1Endpoints, request.getName(), PluginEnum.DIVIDE.getName());
        updateSelectors(ingressList, v1Endpoints, request.getName(), PluginEnum.WEB_SOCKET.getName());
        LOG.info("Update selector for endpoint {}", request);

        return new Result(false);
    }

    private void updateSelectors(final List<ServiceIngressRelation> ingressList,
                                 final V1Endpoints v1Endpoints,
                                 final String serviceName,
                                 final String pluginName) {
        if (!ENDPOINT_UPSTREAM_PLUGINS.contains(pluginName)) {
            return;
        }
        List<SelectorData> totalSelectors = shenyuCacheRepository.findSelectorDataList(pluginName);
        if (CollectionUtils.isEmpty(totalSelectors)) {
            return;
        }
        for (ServiceIngressRelation relation : ingressList) {
            updateIngressSelectors(relation, v1Endpoints, serviceName, pluginName, totalSelectors);
        }
    }

    private void updateIngressSelectors(final ServiceIngressRelation relation,
                                        final V1Endpoints v1Endpoints,
                                        final String serviceName,
                                        final String pluginName,
                                        final List<SelectorData> totalSelectors) {
        V1Ingress ingress = ingressLister.namespace(relation.getIngressNamespace()).get(relation.getIngressName());
        IngressUpstreamSupport.RefreshContext context = new IngressUpstreamSupport.RefreshContext(
                relation.getIngressNamespace(),
                relation.getIngressName(),
                pluginName,
                serviceName,
                v1Endpoints,
                ingress,
                endpointsLister,
                serviceLister,
                shenyuCacheRepository,
                LOG);
        IngressUpstreamSupport.refreshIngressSelectors(context, totalSelectors);
    }
}

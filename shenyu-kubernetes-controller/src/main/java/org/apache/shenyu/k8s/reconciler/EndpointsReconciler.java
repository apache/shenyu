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
import io.kubernetes.client.openapi.models.V1Endpoints;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1Service;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.k8s.cache.IngressCache;
import org.apache.shenyu.k8s.cache.ServiceIngressCache;
import org.apache.shenyu.k8s.common.ServiceIngressRelation;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.List;
import java.util.Objects;
import java.util.concurrent.locks.Lock;

/**
 * Reconciles Kubernetes Endpoints and Service events into bound Ingress selectors.
 */
public class EndpointsReconciler implements Reconciler {

    private static final Logger LOG = LoggerFactory.getLogger(EndpointsReconciler.class);

    private final IngressUpstreamPublisher publisher;

    /**
     * EndpointsReconciler constructor.
     *
     * @param endpointsInformer endpointsInformer
     * @param serviceInformer serviceInformer
     * @param shenyuCacheRepository shenyuCacheRepository
     */
    public EndpointsReconciler(final SharedIndexInformer<V1Endpoints> endpointsInformer,
                               final SharedIndexInformer<V1Service> serviceInformer,
                               final ShenyuCacheRepository shenyuCacheRepository) {
        Lister<V1Service> serviceLister = new Lister<>(serviceInformer.getIndexer());
        Lister<V1Endpoints> endpointsLister = new Lister<>(endpointsInformer.getIndexer());
        this.publisher = new IngressUpstreamPublisher(shenyuCacheRepository,
                new IngressBackendResolver(serviceLister, endpointsLister));
    }

    /**
     * Reconcile cycle for Endpoints and Service events.
     *
     * @param request Service request key (namespace/name)
     * @return reconcile result
     */
    @Override
    public Result reconcile(final Request request) {
        List<ServiceIngressRelation> ingressList = ServiceIngressCache.getInstance()
                .getIngressName(request.getNamespace(), request.getName());
        if (CollectionUtils.isEmpty(ingressList)) {
            return new Result(false);
        }
        String serviceName = request.getName();
        for (ServiceIngressRelation relation : ingressList) {
            refreshIngress(relation.getIngressNamespace(), relation.getIngressName(), serviceName);
        }
        LOG.info("Reconciled selectors for service {}", request);
        return new Result(false);
    }

    private void refreshIngress(final String ingressNamespace,
                                final String ingressName,
                                final String serviceName) {
        Lock lock = IngressLocks.get(ingressNamespace, ingressName);
        lock.lock();
        try {
            V1Ingress applied = IngressCache.getInstance().get(ingressNamespace, ingressName);
            if (Objects.isNull(applied)) {
                return;
            }
            publisher.refresh(applied, PluginEnum.DIVIDE.getName(), binding -> binding.references(serviceName));
            publisher.refresh(applied, PluginEnum.WEB_SOCKET.getName(), binding -> binding.references(serviceName));
        } finally {
            lock.unlock();
        }
    }
}

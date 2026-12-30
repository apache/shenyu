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

package org.apache.shenyu.admin.disruptor;

import org.apache.shenyu.admin.disruptor.executor.RegisterServerConsumerExecutor.RegisterServerExecutorFactory;
import org.apache.shenyu.admin.disruptor.subscriber.ApiDocExecutorSubscriber;
import org.apache.shenyu.admin.disruptor.subscriber.DiscoveryConfigRegisterExecutorSubscriber;
import org.apache.shenyu.admin.disruptor.subscriber.McpToolsRegisterExecutorSubscriber;
import org.apache.shenyu.admin.disruptor.subscriber.MetadataExecutorSubscriber;
import org.apache.shenyu.admin.disruptor.subscriber.URIRegisterExecutorSubscriber;
import org.apache.shenyu.admin.register.ShenyuClientServerRegisterPublisher;
import org.apache.shenyu.admin.service.DiscoveryService;
import org.apache.shenyu.admin.service.register.ClientRegisterProvisioner;
import org.apache.shenyu.admin.service.register.ShenyuClientRegisterService;
import org.apache.shenyu.disruptor.DisruptorProviderManage;
import org.apache.shenyu.disruptor.provider.DisruptorProvider;
import org.apache.shenyu.register.common.type.DataTypeParent;

import java.util.Collection;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;

/**
 * The type Disruptor publisher.
 */
public class RegisterClientServerDisruptorPublisher implements ShenyuClientServerRegisterPublisher {
    
    private static final RegisterClientServerDisruptorPublisher INSTANCE = new RegisterClientServerDisruptorPublisher();
    
    private volatile DisruptorProviderManage<Collection<DataTypeParent>> providerManage;

    private volatile DiscoveryConfigRegisterExecutorSubscriber discoveryConfigSubscriber;
    
    /**
     * Gets instance.
     *
     * @return the instance
     */
    public static RegisterClientServerDisruptorPublisher getInstance() {
        return INSTANCE;
    }
    
    /**
     * start.
     *
     * @param shenyuClientRegisterService the shenyu client register service
     * @param discoveryService the discovery service
     */
    public void start(final Map<String, ShenyuClientRegisterService> shenyuClientRegisterService, final DiscoveryService discoveryService) {
        start(shenyuClientRegisterService, discoveryService, Collections.emptyList());
    }

    /**
     * start.
     *
     * @param shenyuClientRegisterService the shenyu client register service
     * @param discoveryService the discovery service
     * @param clientRegisterProvisioners the client register provisioners invoked after registrations, may be empty
     */
    public synchronized void start(final Map<String, ShenyuClientRegisterService> shenyuClientRegisterService, final DiscoveryService discoveryService,
                                   final List<ClientRegisterProvisioner> clientRegisterProvisioners) {
        close();
        RegisterServerExecutorFactory factory = new RegisterServerExecutorFactory();
        factory.addSubscribers(new URIRegisterExecutorSubscriber(shenyuClientRegisterService));
        factory.addSubscribers(new MetadataExecutorSubscriber(shenyuClientRegisterService, clientRegisterProvisioners));
        factory.addSubscribers(new ApiDocExecutorSubscriber(shenyuClientRegisterService));
        DiscoveryConfigRegisterExecutorSubscriber subscriber = new DiscoveryConfigRegisterExecutorSubscriber(discoveryService);
        factory.addSubscribers(subscriber);
        factory.addSubscribers(new McpToolsRegisterExecutorSubscriber(shenyuClientRegisterService));
        DisruptorProviderManage<Collection<DataTypeParent>> manage = new DisruptorProviderManage<>(factory);
        try {
            manage.startup();
        } catch (RuntimeException ex) {
            subscriber.close();
            throw ex;
        }
        this.discoveryConfigSubscriber = subscriber;
        this.providerManage = manage;
    }
    
    @Override
    public void publish(final DataTypeParent data) {
        DisruptorProvider<Collection<DataTypeParent>> provider = activeProvider();
        if (Objects.nonNull(provider)) {
            provider.onData(Collections.singleton(data));
        }
    }
    
    @Override
    public void publish(final Collection<? extends DataTypeParent> dataList) {
        DisruptorProvider<Collection<DataTypeParent>> provider = activeProvider();
        if (Objects.nonNull(provider)) {
            provider.onData(dataList.stream().map(DataTypeParent.class::cast).collect(Collectors.toList()));
        }
    }
    
    @Override
    public synchronized void close() {
        DisruptorProviderManage<Collection<DataTypeParent>> currentProviderManage = providerManage;
        DiscoveryConfigRegisterExecutorSubscriber currentSubscriber = discoveryConfigSubscriber;
        try {
            RuntimeException firstFailure = closeProviderManage(currentProviderManage);
            firstFailure = closeSubscriber(currentSubscriber, firstFailure);
            if (Objects.nonNull(firstFailure)) {
                throw firstFailure;
            }
        } finally {
            providerManage = null;
            discoveryConfigSubscriber = null;
        }
    }

    private DisruptorProvider<Collection<DataTypeParent>> activeProvider() {
        DisruptorProviderManage<Collection<DataTypeParent>> currentProviderManage = providerManage;
        return Objects.isNull(currentProviderManage) ? null : currentProviderManage.getProvider();
    }

    private RuntimeException closeProviderManage(final DisruptorProviderManage<Collection<DataTypeParent>> currentProviderManage) {
        if (Objects.isNull(currentProviderManage)) {
            return null;
        }
        DisruptorProvider<Collection<DataTypeParent>> provider = currentProviderManage.getProvider();
        if (Objects.isNull(provider)) {
            return null;
        }
        try {
            provider.shutdown();
            return null;
        } catch (RuntimeException ex) {
            return ex;
        }
    }

    private RuntimeException closeSubscriber(final DiscoveryConfigRegisterExecutorSubscriber currentSubscriber,
                                             final RuntimeException firstFailure) {
        if (Objects.isNull(currentSubscriber)) {
            return firstFailure;
        }
        try {
            currentSubscriber.close();
            return firstFailure;
        } catch (RuntimeException ex) {
            if (Objects.isNull(firstFailure)) {
                return ex;
            }
            firstFailure.addSuppressed(ex);
            return firstFailure;
        }
    }
}

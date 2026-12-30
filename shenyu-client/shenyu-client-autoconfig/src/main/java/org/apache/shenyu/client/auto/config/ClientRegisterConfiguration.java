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

package org.apache.shenyu.client.auto.config;

import org.apache.shenyu.client.core.constant.ShenyuClientConstants;
import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.core.register.ClientApiRefreshedEventListener;
import org.apache.shenyu.client.core.register.ClientRegisterConfig;
import org.apache.shenyu.client.core.register.extractor.MultiClientApiBeansExtractorImpl;
import org.apache.shenyu.client.core.register.extractor.RpcApiBeansExtractor;
import org.apache.shenyu.client.core.register.matcher.ApiDocProcessorImpl;
import org.apache.shenyu.client.core.register.matcher.ApiRegisterProcessor;
import org.apache.shenyu.client.core.register.registrar.ApiDocRegistrarImpl;
import org.apache.shenyu.client.core.register.registrar.ApiRegistrar;
import org.apache.shenyu.client.core.register.registrar.MateDataApiRegistrarImpl;
import org.apache.shenyu.client.core.register.registrar.UriApiRegistrarImplImpl;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.boot.autoconfigure.condition.ConditionalOnMissingBean;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Condition;
import org.springframework.context.annotation.Conditional;
import org.springframework.context.annotation.ConditionContext;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.type.AnnotatedTypeMetadata;

import java.util.List;

@Configuration(proxyBeanMethods = false)
@ConditionalOnProperty(value = "shenyu.register.enabled", havingValue = "true", matchIfMissing = true)
public class ClientRegisterConfiguration {
    
    /**
     * Gets ContextApiRefreshedEventListener Bean.
     *
     * @param rpcApiBeansExtractors rpcApiBeansExtractors
     * @param apiRegistrars         apiRegistrars
     * @return contextApiRefreshedEventListener
     */
    @Bean
    public ClientApiRefreshedEventListener apiListener(final List<RpcApiBeansExtractor> rpcApiBeansExtractors,
                                                       final List<ApiRegistrar> apiRegistrars) {
        return new ClientApiRefreshedEventListener(apiRegistrars, new MultiClientApiBeansExtractorImpl(rpcApiBeansExtractors));
    }
    
    /**
     * mate date register.
     *
     * @param clientRegisterConfig optional primary or unique client configuration
     * @param protocolConfigurations configurations supplied by the starters
     * @param processor            processor
     * @return register
     */
    @Bean
    public MateDataApiRegistrarImpl mateDataApiRegistrarImpl(final ObjectProvider<ClientRegisterConfig> clientRegisterConfig, final List<ClientRegisterConfig> protocolConfigurations,
                                                             final List<ApiRegisterProcessor> processor) {
        final MateDataApiRegistrarImpl apiRegistrarImpl = new MateDataApiRegistrarImpl(clientRegisterConfig.getIfUnique(), protocolConfigurations);
        processor.forEach(apiRegistrarImpl::addApiProcessor);
        return apiRegistrarImpl;
    }

    /**
     * URI registrar for local instance membership.
     *
     * @param clientRegisterConfig optional primary or unique client registration configuration
     * @param protocolConfigurations available protocol configurations
     * @param processors registration processors
     * @return URI registrar
     */
    @Bean
    @Conditional(LocalDiscoveryCondition.class)
    public UriApiRegistrarImplImpl uriApiRegistrar(final ObjectProvider<ClientRegisterConfig> clientRegisterConfig, final List<ClientRegisterConfig> protocolConfigurations,
                                                   final List<ApiRegisterProcessor> processors) {
        UriApiRegistrarImplImpl registrar = new UriApiRegistrarImplImpl(clientRegisterConfig.getIfUnique(), protocolConfigurations);
        processors.forEach(registrar::addApiProcessor);
        return registrar;
    }

    /**
     * api doc register.
     *
     * @param clientRegisterConfig optional primary or unique client configuration
     * @param protocolConfigurations configurations supplied by the starters
     * @param processor            processor
     * @return register
     */
    @Bean
    public ApiDocRegistrarImpl apiDocRegistrarImpl(final ObjectProvider<ClientRegisterConfig> clientRegisterConfig, final List<ClientRegisterConfig> protocolConfigurations,
                                                   final List<ApiRegisterProcessor> processor) {
        final ApiDocRegistrarImpl apiRegistrarImpl = new ApiDocRegistrarImpl(clientRegisterConfig.getIfUnique(), protocolConfigurations);
        processor.forEach(apiRegistrarImpl::addApiProcessor);
        return apiRegistrarImpl;
    }

    
    /**
     * apiDocProcessor.
     *
     * @return apiDocProcessor
     */
    @Bean
    @ConditionalOnMissingBean
    public ApiDocProcessorImpl apiDocProcessor() {
        return new ApiDocProcessorImpl();
    }
    
    /**
     * Gets ShenyuClientRegisterEventPublisher Bean that is initialized .
     *
     * @param shenyuClientRegisterRepository shenyuClientRegisterRepository.
     * @return publisher
     */
    @Bean
    public ShenyuClientRegisterEventPublisher publisher(final ShenyuClientRegisterRepository shenyuClientRegisterRepository) {
        ShenyuClientRegisterEventPublisher publisher = ShenyuClientRegisterEventPublisher.getInstance();
        publisher.start(shenyuClientRegisterRepository);
        return publisher;
    }

    static final class LocalDiscoveryCondition implements Condition {

        @Override
        public boolean matches(final ConditionContext context, final AnnotatedTypeMetadata metadata) {
            return ShenyuClientConstants.DISCOVERY_LOCAL_MODE.equals(
                    context.getEnvironment().getProperty("shenyu.discovery.type", ShenyuClientConstants.DISCOVERY_LOCAL_MODE));
        }
    }
}

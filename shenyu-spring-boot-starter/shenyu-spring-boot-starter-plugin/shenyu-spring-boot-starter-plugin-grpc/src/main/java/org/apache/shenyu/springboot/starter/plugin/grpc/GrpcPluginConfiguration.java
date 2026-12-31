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

package org.apache.shenyu.springboot.starter.plugin.grpc;

import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.context.ShenyuContextDecorator;
import org.apache.shenyu.plugin.base.handler.DiscoveryUpstreamDataHandler;
import org.apache.shenyu.plugin.base.handler.MetaDataHandler;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.base.lifecycle.ResourceRetirementSource;
import org.apache.shenyu.plugin.grpc.GrpcPlugin;
import org.apache.shenyu.plugin.grpc.cache.GrpcRetirement;
import org.apache.shenyu.plugin.grpc.context.GrpcShenyuContextDecorator;
import org.apache.shenyu.plugin.grpc.handler.GrpcDiscoveryUpstreamDataHandler;
import org.apache.shenyu.plugin.grpc.handler.GrpcMetaDataHandler;
import org.apache.shenyu.plugin.grpc.handler.GrpcPluginDataHandler;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.ListableBeanFactory;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.env.Environment;

import java.util.Objects;

/**
 * The type grpc plugin configuration.
 */
@Configuration
@ConditionalOnProperty(value = {"shenyu.plugins.grpc.enabled"}, havingValue = "true", matchIfMissing = true)
public class GrpcPluginConfiguration {

    private static final Logger LOG = LoggerFactory.getLogger(GrpcPluginConfiguration.class);

    private final GrpcRetirement retirement;

    public GrpcPluginConfiguration() {
        retirement = null;
    }

    @Autowired
    public GrpcPluginConfiguration(final ListableBeanFactory factory, final Environment environment) {
        if (!"true".equalsIgnoreCase(environment.getProperty("shenyu.diagnostics.enabled"))) {
            retirement = null;
            return;
        }
        Class<ResourceRetirementSource.References> type = ResourceRetirementSource.References.class;
        String[] names = factory.getBeanNamesForType(type, true, false);
        if (names.length != 1) {
            LOG.warn("gRPC retirement diagnostics unavailable: expected one local References bean, found {}", names.length);
            retirement = null;
            return;
        }
        retirement = new GrpcRetirement(factory.getBean(names[0], type));
    }

    /**
     * Expose the optional resource owner to the gateway diagnostics.
     *
     * @return context-local observations
     */
    @Bean
    @ConditionalOnProperty(name = "shenyu.diagnostics.enabled", havingValue = "true")
    public GrpcRetirement grpcRetirement() {
        return retirement;
    }

    /**
     * grpc plugin.
     *
     * @return the grpc plugin
     */
    @Bean
    public ShenyuPlugin grpcPlugin() {
        GrpcPlugin plugin = new GrpcPlugin(retirement);
        if (Objects.nonNull(retirement)) {
            retirement.bind(plugin);
        }
        return plugin;
    }

    /**
     * Grpc data handler.
     *
     * @return the plugin data handler
     */
    @Bean
    public PluginDataHandler grpcPluginDataHandler() {
        return new GrpcPluginDataHandler(retirement);
    }

    /**
     * Grpc data handler.
     *
     * @return the plugin data handler
     */
    @Bean
    public DiscoveryUpstreamDataHandler grpcDiscoveryUpstreamDataHandler() {
        return new GrpcDiscoveryUpstreamDataHandler(retirement);
    }


    /**
     * Grpc shenyu context decorator.
     *
     * @return the shenyu context decorator
     */
    @Bean
    public ShenyuContextDecorator grpcShenyuContextDecorator() {
        return new GrpcShenyuContextDecorator();
    }

    /**
     * Grpc meta data handler.
     *
     * @return the meta data handler
     */
    @Bean
    public MetaDataHandler grpcMetaDataHandler() {
        return new GrpcMetaDataHandler();
    }
}

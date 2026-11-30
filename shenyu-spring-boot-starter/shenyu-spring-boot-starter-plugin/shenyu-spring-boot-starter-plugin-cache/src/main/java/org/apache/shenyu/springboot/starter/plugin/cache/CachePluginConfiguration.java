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

package org.apache.shenyu.springboot.starter.plugin.cache;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.cache.CachePlugin;
import org.apache.shenyu.plugin.cache.CacheResourceLeases;
import org.apache.shenyu.plugin.cache.handler.CachePluginDataHandler;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

import java.time.Duration;

/**
 * CachePluginConfiguration.
 */
@Configuration
@ConditionalOnProperty(value = {"shenyu.plugins.cache.enabled"}, havingValue = "true", matchIfMissing = true)
public class CachePluginConfiguration {

    /**
     * Create the process-local limit and cleanup owner for this gateway namespace.
     * @param config gateway configuration
     * @param maxResources maximum simultaneously retained Redis resources
     * @param closeTimeout maximum time to wait for an SDK close
     * @return namespace cache lease owner
     */
    @Bean(destroyMethod = "close")
    public CacheResourceLeases cacheResourceLeases(final ShenyuConfig config,
            @Value("${shenyu.plugins.cache.resource-leases.max-resources:2}") final int maxResources,
            @Value("${shenyu.plugins.cache.resource-leases.close-timeout:5s}") final Duration closeTimeout) {
        return new CacheResourceLeases(config.getNamespace(), maxResources, closeTimeout);
    }

    /**
     * the cache handler.
     * @param leases namespace cache lease owner
     * @return the shenyu handler
     */
    @Bean
    public PluginDataHandler cachePluginDataHandler(final CacheResourceLeases leases) {
        return new CachePluginDataHandler(leases);
    }

    /**
     * the cache plugin.
     * @param leases namespace cache lease owner
     * @return the shenyu plugin
     */
    @Bean
    public CachePlugin cachePlugin(final CacheResourceLeases leases) {
        return new CachePlugin(leases);
    }
}

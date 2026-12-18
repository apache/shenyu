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

package org.apache.shenyu.springboot.starter.plugin.mcp.server;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.mcp.server.McpServerPlugin;
import org.apache.shenyu.plugin.mcp.server.handler.McpServerPluginDataHandler;
import org.apache.shenyu.plugin.mcp.server.manager.ShenyuMcpServerManager;
import org.apache.shenyu.plugin.mcp.server.transport.McpOriginPolicy;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.boot.context.properties.EnableConfigurationProperties;
import org.springframework.context.annotation.Bean;
import org.springframework.core.annotation.Order;
import org.springframework.http.codec.ServerCodecConfigurer;
import org.springframework.web.server.WebFilter;

import java.util.Objects;
import java.util.Optional;
import java.util.Set;

/**
 * The type Mock plugin configuration.
 */
@ConditionalOnProperty(prefix = "shenyu.plugins.mcp.server", name = "enabled", havingValue = "true", matchIfMissing = true)
@EnableConfigurationProperties(McpSessionProperties.class)
public class McpServerPluginConfiguration {
    
    private static final Logger LOGGER = LoggerFactory.getLogger(McpServerPluginConfiguration.class);
    
    /**
     * Reject untrusted preflight requests before the global CrossFilter can complete OPTIONS.
     *
     * @param manager current MCP routes and origin policy
     * @return filter scoped to registered MCP paths
     */
    @Bean
    @Order(-101)
    public WebFilter mcpOriginFilter(final ShenyuMcpServerManager manager) {
        return (exchange, chain) -> {
            if (manager.rejectsOrigin(exchange.getRequest().getHeaders())
                    && manager.canRoute(exchange.getRequest().getURI().getRawPath())) {
                return McpOriginPolicy.forbidden(exchange);
            }
            return chain.filter(exchange);
        };
    }

    /**
     * Shenyu mcp server manager.
     *
     * @param shenyuConfig the shenyu config
     * @param sessionProperties startup session limits
     * @return the shenyu mcp server manager
     */
    @Bean(destroyMethod = "close")
    public ShenyuMcpServerManager shenyuMcpServerManager(final ShenyuConfig shenyuConfig, final McpSessionProperties sessionProperties) {
        Set<String> origins = Optional.ofNullable(shenyuConfig).map(ShenyuConfig::getCross)
                .map(ShenyuConfig.CrossFilterConfig::getAllowedOrigin)
                .map(ShenyuConfig.CrossFilterConfig.AllowedOriginConfig::getOrigins).orElse(Set.of());
        return new ShenyuMcpServerManager(resolveCorsAllowedHeaders(shenyuConfig), sessionProperties.policy(), new McpOriginPolicy(origins));
    }

    /**
     * Mcp Server plugin data handler.
     *
     * @param shenyuMcpServerManager the shenyu mcp server manager
     * @return the plugin data handler
     */
    @Bean
    public PluginDataHandler mcpServerPluginDataHandler(
            final ShenyuMcpServerManager shenyuMcpServerManager) {
        return new McpServerPluginDataHandler(shenyuMcpServerManager);
    }
    
    /**
     * Mcp Server plugin.
     *
     * @param shenyuMcpServerManager the shenyu mcp server manager
     * @param configurer the server codec configurer
     * @param shenyuConfig the shenyu config
     * @return the shenyu plugin
     */
    @Bean
    public ShenyuPlugin mcpServerPlugin(final ShenyuMcpServerManager shenyuMcpServerManager,
                                        final ServerCodecConfigurer configurer,
                                        final ShenyuConfig shenyuConfig) {
        return new McpServerPlugin(shenyuMcpServerManager, configurer.getReaders(), resolveCorsAllowedHeaders(shenyuConfig));
    }

    private String resolveCorsAllowedHeaders(final ShenyuConfig shenyuConfig) {
        return Objects.nonNull(shenyuConfig) && Objects.nonNull(shenyuConfig.getCross())
                ? shenyuConfig.getCross().getAllowedHeaders() : null;
    }
}

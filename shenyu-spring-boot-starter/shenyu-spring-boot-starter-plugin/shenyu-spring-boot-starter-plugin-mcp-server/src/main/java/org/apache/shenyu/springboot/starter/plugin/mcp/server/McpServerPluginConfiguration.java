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
import org.apache.shenyu.plugin.mcp.server.handler.McpSessionRetirement;
import org.apache.shenyu.plugin.mcp.server.manager.ShenyuMcpServerManager;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.beans.factory.annotation.Value;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.boot.context.properties.EnableConfigurationProperties;
import org.springframework.boot.convert.DurationStyle;
import org.springframework.context.annotation.Bean;
import org.springframework.http.codec.ServerCodecConfigurer;
import org.springframework.util.StringUtils;

import java.util.Objects;

/**
 * The type Mock plugin configuration.
 */
@ConditionalOnProperty(prefix = "shenyu.plugins.mcp.server", name = "enabled", havingValue = "true", matchIfMissing = true)
@EnableConfigurationProperties(McpSessionProperties.class)
public class McpServerPluginConfiguration {
    
    private static final Logger LOGGER = LoggerFactory.getLogger(McpServerPluginConfiguration.class);
    
//    /**
//     * Health filter.
//     *
//     * @param dispatcherHandler   the dispatcher handler
//     * @param shenyuMcpServerManager the shenyu mcp server manager
//     * @return the web filter
//     */
//    @Bean
//    @Order(-99)
//    public WebFilter mcpFilter(final DispatcherHandler dispatcherHandler,
//                               final ShenyuMcpServerManager shenyuMcpServerManager) {
//        return new McpServerFilter(dispatcherHandler, shenyuMcpServerManager);
//    }
//
//    @Bean
//    public RouterFunction<ServerResponse> dynamicRouter(final ShenyuMcpServerManager shenyuMcpServerManager) {
//        return RouterFunctions.route(RequestPredicates.all(), shenyuMcpServerManager::dispatch);
//    }
    
    /**
     * Track MCP Server SSE sessions, Streamable HTTP calls, and detached server generations across configuration reloads.
     *
     * @param grace maximum time for a superseded session or transport generation to finish
     * @param maxSessions maximum concurrent tracked MCP streams and Streamable HTTP calls
     * @return the gateway's MCP session retirement coordinator
     */
    @Bean(destroyMethod = "close")
    @ConditionalOnProperty(name = "shenyu.plugins.mcp.server.session-retirement.enabled", havingValue = "true")
    public McpSessionRetirement mcpSessionRetirement(
            @Value("${shenyu.plugins.mcp.server.session-retirement.grace:30s}") final String grace,
            @Value("${shenyu.plugins.mcp.server.session-retirement.max-sessions:1024}") final int maxSessions) {
        if (!StringUtils.hasText(grace)) {
            throw new IllegalArgumentException("shenyu.plugins.mcp.server.session-retirement.grace must be a duration");
        }
        return new McpSessionRetirement(DurationStyle.detectAndParse(grace.trim()), maxSessions);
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
        return new ShenyuMcpServerManager(resolveCorsAllowedHeaders(shenyuConfig), sessionProperties.policy());
    }

    /**
     * Mcp Server plugin data handler.
     *
     * @param shenyuMcpServerManager the shenyu mcp server manager
     * @param sessionRetirement optional session retirement coordinator
     * @return the plugin data handler
     */
    @Bean
    public PluginDataHandler mcpServerPluginDataHandler(
            final ShenyuMcpServerManager shenyuMcpServerManager,
            final ObjectProvider<McpSessionRetirement> sessionRetirement) {
        return new McpServerPluginDataHandler(shenyuMcpServerManager, sessionRetirement.getIfAvailable());
    }
    
    /**
     * Mcp Server plugin.
     *
     * @param shenyuMcpServerManager the shenyu mcp server manager
     * @param configurer the server codec configurer
     * @param shenyuConfig the shenyu config
     * @param sessionRetirement optional session retirement coordinator
     * @return the shenyu plugin
     */
    @Bean
    public ShenyuPlugin mcpServerPlugin(final ShenyuMcpServerManager shenyuMcpServerManager,
                                        final ServerCodecConfigurer configurer,
                                        final ShenyuConfig shenyuConfig,
                                        final ObjectProvider<McpSessionRetirement> sessionRetirement) {
        return new McpServerPlugin(shenyuMcpServerManager, configurer.getReaders(),
                resolveCorsAllowedHeaders(shenyuConfig), sessionRetirement.getIfAvailable());
    }

    private String resolveCorsAllowedHeaders(final ShenyuConfig shenyuConfig) {
        return Objects.nonNull(shenyuConfig) && Objects.nonNull(shenyuConfig.getCross())
                ? shenyuConfig.getCross().getAllowedHeaders() : null;
    }
}

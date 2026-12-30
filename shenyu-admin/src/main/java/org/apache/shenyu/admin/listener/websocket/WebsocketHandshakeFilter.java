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

package org.apache.shenyu.admin.listener.websocket;

import jakarta.servlet.FilterChain;
import jakarta.servlet.ServletException;
import jakarta.servlet.http.HttpServletRequest;
import jakarta.servlet.http.HttpServletResponse;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.config.properties.WebsocketSyncProperties;
import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.admin.service.MachineAccessPolicy;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.tomcat.websocket.server.UpgradeUtil;
import org.springframework.web.filter.OncePerRequestFilter;

import java.io.IOException;

/**
 * Validates WebSocket handshake credentials and required headers before Tomcat upgrades the request.
 * A validation failure is answered with an explicit 4xx status instead of an exception mapped to HTTP 500.
 */
public class WebsocketHandshakeFilter extends OncePerRequestFilter {

    private static final String WEBSOCKET_PATH = "/websocket";

    private final WebsocketSyncProperties properties;

    private final MachineAccessPolicy machineAccessPolicy;

    /**
     * Instantiates the handshake filter.
     *
     * @param properties WebSocket sync properties
     * @param machineAccessPolicy scoped machine handshake policy
     */
    public WebsocketHandshakeFilter(final WebsocketSyncProperties properties, final MachineAccessPolicy machineAccessPolicy) {
        this.properties = properties;
        this.machineAccessPolicy = machineAccessPolicy;
    }

    @Override
    protected void doFilterInternal(final HttpServletRequest request, final HttpServletResponse response, final FilterChain filterChain)
            throws ServletException, IOException {
        if (!isWebsocketHandshake(request, response)) {
            filterChain.doFilter(request, response);
            return;
        }
        final String namespaceId = request.getHeader(Constants.SHENYU_NAMESPACE_ID);
        final String clientPort = request.getHeader(Constants.CLIENT_PORT_NAME);
        if (StringUtils.isBlank(namespaceId) || StringUtils.isBlank(clientPort)) {
            response.sendError(HttpServletResponse.SC_BAD_REQUEST, "missing required WebSocket handshake headers");
            return;
        }
        try {
            if (!machineAccessPolicy.tryScopedHandshake(request.getHeader(Constants.X_ACCESS_TOKEN), namespaceId)
                    && !hasValidSyncToken(request)) {
                response.sendError(HttpServletResponse.SC_UNAUTHORIZED, "websocket sync token is invalid");
                return;
            }
        } catch (ShenyuAdminException ex) {
            response.sendError(HttpServletResponse.SC_FORBIDDEN, ex.getMessage());
            return;
        } catch (ShenyuException ex) {
            response.sendError(HttpServletResponse.SC_UNAUTHORIZED, ex.getMessage());
            return;
        }
        filterChain.doFilter(request, response);
    }

    private boolean isWebsocketHandshake(final HttpServletRequest request, final HttpServletResponse response) {
        final String contextPath = request.getContextPath();
        final String requestUri = request.getRequestURI();
        final String path = StringUtils.startsWith(requestUri, contextPath) ? requestUri.substring(contextPath.length()) : requestUri;
        return WEBSOCKET_PATH.equals(path) && UpgradeUtil.isWebSocketUpgradeRequest(request, response);
    }

    private boolean hasValidSyncToken(final HttpServletRequest request) {
        final String configuredToken = properties.getToken();
        final String requestToken = request.getHeader(Constants.X_SHENYU_SYNC_TOKEN);
        return StringUtils.isNotBlank(configuredToken)
                && StringUtils.isNotBlank(requestToken)
                && WebsocketConfigurator.isSameToken(configuredToken, requestToken);
    }
}

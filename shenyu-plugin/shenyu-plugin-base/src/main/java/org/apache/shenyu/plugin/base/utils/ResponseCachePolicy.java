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

package org.apache.shenyu.plugin.base.utils;

import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.http.server.reactive.ServerHttpRequest;

import java.util.Objects;
import java.util.Set;

public final class ResponseCachePolicy {

    public static final String BYPASS_ATTRIBUTE = ResponseCachePolicy.class.getName() + ".bypass";

    private static final Set<String> AUTHENTICATION_PLUGINS = Set.of(PluginEnum.SIGN.getName(), PluginEnum.JWT.getName(),
            PluginEnum.OAUTH2.getName(), PluginEnum.CASDOOR.getName(), PluginEnum.KEY_AUTH.getName(), PluginEnum.BASIC_AUTH.getName());

    // the WAF plugin and the post-WAF checks reject the request, so cache may not run ahead of them
    private static final Set<String> WAF_PLUGINS = Set.of(PluginEnum.WAF.getName(),
            PluginEnum.POST_REWRITE_WAF.getName(), PluginEnum.POST_REDIRECT_WAF.getName());

    // redirect only responds for a matched rule and passes other requests through, so cache may cross it
    private static final Set<String> RESPONSE_PLUGINS = Set.of(PluginEnum.NETTY_HTTP_CLIENT.getName(), PluginEnum.WEB_CLIENT.getName(),
            PluginEnum.URI.getName(), PluginEnum.WEB_SOCKET.getName(), PluginEnum.MQTT.getName(), PluginEnum.TCP.getName(),
            PluginEnum.AI_PROXY.getName(), PluginEnum.MCP_SERVER.getName(), PluginEnum.AGENT_GATEWAY.getName(),
            PluginEnum.RESPONSE.getName(), PluginEnum.MOCK.getName());

    private static final Set<String> ORIGIN_REQUEST_HEADERS = Set.of(HttpHeaders.AUTHORIZATION, HttpHeaders.COOKIE, HttpHeaders.RANGE,
            HttpHeaders.IF_MATCH, HttpHeaders.IF_NONE_MATCH, HttpHeaders.IF_MODIFIED_SINCE, HttpHeaders.IF_UNMODIFIED_SINCE, HttpHeaders.IF_RANGE,
            HttpHeaders.CACHE_CONTROL, HttpHeaders.PRAGMA);

    private ResponseCachePolicy() {
    }

    public static boolean requiresOrigin(final ServerHttpRequest request) {
        if (!HttpMethod.GET.equals(request.getMethod()) || request.getHeaders().getContentLength() > 0
                || request.getHeaders().containsKey(HttpHeaders.TRANSFER_ENCODING)) {
            return true;
        }
        return ORIGIN_REQUEST_HEADERS.stream().anyMatch(request.getHeaders()::containsKey);
    }

    public static boolean isResponsePlugin(final String name) {
        if (Objects.isNull(name)) {
            return false;
        }
        if (RESPONSE_PLUGINS.contains(name) || PluginEnum.getUpstreamNames().contains(name)) {
            return true;
        }
        PluginData plugin = BaseDataCache.getInstance().obtainPluginData(name);
        return Objects.nonNull(plugin) && "Proxy".equalsIgnoreCase(plugin.getRole());
    }

    public static boolean isUncrossablePlugin(final String name) {
        return isResponsePlugin(name) || isUnknownMatchablePlugin(name);
    }

    public static boolean isAuthenticationPlugin(final String name) {
        return Objects.nonNull(name) && (AUTHENTICATION_PLUGINS.contains(name) || isCustomAuthenticationPlugin(name));
    }

    public static boolean isRecognizedSecurityPlugin(final String name) {
        return Objects.nonNull(name) && (WAF_PLUGINS.contains(name) || isAuthenticationPlugin(name));
    }

    public static boolean isSecurityPlugin(final String name) {
        return isRecognizedSecurityPlugin(name) || isUnknownMatchablePlugin(name);
    }

    public static boolean isCustomAuthenticationPlugin(final String name) {
        if (Objects.isNull(name) || AUTHENTICATION_PLUGINS.contains(name) || WAF_PLUGINS.contains(name)) {
            return false;
        }
        PluginData plugin = BaseDataCache.getInstance().obtainPluginData(name);
        return Objects.nonNull(plugin) && "Authentication".equalsIgnoreCase(plugin.getRole());
    }

    public static boolean isUnknownPlugin(final String name) {
        return Objects.nonNull(name) && !isKnownPlugin(name);
    }

    private static boolean isUnknownMatchablePlugin(final String name) {
        return isUnknownPlugin(name) && CollectionUtils.isNotEmpty(BaseDataCache.getInstance().obtainSelectorData(name));
    }

    private static boolean isKnownPlugin(final String name) {
        PluginEnum plugin = PluginEnum.getPluginEnumByName(name);
        return plugin != PluginEnum.GLOBAL || PluginEnum.GLOBAL.getName().equals(name);
    }
}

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

import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpMethod;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;

import java.util.List;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests cache eligibility and plugin ordering decisions.
 */
class ResponseCachePolicyTest {

    private static final String CUSTOM_PROXY_PLUGIN = "response-cache-policy-proxy";

    private static final String CUSTOM_AUTHENTICATION_PLUGIN = "response-cache-policy-authentication";

    private static final String CUSTOM_MATCHABLE_PLUGIN = "response-cache-policy-matchable";

    private static final String CUSTOM_NON_RESPONSE_PLUGIN = "response-cache-policy-non-response";

    @BeforeEach
    void setUp() {
        clearCustomPluginData();
    }

    @AfterEach
    void tearDown() {
        clearCustomPluginData();
    }

    @Test
    void testAllowsCacheableGetWithoutOriginHeaders() {
        MockServerHttpRequest request = MockServerHttpRequest.get("/cache")
                .header(HttpHeaders.ACCEPT, "application/json")
                .header("X-Request-Id", "request-1")
                .build();

        assertFalse(ResponseCachePolicy.requiresOrigin(request));
    }

    @ParameterizedTest
    @ValueSource(strings = {"POST", "PUT", "PATCH", "DELETE", "HEAD", "OPTIONS"})
    void testRequiresOriginForEveryNonGetMethod(final String method) {
        MockServerHttpRequest request = MockServerHttpRequest.method(HttpMethod.valueOf(method), "/cache").build();

        assertTrue(ResponseCachePolicy.requiresOrigin(request));
    }

    @Test
    void testRequiresOriginForGetWithRequestBody() {
        MockServerHttpRequest request = MockServerHttpRequest.get("/cache")
                .header(HttpHeaders.CONTENT_LENGTH, "1")
                .build();

        assertTrue(ResponseCachePolicy.requiresOrigin(request));
    }

    @Test
    void testRequiresOriginForTransferEncodedGet() {
        MockServerHttpRequest request = MockServerHttpRequest.get("/cache")
                .header(HttpHeaders.TRANSFER_ENCODING, "chunked")
                .build();

        assertTrue(ResponseCachePolicy.requiresOrigin(request));
    }

    @ParameterizedTest
    @ValueSource(strings = {HttpHeaders.AUTHORIZATION, HttpHeaders.COOKIE, HttpHeaders.RANGE,
            HttpHeaders.IF_MATCH, HttpHeaders.IF_NONE_MATCH, HttpHeaders.IF_MODIFIED_SINCE,
            HttpHeaders.IF_UNMODIFIED_SINCE, HttpHeaders.IF_RANGE, HttpHeaders.CACHE_CONTROL, HttpHeaders.PRAGMA})
    void testRequiresOriginForRestrictedRequestHeader(final String headerName) {
        MockServerHttpRequest request = MockServerHttpRequest.get("/cache").header(headerName, "restricted").build();

        assertTrue(ResponseCachePolicy.requiresOrigin(request));
    }

    @ParameterizedTest
    @MethodSource("responsePluginNames")
    void testRecognizesBuiltInResponsePlugins(final String pluginName) {
        assertTrue(ResponseCachePolicy.isResponsePlugin(pluginName));
        assertTrue(ResponseCachePolicy.isUncrossablePlugin(pluginName));
    }

    @ParameterizedTest
    @MethodSource("upstreamPluginNames")
    void testRecognizesUpstreamPlugins(final String pluginName) {
        assertTrue(ResponseCachePolicy.isResponsePlugin(pluginName));
        assertTrue(ResponseCachePolicy.isUncrossablePlugin(pluginName));
    }

    @Test
    void testNullAndUnknownPluginNamesAreNotResponsePlugins() {
        assertFalse(ResponseCachePolicy.isResponsePlugin(null));
        assertFalse(ResponseCachePolicy.isResponsePlugin("missing-plugin"));
        assertFalse(ResponseCachePolicy.isResponsePlugin(PluginEnum.GLOBAL.getName()));
    }

    @Test
    void testRecognizesCachedProxyRoleCaseInsensitively() {
        cachePlugin(CUSTOM_PROXY_PLUGIN, "pRoXy");

        assertTrue(ResponseCachePolicy.isResponsePlugin(CUSTOM_PROXY_PLUGIN));
        assertTrue(ResponseCachePolicy.isUncrossablePlugin(CUSTOM_PROXY_PLUGIN));
        assertFalse(ResponseCachePolicy.isAuthenticationPlugin(CUSTOM_PROXY_PLUGIN));
    }

    @Test
    void testCachedNonProxyRoleIsNotAResponsePlugin() {
        cachePlugin(CUSTOM_NON_RESPONSE_PLUGIN, "Authentication");

        assertFalse(ResponseCachePolicy.isResponsePlugin(CUSTOM_NON_RESPONSE_PLUGIN));
        assertFalse(ResponseCachePolicy.isUncrossablePlugin(CUSTOM_NON_RESPONSE_PLUGIN));
    }

    @ParameterizedTest
    @MethodSource("authenticationPluginNames")
    void testRecognizesBuiltInAuthenticationPlugins(final String pluginName) {
        assertTrue(ResponseCachePolicy.isAuthenticationPlugin(pluginName));
        assertTrue(ResponseCachePolicy.isRecognizedSecurityPlugin(pluginName));
        assertTrue(ResponseCachePolicy.isSecurityPlugin(pluginName));
        assertFalse(ResponseCachePolicy.isCustomAuthenticationPlugin(pluginName));
    }

    @ParameterizedTest
    @MethodSource("wafPluginNames")
    void testWafIsSecurityPluginButNotAuthenticationPlugin(final String pluginName) {
        assertFalse(ResponseCachePolicy.isAuthenticationPlugin(pluginName));
        assertFalse(ResponseCachePolicy.isCustomAuthenticationPlugin(pluginName));
        assertTrue(ResponseCachePolicy.isRecognizedSecurityPlugin(pluginName));
        assertTrue(ResponseCachePolicy.isSecurityPlugin(pluginName));
    }

    @Test
    void testRecognizesCachedAuthenticationRoleCaseInsensitively() {
        cachePlugin(CUSTOM_AUTHENTICATION_PLUGIN, "aUtHeNtIcAtIoN");

        assertTrue(ResponseCachePolicy.isCustomAuthenticationPlugin(CUSTOM_AUTHENTICATION_PLUGIN));
        assertTrue(ResponseCachePolicy.isAuthenticationPlugin(CUSTOM_AUTHENTICATION_PLUGIN));
        assertTrue(ResponseCachePolicy.isRecognizedSecurityPlugin(CUSTOM_AUTHENTICATION_PLUGIN));
        assertTrue(ResponseCachePolicy.isSecurityPlugin(CUSTOM_AUTHENTICATION_PLUGIN));
    }

    @Test
    void testRejectsMissingOrNonAuthenticationRolesAsCustomAuthentication() {
        assertFalse(ResponseCachePolicy.isCustomAuthenticationPlugin(null));
        assertFalse(ResponseCachePolicy.isCustomAuthenticationPlugin("missing-plugin"));
        cachePlugin(CUSTOM_NON_RESPONSE_PLUGIN, "Proxy");

        assertFalse(ResponseCachePolicy.isCustomAuthenticationPlugin(CUSTOM_NON_RESPONSE_PLUGIN));
        assertFalse(ResponseCachePolicy.isAuthenticationPlugin(CUSTOM_NON_RESPONSE_PLUGIN));
    }

    @Test
    void testUnknownPluginBecomesUncrossableAndSecurityRelevantWhenItHasSelectors() {
        assertTrue(ResponseCachePolicy.isUnknownPlugin(CUSTOM_MATCHABLE_PLUGIN));
        assertFalse(ResponseCachePolicy.isUncrossablePlugin(CUSTOM_MATCHABLE_PLUGIN));
        assertFalse(ResponseCachePolicy.isSecurityPlugin(CUSTOM_MATCHABLE_PLUGIN));
        assertFalse(ResponseCachePolicy.isRecognizedSecurityPlugin(CUSTOM_MATCHABLE_PLUGIN));

        cacheSelector(CUSTOM_MATCHABLE_PLUGIN);

        assertTrue(ResponseCachePolicy.isUncrossablePlugin(CUSTOM_MATCHABLE_PLUGIN));
        assertTrue(ResponseCachePolicy.isSecurityPlugin(CUSTOM_MATCHABLE_PLUGIN));
        assertFalse(ResponseCachePolicy.isAuthenticationPlugin(CUSTOM_MATCHABLE_PLUGIN));
    }

    @Test
    void testUnknownPluginClassificationHandlesNullAndKnownPlugins() {
        assertFalse(ResponseCachePolicy.isUnknownPlugin(null));
        assertFalse(ResponseCachePolicy.isUnknownPlugin(PluginEnum.GLOBAL.getName()));
        assertFalse(ResponseCachePolicy.isUnknownPlugin(PluginEnum.CACHE.getName()));
        assertTrue(ResponseCachePolicy.isUnknownPlugin("missing-plugin"));
        assertFalse(ResponseCachePolicy.isSecurityPlugin(null));
        assertFalse(ResponseCachePolicy.isUncrossablePlugin(null));
    }

    private static Stream<String> responsePluginNames() {
        return Stream.of(PluginEnum.NETTY_HTTP_CLIENT.getName(), PluginEnum.WEB_CLIENT.getName(),
                PluginEnum.URI.getName(), PluginEnum.WEB_SOCKET.getName(), PluginEnum.MQTT.getName(),
                PluginEnum.TCP.getName(), PluginEnum.AI_PROXY.getName(), PluginEnum.MCP_SERVER.getName(),
                PluginEnum.AGENT_GATEWAY.getName(), PluginEnum.RESPONSE.getName(), PluginEnum.MOCK.getName());
    }

    private static Stream<String> upstreamPluginNames() {
        return PluginEnum.getUpstreamNames().stream();
    }

    private static Stream<String> authenticationPluginNames() {
        return Stream.of(PluginEnum.SIGN.getName(), PluginEnum.JWT.getName(), PluginEnum.OAUTH2.getName(),
                PluginEnum.CASDOOR.getName(), PluginEnum.KEY_AUTH.getName(), PluginEnum.BASIC_AUTH.getName());
    }

    private static Stream<String> wafPluginNames() {
        return Stream.of(PluginEnum.WAF.getName(), PluginEnum.POST_REWRITE_WAF.getName(), PluginEnum.POST_REDIRECT_WAF.getName());
    }

    private static void cachePlugin(final String pluginName, final String role) {
        PluginData pluginData = PluginData.builder()
                .id("plugin-" + pluginName)
                .name(pluginName)
                .role(role)
                .enabled(Boolean.TRUE)
                .build();
        BaseDataCache.getInstance().cachePluginData(pluginData);
    }

    private static void cacheSelector(final String pluginName) {
        SelectorData selectorData = SelectorData.builder()
                .id("selector-" + pluginName)
                .pluginId("plugin-" + pluginName)
                .pluginName(pluginName)
                .name("selector")
                .type(0)
                .sort(0)
                .conditionList(List.of())
                .build();
        BaseDataCache.getInstance().cacheSelectData(selectorData);
    }

    private static void clearCustomPluginData() {
        BaseDataCache cache = BaseDataCache.getInstance();
        Stream.of(CUSTOM_PROXY_PLUGIN, CUSTOM_AUTHENTICATION_PLUGIN, CUSTOM_MATCHABLE_PLUGIN, CUSTOM_NON_RESPONSE_PLUGIN)
                .forEach(pluginName -> {
                    cache.removePluginDataByPluginName(pluginName);
                    cache.removeSelectDataByPluginName(pluginName);
                });
    }
}

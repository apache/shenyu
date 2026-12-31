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

import jakarta.servlet.ServletContext;
import jakarta.servlet.http.HttpSession;
import jakarta.websocket.HandshakeResponse;
import jakarta.websocket.RemoteEndpoint;
import jakarta.websocket.SendHandler;
import jakarta.websocket.SendResult;
import jakarta.websocket.Session;
import jakarta.websocket.server.HandshakeRequest;
import jakarta.websocket.server.ServerEndpointConfig;
import org.apache.shenyu.admin.config.properties.WebsocketSyncProperties;
import org.apache.shenyu.admin.service.MachineAccessPolicy;
import org.apache.shenyu.admin.spring.SpringBeanUtils;
import org.apache.shenyu.admin.service.prompt.PromptRegistryPolicy;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.NamespaceConfigRevision;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.NullSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.context.ApplicationContext;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;

import static org.apache.tomcat.websocket.server.Constants.BINARY_BUFFER_SIZE_SERVLET_CONTEXT_INIT_PARAM;
import static org.apache.tomcat.websocket.server.Constants.TEXT_BUFFER_SIZE_SERVLET_CONTEXT_INIT_PARAM;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.contains;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * The TestCase for WebsocketConfigurator.
 */
public class WebsocketConfiguratorTest {

    private WebsocketConfigurator websocketConfigurator;

    private WebsocketSyncProperties websocketSyncProperties;

    private ApplicationContext applicationContext;

    private MachineAccessPolicy machineAccessPolicy;

    @BeforeEach
    void setUp() {
        websocketConfigurator = new WebsocketConfigurator();
        websocketSyncProperties = new WebsocketSyncProperties();
        machineAccessPolicy = org.mockito.Mockito.mock(MachineAccessPolicy.class);
        org.mockito.Mockito.when(machineAccessPolicy.tryScopedHandshake(org.mockito.ArgumentMatchers.any(), org.mockito.ArgumentMatchers.any()))
                .thenReturn(false);
        ReflectionTestUtils.setField(websocketConfigurator, "websocketSyncProperties", websocketSyncProperties);
        ReflectionTestUtils.setField(websocketConfigurator, "machineAccessPolicy", machineAccessPolicy);

        applicationContext = mock(ApplicationContext.class);
        when(applicationContext.getBean(WebsocketSyncProperties.class)).thenReturn(websocketSyncProperties);
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);
    }

    @Test
    void onlyUpgradedWebsocketGatewaysCanJoinAnEnrolledNamespace() {
        PromptRegistryPolicy enrollment = new PromptRegistryPolicy();
        enrollment.setNamespaces(Map.of("enrolled", Map.of()));
        when(applicationContext.getBean(PromptRegistryPolicy.class)).thenReturn(enrollment);
        websocketSyncProperties.setToken("sync");
        HandshakeRequest request = mock(HandshakeRequest.class);
        ServerEndpointConfig config = mock(ServerEndpointConfig.class);
        Map<String, Object> attributes = new HashMap<>();
        when(config.getUserProperties()).thenReturn(attributes);
        HttpSession session = mock(HttpSession.class);
        when(request.getHttpSession()).thenReturn(session);
        when(session.getAttribute(Constants.SHENYU_NAMESPACE_ID)).thenReturn("enrolled");
        when(request.getHeaders()).thenReturn(Map.of(Constants.X_SHENYU_SYNC_TOKEN, List.of("sync")));
        assertThrows(ShenyuException.class, () -> websocketConfigurator.modifyHandshake(config, request, mock(HandshakeResponse.class)));
        when(request.getHeaders()).thenReturn(Map.of(Constants.X_SHENYU_SYNC_TOKEN, List.of("sync"), Constants.X_SHENYU_PROMPT_REGISTRY, List.of(Constants.PROMPT_REGISTRY_V1)));
        websocketConfigurator.modifyHandshake(config, request, mock(HandshakeResponse.class));
        assertEquals(Boolean.TRUE, attributes.get(Constants.X_SHENYU_PROMPT_REGISTRY));

        when(machineAccessPolicy.tryScopedHandshake("machine", "enrolled")).thenReturn(true);
        when(request.getHeaders()).thenReturn(Map.of(Constants.X_ACCESS_TOKEN, List.of("machine")));
        assertThrows(ShenyuException.class, () -> websocketConfigurator.modifyHandshake(config, request, mock(HandshakeResponse.class)));
        when(request.getHeaders()).thenReturn(Map.of(Constants.X_ACCESS_TOKEN, List.of("machine"),
                Constants.X_SHENYU_PROMPT_REGISTRY, List.of(Constants.PROMPT_REGISTRY_V1)));
        websocketConfigurator.modifyHandshake(config, request, mock(HandshakeResponse.class));
        assertEquals("enrolled", attributes.get(Constants.SHENYU_NAMESPACE_ID));
    }

    @Test
    void legacyGatewayReceivesOrdinaryConfigurationWhileAnotherNamespaceUsesPromptReleases() {
        PromptRegistryPolicy enrollment = new PromptRegistryPolicy();
        enrollment.setNamespaces(Map.of("enrolled", Map.of()));
        when(applicationContext.getBean(PromptRegistryPolicy.class)).thenReturn(enrollment);
        websocketSyncProperties.setToken("sync");
        HttpSession httpSession = mock(HttpSession.class);
        when(httpSession.getAttribute(Constants.SHENYU_NAMESPACE_ID)).thenReturn("ordinary-sync");
        HandshakeRequest request = mock(HandshakeRequest.class);
        when(request.getHttpSession()).thenReturn(httpSession);
        when(request.getHeaders()).thenReturn(Map.of(Constants.X_SHENYU_SYNC_TOKEN, List.of("sync")));
        ServerEndpointConfig config = mock(ServerEndpointConfig.class);
        final Map<String, Object> attributes = new HashMap<>();
        when(config.getUserProperties()).thenReturn(attributes);
        websocketConfigurator.modifyHandshake(config, request, mock(HandshakeResponse.class));

        Session legacy = mock(Session.class);
        when(legacy.getUserProperties()).thenReturn(attributes);
        when(legacy.isOpen()).thenReturn(true);
        RemoteEndpoint.Async remote = mock(RemoteEndpoint.Async.class);
        when(legacy.getAsyncRemote()).thenReturn(remote);
        doAnswer(invocation -> {
            invocation.<SendHandler>getArgument(1).onResult(new SendResult());
            return null;
        }).when(remote).sendText(anyString(), any(SendHandler.class));
        WebsocketCollector collector = new WebsocketCollector();
        collector.onOpen(legacy);
        try {
            assertFalse(WebsocketCollector.acceptsPromptReleases("ordinary-sync", false));
            final WebsocketDataChangedListener listener = new WebsocketDataChangedListener();
            PluginData plugin = new PluginData();
            plugin.setName("ordinary-plugin");
            plugin.setNamespaceId("ordinary-sync");
            listener.onPluginChanged(List.of(plugin), DataEventTypeEnum.UPDATE);
            verify(remote).sendText(contains("ordinary-plugin"), any(SendHandler.class));
            RuleData rule = new RuleData();
            rule.setId("ordinary-rule");
            rule.setNamespaceId("ordinary-sync");
            listener.onRuleChanged(List.of(rule), DataEventTypeEnum.UPDATE);
            verify(remote).sendText(contains("ordinary-rule"), any(SendHandler.class));
        } finally {
            collector.onClose(legacy);
        }
    }

    @Test
    void testModifyHandshake() {
        websocketSyncProperties.setToken("websocket-sync-token");
        ServerEndpointConfig sec = mock(ServerEndpointConfig.class);
        Map<String, Object> userProperties = new HashMap<>();
        when(sec.getUserProperties()).thenReturn(userProperties);

        HandshakeRequest request = mock(HandshakeRequest.class);
        when(request.getHeaders()).thenReturn(Collections.singletonMap(Constants.X_SHENYU_SYNC_TOKEN, List.of("websocket-sync-token")));
        HttpSession httpSession = mock(HttpSession.class);
        when(request.getHttpSession()).thenReturn(httpSession);
        when(httpSession.getAttribute(WebsocketListener.CLIENT_IP_NAME)).thenReturn("192.168.1.1");
        when(httpSession.getAttribute(Constants.CLIENT_PORT_NAME)).thenReturn("8080");
        when(httpSession.getAttribute(Constants.SHENYU_NAMESPACE_ID)).thenReturn("ns-123");

        HandshakeResponse response = mock(HandshakeResponse.class);
        websocketConfigurator.modifyHandshake(sec, request, response);

        assertEquals("192.168.1.1", userProperties.get(WebsocketListener.CLIENT_IP_NAME));
        assertEquals("8080", userProperties.get(Constants.CLIENT_PORT_NAME));
        assertEquals("ns-123", userProperties.get(Constants.SHENYU_NAMESPACE_ID));
    }

    @ParameterizedTest
    @NullSource
    @ValueSource(strings = {"compact-v1", "compact-v2", "", "true", "compact-v1,compact-v2"})
    void testDiscoveryCapabilityRequiresExactKnownVersion(final String capability) {
        websocketSyncProperties.setToken("websocket-sync-token");
        ServerEndpointConfig sec = mock(ServerEndpointConfig.class);
        Map<String, Object> properties = new HashMap<>();
        properties.put(Constants.X_SHENYU_DISCOVERY_PAYLOAD, Boolean.TRUE);
        when(sec.getUserProperties()).thenReturn(properties);
        HandshakeRequest request = mock(HandshakeRequest.class);
        Map<String, List<String>> headers = new HashMap<>();
        headers.put(Constants.X_SHENYU_SYNC_TOKEN, List.of("websocket-sync-token"));
        if (Objects.nonNull(capability)) {
            headers.put("x-shenyu-discovery-payload", List.of(capability));
        }
        when(request.getHeaders()).thenReturn(headers);
        when(request.getHttpSession()).thenReturn(mock(HttpSession.class));

        websocketConfigurator.modifyHandshake(sec, request, mock(HandshakeResponse.class));

        assertEquals("compact-v1".equals(capability), properties.get(Constants.X_SHENYU_DISCOVERY_PAYLOAD));
    }

    @Test
    void testModifyHandshakePutsAllAttributes() {
        websocketSyncProperties.setToken("websocket-sync-token");
        ServerEndpointConfig sec = mock(ServerEndpointConfig.class);
        Map<String, Object> userProperties = new HashMap<>();
        when(sec.getUserProperties()).thenReturn(userProperties);

        HandshakeRequest request = mock(HandshakeRequest.class);
        when(request.getHeaders()).thenReturn(Collections.singletonMap(Constants.X_SHENYU_SYNC_TOKEN, List.of("websocket-sync-token")));
        HttpSession httpSession = mock(HttpSession.class);
        when(httpSession.getAttribute(WebsocketListener.CLIENT_IP_NAME)).thenReturn("192.168.1.1");
        when(httpSession.getAttribute(Constants.CLIENT_PORT_NAME)).thenReturn("8080");
        when(httpSession.getAttribute(Constants.SHENYU_NAMESPACE_ID)).thenReturn("ns-123");
        when(request.getHttpSession()).thenReturn(httpSession);

        HandshakeResponse response = mock(HandshakeResponse.class);
        websocketConfigurator.modifyHandshake(sec, request, response);

        verify(httpSession).getAttribute(WebsocketListener.CLIENT_IP_NAME);
        verify(httpSession).getAttribute(Constants.CLIENT_PORT_NAME);
        verify(httpSession).getAttribute(Constants.SHENYU_NAMESPACE_ID);
        assertEquals("192.168.1.1", userProperties.get(WebsocketListener.CLIENT_IP_NAME));
        assertEquals("8080", userProperties.get(Constants.CLIENT_PORT_NAME));
        assertEquals("ns-123", userProperties.get(Constants.SHENYU_NAMESPACE_ID));
    }

    @Test
    void testModifyHandshakeUsesSpringBeanWhenConfiguratorIsNotAutowired() {
        websocketSyncProperties.setToken("websocket-sync-token");
        ReflectionTestUtils.setField(websocketConfigurator, "websocketSyncProperties", null);
        ServerEndpointConfig sec = mock(ServerEndpointConfig.class);
        Map<String, Object> userProperties = new HashMap<>();
        when(sec.getUserProperties()).thenReturn(userProperties);

        HandshakeRequest request = mock(HandshakeRequest.class);
        when(request.getHeaders()).thenReturn(Collections.singletonMap(Constants.X_SHENYU_SYNC_TOKEN, List.of("websocket-sync-token")));
        HttpSession httpSession = mock(HttpSession.class);
        when(httpSession.getAttribute(WebsocketListener.CLIENT_IP_NAME)).thenReturn("192.168.1.1");
        when(httpSession.getAttribute(Constants.CLIENT_PORT_NAME)).thenReturn("8080");
        when(httpSession.getAttribute(Constants.SHENYU_NAMESPACE_ID)).thenReturn("ns-123");
        when(request.getHttpSession()).thenReturn(httpSession);

        HandshakeResponse response = mock(HandshakeResponse.class);
        websocketConfigurator.modifyHandshake(sec, request, response);

        assertEquals("192.168.1.1", userProperties.get(WebsocketListener.CLIENT_IP_NAME));
        assertEquals("8080", userProperties.get(Constants.CLIENT_PORT_NAME));
        assertEquals("ns-123", userProperties.get(Constants.SHENYU_NAMESPACE_ID));
    }

    @Test
    void testModifyHandshakeFallsBackToHeadersAndSkipsNullSessionAttributes() {
        websocketSyncProperties.setToken("websocket-sync-token");
        ServerEndpointConfig sec = mock(ServerEndpointConfig.class);
        Map<String, Object> userProperties = new HashMap<>();
        when(sec.getUserProperties()).thenReturn(userProperties);
        Map<String, List<String>> headers = new HashMap<>();
        headers.put(Constants.X_SHENYU_SYNC_TOKEN, List.of("websocket-sync-token"));
        headers.put(Constants.SHENYU_NAMESPACE_ID, List.of("ns-from-header"));
        headers.put(Constants.CLIENT_PORT_NAME, List.of("9195"));
        HandshakeRequest request = mock(HandshakeRequest.class);
        when(request.getHeaders()).thenReturn(headers);
        when(request.getHttpSession()).thenReturn(mock(HttpSession.class));

        websocketConfigurator.modifyHandshake(sec, request, mock(HandshakeResponse.class));

        assertFalse(userProperties.containsKey(WebsocketListener.CLIENT_IP_NAME));
        assertEquals("9195", userProperties.get(Constants.CLIENT_PORT_NAME));
        assertEquals("ns-from-header", userProperties.get(Constants.SHENYU_NAMESPACE_ID));
    }

    @Test
    void testModifyHandshakeRejectsMissingToken() {
        websocketSyncProperties.setToken("websocket-sync-token");
        ServerEndpointConfig sec = mock(ServerEndpointConfig.class);
        HandshakeRequest request = mock(HandshakeRequest.class);
        when(request.getHeaders()).thenReturn(Collections.emptyMap());
        HandshakeResponse response = mock(HandshakeResponse.class);

        assertThrows(ShenyuException.class, () -> websocketConfigurator.modifyHandshake(sec, request, response));
    }

    @Test
    void testModifyHandshakeRejectsInvalidToken() {
        websocketSyncProperties.setToken("websocket-sync-token");
        ServerEndpointConfig sec = mock(ServerEndpointConfig.class);
        HandshakeRequest request = mock(HandshakeRequest.class);
        when(request.getHeaders()).thenReturn(Collections.singletonMap(Constants.X_SHENYU_SYNC_TOKEN, List.of("invalid-token")));
        HandshakeResponse response = mock(HandshakeResponse.class);

        assertThrows(ShenyuException.class, () -> websocketConfigurator.modifyHandshake(sec, request, response));
    }

    @Test
    void testModifyHandshakeRejectsBlankConfiguredToken() {
        websocketSyncProperties.setToken("");
        ServerEndpointConfig sec = mock(ServerEndpointConfig.class);
        HandshakeRequest request = mock(HandshakeRequest.class);
        when(request.getHeaders()).thenReturn(Collections.singletonMap(Constants.X_SHENYU_SYNC_TOKEN, List.of("websocket-sync-token")));
        HandshakeResponse response = mock(HandshakeResponse.class);

        assertThrows(ShenyuException.class, () -> websocketConfigurator.modifyHandshake(sec, request, response));
    }

    @Test
    void testScopedHandshakeAcceptedReplacesTheSharedToken() {
        websocketSyncProperties.setToken("websocket-sync-token");
        when(machineAccessPolicy.tryScopedHandshake("valid-token", "ns-123")).thenReturn(true);
        Map<String, Object> userProperties = new HashMap<>();
        ServerEndpointConfig sec = mock(ServerEndpointConfig.class);
        when(sec.getUserProperties()).thenReturn(userProperties);
        HandshakeRequest request = mock(HandshakeRequest.class);
        // no shared sync token at all: the validated scoped handshake alone must be sufficient
        when(request.getHeaders()).thenReturn(Map.of(Constants.X_ACCESS_TOKEN, List.of("valid-token"),
                NamespaceConfigRevision.TARGET_HEADER, List.of("blue")));
        HttpSession httpSession = mock(HttpSession.class);
        when(request.getHttpSession()).thenReturn(httpSession);
        when(httpSession.getAttribute(Constants.SHENYU_NAMESPACE_ID)).thenReturn("ns-123");

        websocketConfigurator.modifyHandshake(sec, request, mock(HandshakeResponse.class));

        assertEquals("ns-123", userProperties.get(Constants.SHENYU_NAMESPACE_ID));
        assertEquals("blue", userProperties.get(NamespaceConfigRevision.TARGET_HEADER));
    }

    @Test
    void testScopedHandshakeRejectionIsFatal() {
        websocketSyncProperties.setToken("websocket-sync-token");
        when(machineAccessPolicy.tryScopedHandshake("invalid-token", "ns-123"))
                .thenThrow(new ShenyuException("machine auth handshake failed"));
        final ServerEndpointConfig sec = mock(ServerEndpointConfig.class);
        HandshakeRequest request = mock(HandshakeRequest.class);
        when(request.getHeaders()).thenReturn(Collections.singletonMap(Constants.X_ACCESS_TOKEN, List.of("invalid-token")));
        HttpSession httpSession = mock(HttpSession.class);
        when(request.getHttpSession()).thenReturn(httpSession);
        when(httpSession.getAttribute(Constants.SHENYU_NAMESPACE_ID)).thenReturn("ns-123");

        assertThrows(ShenyuException.class, () -> websocketConfigurator.modifyHandshake(sec, request, mock(HandshakeResponse.class)));
    }

    @Test
    void testWithoutScopedHandshakeTheSharedTokenStaysAuthoritative() {
        websocketSyncProperties.setToken("websocket-sync-token");
        ServerEndpointConfig sec = mock(ServerEndpointConfig.class);
        when(sec.getUserProperties()).thenReturn(new HashMap<>());
        HandshakeRequest request = mock(HandshakeRequest.class);
        // an access token the policy declines (disabled or not accepted) falls back to the shared token,
        // which is missing here
        when(request.getHeaders()).thenReturn(Collections.singletonMap(Constants.X_ACCESS_TOKEN, List.of("some-token")));
        when(request.getHttpSession()).thenReturn(mock(HttpSession.class));

        assertThrows(ShenyuException.class, () -> websocketConfigurator.modifyHandshake(sec, request, mock(HandshakeResponse.class)));
        verify(machineAccessPolicy).tryScopedHandshake("some-token", null);
    }

    @Test
    void testCheckOriginAllowedWhenAllowOriginsEmpty() {
        websocketSyncProperties.setAllowOrigins("");
        // empty allowOrigins → delegates to super (always true for any origin)
        assertTrue(websocketConfigurator.checkOrigin("http://any-origin.com"));
    }

    @Test
    void testCheckOriginAllowedWhenAllowOriginsNull() {
        websocketSyncProperties.setAllowOrigins(null);
        assertTrue(websocketConfigurator.checkOrigin("http://any-origin.com"));
    }

    @Test
    void testCheckOriginAllowedWhenOriginMatches() {
        websocketSyncProperties.setAllowOrigins("http://allowed.com;http://other.com");
        assertTrue(websocketConfigurator.checkOrigin("http://allowed.com"));
    }

    @Test
    void testCheckOriginAllowedWhenSecondOriginMatches() {
        websocketSyncProperties.setAllowOrigins("http://first.com;http://second.com");
        assertTrue(websocketConfigurator.checkOrigin("http://second.com"));
    }

    @Test
    void testCheckOriginForbiddenWhenNoMatch() {
        websocketSyncProperties.setAllowOrigins("http://allowed.com;http://other.com");
        assertFalse(websocketConfigurator.checkOrigin("http://forbidden.com"));
    }

    @Test
    void testOnStartupWithPositiveMessageMaxSize() {
        websocketSyncProperties.setMessageMaxSize(65536);
        ServletContext servletContext = mock(ServletContext.class);

        websocketConfigurator.onStartup(servletContext);

        verify(servletContext).setInitParameter(TEXT_BUFFER_SIZE_SERVLET_CONTEXT_INIT_PARAM, "65536");
        verify(servletContext).setInitParameter(BINARY_BUFFER_SIZE_SERVLET_CONTEXT_INIT_PARAM, "65536");
    }

    @Test
    void testOnStartupWithZeroMessageMaxSize() {
        websocketSyncProperties.setMessageMaxSize(0);
        ServletContext servletContext = mock(ServletContext.class);

        websocketConfigurator.onStartup(servletContext);

        // messageMaxSize <= 0 → no setInitParameter calls
        verify(servletContext, org.mockito.Mockito.never())
                .setInitParameter(org.mockito.Mockito.anyString(), org.mockito.Mockito.anyString());
    }

    @Test
    void testOnStartupWithNegativeMessageMaxSize() {
        websocketSyncProperties.setMessageMaxSize(-1);
        ServletContext servletContext = mock(ServletContext.class);

        websocketConfigurator.onStartup(servletContext);

        verify(servletContext, org.mockito.Mockito.never())
                .setInitParameter(org.mockito.Mockito.anyString(), org.mockito.Mockito.anyString());
    }
}

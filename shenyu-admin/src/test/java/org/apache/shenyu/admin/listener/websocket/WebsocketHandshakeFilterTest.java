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
import jakarta.servlet.http.HttpServletResponse;
import org.apache.shenyu.admin.config.properties.WebsocketSyncProperties;
import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.admin.service.MachineAccessPolicy;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.exception.ShenyuException;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.mock.web.MockHttpServletRequest;
import org.springframework.mock.web.MockHttpServletResponse;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class WebsocketHandshakeFilterTest {

    private static final String TOKEN = "websocket-sync-token";

    private WebsocketSyncProperties properties;

    private MachineAccessPolicy machineAccessPolicy;

    private FilterChain chain;

    private WebsocketHandshakeFilter filter;

    @BeforeEach
    void setUp() {
        properties = new WebsocketSyncProperties();
        properties.setToken(TOKEN);
        machineAccessPolicy = mock(MachineAccessPolicy.class);
        chain = mock(FilterChain.class);
        filter = new WebsocketHandshakeFilter(properties, machineAccessPolicy);
    }

    @Test
    void validLegacyHandshakePassesTheFilter() throws Exception {
        MockHttpServletRequest request = handshakeRequest();
        request.addHeader(Constants.X_SHENYU_SYNC_TOKEN, TOKEN);
        MockHttpServletResponse response = new MockHttpServletResponse();

        filter.doFilter(request, response, chain);

        verify(chain).doFilter(request, response);
        assertEquals(HttpServletResponse.SC_OK, response.getStatus());
    }

    @Test
    void nonWebsocketRequestPassesWithoutHandshakeValidation() throws Exception {
        MockHttpServletRequest request = new MockHttpServletRequest("GET", "/websocket");
        MockHttpServletResponse response = new MockHttpServletResponse();

        filter.doFilter(request, response, chain);

        verify(chain).doFilter(request, response);
        verify(machineAccessPolicy, never()).tryScopedHandshake(any(), any());
    }

    @Test
    void otherPathPassesWithoutHandshakeValidation() throws Exception {
        MockHttpServletRequest request = handshakeRequest();
        request.setRequestURI("/other");
        MockHttpServletResponse response = new MockHttpServletResponse();

        filter.doFilter(request, response, chain);

        verify(chain).doFilter(request, response);
        verify(machineAccessPolicy, never()).tryScopedHandshake(any(), any());
    }

    @Test
    void missingNamespaceIdIsRejectedWithBadRequest() throws Exception {
        MockHttpServletRequest request = handshakeRequest();
        request.removeHeader(Constants.SHENYU_NAMESPACE_ID);
        request.addHeader(Constants.X_SHENYU_SYNC_TOKEN, TOKEN);
        MockHttpServletResponse response = new MockHttpServletResponse();

        filter.doFilter(request, response, chain);

        assertRejected(request, response, HttpServletResponse.SC_BAD_REQUEST);
    }

    @Test
    void missingClientPortIsRejectedWithBadRequest() throws Exception {
        MockHttpServletRequest request = handshakeRequest();
        request.removeHeader(Constants.CLIENT_PORT_NAME);
        request.addHeader(Constants.X_SHENYU_SYNC_TOKEN, TOKEN);
        MockHttpServletResponse response = new MockHttpServletResponse();

        filter.doFilter(request, response, chain);

        assertRejected(request, response, HttpServletResponse.SC_BAD_REQUEST);
    }

    @Test
    void missingSyncTokenIsRejectedWithUnauthorized() throws Exception {
        MockHttpServletRequest request = handshakeRequest();
        MockHttpServletResponse response = new MockHttpServletResponse();

        filter.doFilter(request, response, chain);

        assertRejected(request, response, HttpServletResponse.SC_UNAUTHORIZED);
    }

    @Test
    void invalidSyncTokenIsRejectedWithUnauthorized() throws Exception {
        MockHttpServletRequest request = handshakeRequest();
        request.addHeader(Constants.X_SHENYU_SYNC_TOKEN, "invalid-token");
        MockHttpServletResponse response = new MockHttpServletResponse();

        filter.doFilter(request, response, chain);

        assertRejected(request, response, HttpServletResponse.SC_UNAUTHORIZED);
    }

    @Test
    void blankConfiguredTokenIsRejectedWithUnauthorized() throws Exception {
        properties.setToken("");
        MockHttpServletRequest request = handshakeRequest();
        request.addHeader(Constants.X_SHENYU_SYNC_TOKEN, TOKEN);
        MockHttpServletResponse response = new MockHttpServletResponse();

        filter.doFilter(request, response, chain);

        assertRejected(request, response, HttpServletResponse.SC_UNAUTHORIZED);
    }

    @Test
    void scopedHandshakeAcceptedWithoutSharedTokenPasses() throws Exception {
        when(machineAccessPolicy.tryScopedHandshake("scoped-token", "ns-1")).thenReturn(true);
        MockHttpServletRequest request = handshakeRequest();
        request.addHeader(Constants.X_ACCESS_TOKEN, "scoped-token");
        MockHttpServletResponse response = new MockHttpServletResponse();

        filter.doFilter(request, response, chain);

        verify(chain).doFilter(request, response);
        assertEquals(HttpServletResponse.SC_OK, response.getStatus());
    }

    @Test
    void invalidScopedTokenIsRejectedWithUnauthorized() throws Exception {
        when(machineAccessPolicy.tryScopedHandshake("scoped-token", "ns-1"))
                .thenThrow(new ShenyuException("machine auth handshake failed: token is invalid"));
        MockHttpServletRequest request = handshakeRequest();
        request.addHeader(Constants.X_ACCESS_TOKEN, "scoped-token");
        MockHttpServletResponse response = new MockHttpServletResponse();

        filter.doFilter(request, response, chain);

        assertRejected(request, response, HttpServletResponse.SC_UNAUTHORIZED);
    }

    @Test
    void unauthorizedScopedTokenIsRejectedWithForbidden() throws Exception {
        when(machineAccessPolicy.tryScopedHandshake("scoped-token", "ns-1"))
                .thenThrow(new ShenyuAdminException("caller is not a member of namespace ns-1"));
        MockHttpServletRequest request = handshakeRequest();
        request.addHeader(Constants.X_ACCESS_TOKEN, "scoped-token");
        MockHttpServletResponse response = new MockHttpServletResponse();

        filter.doFilter(request, response, chain);

        assertRejected(request, response, HttpServletResponse.SC_FORBIDDEN);
    }

    private MockHttpServletRequest handshakeRequest() {
        MockHttpServletRequest request = new MockHttpServletRequest("GET", "/websocket");
        request.addHeader("Upgrade", "websocket");
        request.addHeader("Connection", "Upgrade");
        request.addHeader(Constants.SHENYU_NAMESPACE_ID, "ns-1");
        request.addHeader(Constants.CLIENT_PORT_NAME, "9195");
        return request;
    }

    private void assertRejected(final MockHttpServletRequest request, final MockHttpServletResponse response, final int status)
            throws Exception {
        assertEquals(status, response.getStatus());
        verify(chain, never()).doFilter(request, response);
    }
}

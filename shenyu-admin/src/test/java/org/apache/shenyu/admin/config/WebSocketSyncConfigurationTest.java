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

package org.apache.shenyu.admin.config;

import org.apache.shenyu.admin.config.properties.WebsocketSyncProperties;
import org.apache.shenyu.admin.listener.websocket.WebsocketHandshakeFilter;
import org.apache.shenyu.admin.service.MachineAccessPolicy;
import org.junit.jupiter.api.Test;
import org.springframework.boot.web.servlet.FilterRegistrationBean;
import org.springframework.core.Ordered;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.mockito.Mockito.mock;

public class WebSocketSyncConfigurationTest {
    
    @Test
    public void testWebsocketDataChangedListener() {
        WebSocketSyncConfiguration websocketListener = new WebSocketSyncConfiguration();
        assertNotNull(websocketListener.websocketDataChangedListener(new WebsocketSyncProperties()));
    }
    
    @Test
    public void testWebsocketCollector() {
        WebSocketSyncConfiguration websocketListener = new WebSocketSyncConfiguration();
        assertNotNull(websocketListener.websocketCollector());
    }
    
    @Test
    public void testServerEndpointExporter() {
        WebSocketSyncConfiguration websocketListener = new WebSocketSyncConfiguration();
        assertNotNull(websocketListener.serverEndpointExporter());
    }

    @Test
    public void testWebsocketHandshakeFilterRegistration() {
        WebSocketSyncConfiguration configuration = new WebSocketSyncConfiguration();
        FilterRegistrationBean<WebsocketHandshakeFilter> registration =
                configuration.websocketHandshakeFilter(new WebsocketSyncProperties(), mock(MachineAccessPolicy.class));
        assertNotNull(registration.getFilter());
        assertEquals(Ordered.HIGHEST_PRECEDENCE, registration.getOrder());
    }
}

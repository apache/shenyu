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

package org.apache.shenyu.springboot.starter.sync.data.websocket;

import org.junit.jupiter.api.Test;
import org.springframework.boot.actuate.endpoint.SecurityContext;
import org.springframework.boot.health.actuate.endpoint.AdditionalHealthEndpointPath;
import org.springframework.boot.health.actuate.endpoint.HealthEndpointGroup;
import org.springframework.boot.health.actuate.endpoint.HttpCodeStatusMapper;
import org.springframework.boot.health.actuate.endpoint.StatusAggregator;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

class WebsocketSyncHealthGroupTest {

    @Test
    void testPreservesAccessPolicyAndEndpointSettings() {
        HealthEndpointGroup delegate = mock(HealthEndpointGroup.class);
        SecurityContext componentsOnly = mock(SecurityContext.class);
        when(delegate.showComponents(componentsOnly)).thenReturn(true);
        SecurityContext withDetails = mock(SecurityContext.class);
        when(delegate.showComponents(withDetails)).thenReturn(true);
        when(delegate.showDetails(withDetails)).thenReturn(true);
        when(delegate.getStatusAggregator()).thenReturn(mock(StatusAggregator.class));
        when(delegate.getHttpCodeStatusMapper()).thenReturn(mock(HttpCodeStatusMapper.class));
        when(delegate.getAdditionalPath()).thenReturn(mock(AdditionalHealthEndpointPath.class));

        WebsocketSyncHealthGroup group = new WebsocketSyncHealthGroup(delegate, true);
        assertTrue(group.showComponents(componentsOnly));
        assertFalse(group.showDetails(componentsOnly));
        assertTrue(group.showDetails(withDetails));
        assertFalse(group.showComponents(SecurityContext.NONE));
        assertFalse(group.showDetails(SecurityContext.NONE));
        assertSame(delegate.getStatusAggregator(), group.getStatusAggregator());
        assertSame(delegate.getHttpCodeStatusMapper(), group.getHttpCodeStatusMapper());
        assertSame(delegate.getAdditionalPath(), group.getAdditionalPath());
    }
}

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

import org.apache.shenyu.common.enums.ReadinessStatusEnum;
import org.apache.shenyu.plugin.sync.data.websocket.WebsocketSyncDataService;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.autoconfigure.EnableAutoConfiguration;
import org.springframework.boot.health.actuate.endpoint.HealthEndpoint;
import org.springframework.boot.health.contributor.Status;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.test.context.bean.override.mockito.MockitoBean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.when;

/**
 * Verify readiness with Boot's default probe membership.
 */
@SpringBootTest(classes = WebsocketSyncHealthConfiguration.class,
        properties = "shenyu.sync.websocket.initial-sync-readiness=true")
@EnableAutoConfiguration
public final class WebsocketSyncHealthConfigurationTest {

    @MockitoBean
    private WebsocketSyncDataService service;

    @Autowired
    private HealthEndpoint healthEndpoint;

    @Test
    void testDefaultReadinessRequiresInitialSync() {
        when(service.getReadinessStatus()).thenReturn(ReadinessStatusEnum.INITIALIZING.getName());
        assertEquals(Status.OUT_OF_SERVICE, healthEndpoint.healthForPath("readiness").getStatus());
        assertEquals(Status.UP, healthEndpoint.healthForPath("liveness").getStatus());
        assertEquals(Status.UP, healthEndpoint.health().getStatus());
        when(service.isInitialSyncReady()).thenReturn(true);
        when(service.getReadinessStatus()).thenReturn(ReadinessStatusEnum.READY.getName());
        assertEquals(Status.UP, healthEndpoint.healthForPath("readiness").getStatus());
    }
}

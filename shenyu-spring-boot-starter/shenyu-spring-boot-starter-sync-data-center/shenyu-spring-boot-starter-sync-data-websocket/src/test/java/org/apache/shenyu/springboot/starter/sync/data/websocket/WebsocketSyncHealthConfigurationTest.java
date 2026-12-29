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
import org.springframework.boot.health.actuate.endpoint.HealthEndpointGroup;
import org.springframework.boot.health.actuate.endpoint.HealthEndpointGroups;
import org.springframework.boot.health.actuate.endpoint.HealthEndpointGroupsPostProcessor;
import org.springframework.boot.health.contributor.HealthIndicator;
import org.springframework.boot.health.contributor.Status;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.test.context.bean.override.mockito.MockitoBean;

import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Verify readiness with Boot's default probe membership.
 */
@SpringBootTest(classes = WebsocketSyncHealthConfiguration.class,
        properties = "shenyu.sync.websocket.initial-sync-readiness=true")
@EnableAutoConfiguration
public final class WebsocketSyncHealthConfigurationTest {

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withUserConfiguration(WebsocketSyncHealthConfiguration.class);

    private final HealthEndpointGroupsPostProcessor processor = new WebsocketSyncHealthConfiguration().websocketSyncHealthGroups();

    @MockitoBean
    private WebsocketSyncDataService probeService;

    @Autowired
    private HealthEndpoint healthEndpoint;

    @Test
    void testDisabledByDefaultWithoutSyncService() {
        runner.run(context -> {
            assertTrue(context.getBeansOfType(HealthIndicator.class).isEmpty());
            assertTrue(context.getBeansOfType(HealthEndpointGroupsPostProcessor.class).isEmpty());
        });
    }

    @Test
    void testIndicatorRechecksReadinessOnEachProbe() {
        WebsocketSyncDataService service = mock(WebsocketSyncDataService.class);
        when(service.isInitialSyncReady()).thenReturn(false, true, false);
        when(service.getReadinessStatus()).thenReturn(ReadinessStatusEnum.INITIALIZING.getName(),
                ReadinessStatusEnum.READY.getName(), ReadinessStatusEnum.READINESS_FAILED.getName());
        runner.withPropertyValues("shenyu.sync.websocket.initial-sync-readiness=true")
                .withBean(WebsocketSyncDataService.class, () -> service)
                .run(context -> {
                    HealthIndicator indicator = context.getBean(HealthIndicator.class);
                    assertEquals(Status.OUT_OF_SERVICE, indicator.health().getStatus());
                    assertEquals(Status.UP, indicator.health().getStatus());
                    assertEquals(Status.OUT_OF_SERVICE, indicator.health().getStatus());
                });
    }

    @Test
    void testMissingReadinessInheritsPrimaryMembership() {
        HealthEndpointGroup primary = mock(HealthEndpointGroup.class);
        when(primary.isMember("db")).thenReturn(true);
        when(primary.isMember("websocketSync")).thenReturn(true);
        HealthEndpointGroups groups = processor.postProcessHealthEndpointGroups(HealthEndpointGroups.of(primary, Map.of()));
        assertTrue(groups.get("readiness").isMember("db"));
        assertTrue(groups.get("readiness").isMember("websocketSync"));
        assertFalse(groups.getPrimary().isMember("websocketSync"));
        assertTrue(groups.getPrimary().isMember("db"));
    }

    @Test
    void testExistingReadinessAndCustomGroupKeepTheirOwnMembers() {
        HealthEndpointGroup primary = mock(HealthEndpointGroup.class);
        HealthEndpointGroup readiness = mock(HealthEndpointGroup.class);
        HealthEndpointGroup custom = mock(HealthEndpointGroup.class);
        when(readiness.isMember("queue")).thenReturn(true);
        when(custom.isMember("websocketSync")).thenReturn(true);
        when(custom.isMember("cache")).thenReturn(true);
        HealthEndpointGroups groups = processor.postProcessHealthEndpointGroups(
                HealthEndpointGroups.of(primary, Map.of("readiness", readiness, "custom", custom)));
        assertTrue(groups.get("readiness").isMember("queue"));
        assertTrue(groups.get("readiness").isMember("websocketSync"));
        assertFalse(groups.get("custom").isMember("websocketSync"));
        assertTrue(groups.get("custom").isMember("cache"));
    }

    @Test
    void testDefaultReadinessRequiresInitialSync() {
        when(probeService.getReadinessStatus()).thenReturn(ReadinessStatusEnum.INITIALIZING.getName());
        assertEquals(Status.OUT_OF_SERVICE, healthEndpoint.healthForPath("readiness").getStatus());
        assertEquals(Status.UP, healthEndpoint.healthForPath("liveness").getStatus());
        assertEquals(Status.UP, healthEndpoint.health().getStatus());
        when(probeService.isInitialSyncReady()).thenReturn(true);
        when(probeService.getReadinessStatus()).thenReturn(ReadinessStatusEnum.READY.getName());
        assertEquals(Status.UP, healthEndpoint.healthForPath("readiness").getStatus());
    }
}

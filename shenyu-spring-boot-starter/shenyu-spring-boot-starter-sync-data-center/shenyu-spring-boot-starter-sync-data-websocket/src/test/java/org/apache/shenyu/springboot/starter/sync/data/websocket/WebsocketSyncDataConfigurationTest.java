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

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.enums.ReadinessStatusEnum;
import org.apache.shenyu.plugin.sync.data.websocket.WebsocketSyncDataService;
import org.apache.shenyu.plugin.sync.data.websocket.config.WebsocketConfig;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.assertj.core.util.Lists;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.autoconfigure.EnableAutoConfiguration;
import org.springframework.boot.health.actuate.endpoint.HealthEndpoint;
import org.springframework.boot.health.contributor.Health;
import org.springframework.boot.health.contributor.HealthIndicator;
import org.springframework.boot.health.contributor.Status;
import org.springframework.boot.availability.AvailabilityChangeEvent;
import org.springframework.boot.availability.ReadinessState;
import org.springframework.context.ApplicationContext;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.test.context.bean.override.mockito.MockitoBean;
import org.springframework.test.context.junit.jupiter.SpringExtension;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.concurrent.atomic.AtomicBoolean;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.is;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;

/**
 * Test case for {@link WebsocketSyncDataConfiguration}.
 */
@ExtendWith(SpringExtension.class)
@SpringBootTest(
        classes = {
                ShenyuConfig.class,
                WebsocketSyncDataConfiguration.class
        },
        webEnvironment = SpringBootTest.WebEnvironment.RANDOM_PORT,
        properties = {
                "shenyu.sync.websocket.urls=ws://localhost:9095/websocket",
                "shenyu.sync.websocket.initial-sync-readiness=true",
                "management.endpoint.health.probes.enabled=true",
                "management.endpoint.health.group.readiness.include=readinessState",
                "management.endpoint.health.group.liveness.include=livenessState"
        })
@EnableAutoConfiguration
@MockitoBean(types = PluginDataSubscriber.class)
public final class WebsocketSyncDataConfigurationTest {

    @Autowired
    private WebsocketConfig websocketConfig;

    @Autowired
    private WebsocketSyncDataService websocketSyncDataService;

    @Autowired
    private HealthEndpoint healthEndpoint;

    @Autowired
    private ApplicationContext applicationContext;

    @Autowired
    private HealthIndicator websocketSyncHealthIndicator;

    @Test
    void testSyncCompletionDoesNotOverrideApplicationReadiness() {
        AtomicBoolean ready = (AtomicBoolean) ReflectionTestUtils.getField(websocketSyncDataService, "initialSyncReady");
        try {
            ready.set(true);
            assertEquals(Status.UP, healthEndpoint.healthForPath("readiness").getStatus());
            AvailabilityChangeEvent.publish(applicationContext, ReadinessState.REFUSING_TRAFFIC);
            assertEquals(Status.OUT_OF_SERVICE, healthEndpoint.healthForPath("readiness").getStatus());
            assertEquals(Status.UP, healthEndpoint.healthForPath("liveness").getStatus());
        } finally {
            ready.set(false);
            AvailabilityChangeEvent.publish(applicationContext, ReadinessState.ACCEPTING_TRAFFIC);
        }
    }

    @Test
    void testUnavailableAdminKeepsReadinessClosedButLivenessUp() {
        assertEquals(Status.OUT_OF_SERVICE, healthEndpoint.healthForPath("readiness").getStatus());
        assertEquals(Status.UP, healthEndpoint.healthForPath("liveness").getStatus());
        assertEquals(Status.UP, healthEndpoint.health().getStatus());
        assertFalse(new WebsocketConfig().isInitialSyncReadiness());
    }

    @Test
    void testReadinessIndicatorEmitsFailureWithReasonCode() {
        assertNotNull(websocketSyncHealthIndicator);
        Health health = websocketSyncHealthIndicator.health();
        assertEquals(Status.OUT_OF_SERVICE, health.getStatus());
        assertEquals(ReadinessStatusEnum.READINESS_FAILED.getName(), health.getDetails().get("status"));
        assertEquals("WEBSOCKET_DISCONNECTED", health.getDetails().get("reasonCode"));
        assertEquals("WEBSOCKET_DISCONNECTED", health.getDetails().get("reason"));
    }

    @Test
    void testReadinessIndicatorEmitsReadyStatus() {
        assertNotNull(websocketSyncHealthIndicator);
        AtomicBoolean ready = (AtomicBoolean) ReflectionTestUtils.getField(websocketSyncDataService, "initialSyncReady");
        try {
            ready.set(true);
            Health health = websocketSyncHealthIndicator.health();
            assertEquals(Status.UP, health.getStatus());
            assertEquals(ReadinessStatusEnum.READY.getName(), health.getDetails().get("status"));
        } finally {
            ready.set(false);
        }
    }
    
    @Test
    public void testWebsocketSyncDataService() {
        assertNotNull(websocketSyncDataService);
    }

    @Test
    public void testWebsocketConfig() {
        assertThat(websocketConfig.getUrls(), is(Lists.newArrayList("ws://localhost:9095/websocket")));
    }
}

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

package org.apache.shenyu.web.configuration;

import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.autoconfigure.availability.ApplicationAvailabilityAutoConfiguration;
import org.springframework.boot.availability.AvailabilityChangeEvent;
import org.springframework.boot.availability.LivenessState;
import org.springframework.boot.availability.ReadinessState;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.context.ApplicationListener;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests for {@link GatewayDrainLifecycle} and {@link GatewayDrainConfiguration}.
 */
public final class GatewayDrainLifecycleTest {

    @BeforeEach
    public void setUp() {
        GatewayRuntimeMetrics.reset();
    }

    @AfterEach
    public void tearDown() {
        GatewayRuntimeMetrics.reset();
    }

    @Test
    public void testDrainLifecyclePhaseAndDrainingTransition() {
        GatewayDrainLifecycle lifecycle = new GatewayDrainLifecycle();

        assertEquals(Integer.MAX_VALUE, lifecycle.getPhase());
        assertTrue(lifecycle.getPhase() > Integer.MAX_VALUE - 1024);
        assertTrue(lifecycle.getPhase() > ShenyuThreadPoolConfiguration.EXECUTOR_SHUTDOWN_PHASE);

        lifecycle.start();
        assertTrue(lifecycle.isRunning());
        assertFalse(GatewayRuntimeMetrics.isDraining());

        GatewayRuntimeMetrics.setTrackingEnabled(true);
        lifecycle.stop();
        assertFalse(lifecycle.isRunning());
        assertTrue(GatewayRuntimeMetrics.isDraining());

        // Repeated stop() remains idempotent.
        lifecycle.stop();
        assertFalse(lifecycle.isRunning());
        assertTrue(GatewayRuntimeMetrics.isDraining());

        lifecycle.start();
        assertTrue(lifecycle.isRunning());
        assertFalse(GatewayRuntimeMetrics.isDraining());
    }

    @Test
    public void testDrainLifecycleDrainsWithoutPublishingDuplicateReadinessEvent() {
        List<AvailabilityChangeEvent<?>> publishedEvents = new ArrayList<>();
        new ApplicationContextRunner()
                .withConfiguration(AutoConfigurations.of(ApplicationAvailabilityAutoConfiguration.class))
                .withUserConfiguration(GatewayDrainConfiguration.class)
                .withInitializer(context -> context.addApplicationListener(
                        (ApplicationListener<AvailabilityChangeEvent<?>>) publishedEvents::add))
                .run(context -> {
                    AvailabilityChangeEvent.publish(context, this, LivenessState.CORRECT);
                    AvailabilityChangeEvent.publish(context, this, ReadinessState.ACCEPTING_TRAFFIC);
                    publishedEvents.clear();

                    GatewayDrainLifecycle lifecycle = context.getBean(GatewayDrainLifecycle.class);
                    assertTrue(lifecycle.isRunning());

                    lifecycle.stop();
                    assertTrue(GatewayRuntimeMetrics.isDraining());
                    assertTrue(publishedEvents.isEmpty(),
                            "Spring Boot WebServerApplicationContext already publishes REFUSING_TRAFFIC on close");
                });
    }
}

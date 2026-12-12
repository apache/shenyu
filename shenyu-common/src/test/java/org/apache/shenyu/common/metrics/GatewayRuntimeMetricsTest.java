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

package org.apache.shenyu.common.metrics;

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests for {@link GatewayRuntimeMetrics}.
 */
public final class GatewayRuntimeMetricsTest {

    @BeforeEach
    public void setUp() {
        GatewayRuntimeMetrics.reset();
    }

    @AfterEach
    public void tearDown() {
        GatewayRuntimeMetrics.reset();
    }

    @Test
    public void testCountersClampAtZeroAndResetClearsState() {
        GatewayRuntimeMetrics.decrementInFlightRequests();
        GatewayRuntimeMetrics.decrementSseStreams();
        GatewayRuntimeMetrics.decrementWebSocketStreams();
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());

        assertFalse(GatewayRuntimeMetrics.isTrackingEnabled());
        GatewayRuntimeMetrics.setTrackingEnabled(true);
        assertTrue(GatewayRuntimeMetrics.isTrackingEnabled());

        GatewayRuntimeMetrics.incrementInFlightRequests();
        GatewayRuntimeMetrics.incrementSseStreams();
        GatewayRuntimeMetrics.incrementWebSocketStreams();
        assertEquals(1L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(1L, GatewayRuntimeMetrics.getActiveSseStreams());
        assertEquals(1L, GatewayRuntimeMetrics.getActiveWebSocketStreams());

        GatewayRuntimeMetrics.decrementInFlightRequests();
        GatewayRuntimeMetrics.decrementSseStreams();
        GatewayRuntimeMetrics.decrementWebSocketStreams();
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());

        GatewayRuntimeMetrics.incrementInFlightRequests();
        GatewayRuntimeMetrics.incrementSseStreams();
        GatewayRuntimeMetrics.incrementWebSocketStreams();
        GatewayRuntimeMetrics.reset();
        assertFalse(GatewayRuntimeMetrics.isTrackingEnabled());
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
    }
}

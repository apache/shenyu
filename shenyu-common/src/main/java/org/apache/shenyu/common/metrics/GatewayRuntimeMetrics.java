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

import java.util.concurrent.atomic.AtomicLong;

/**
 * Lightweight shared runtime counters for bounded gateway request and active stream metrics
 * without coupling data-plane handlers to the metrics exporter backend.
 */
public final class GatewayRuntimeMetrics {

    private static final AtomicLong IN_FLIGHT_REQUESTS = new AtomicLong(0L);

    private static final AtomicLong ACTIVE_SSE_STREAMS = new AtomicLong(0L);

    private static final AtomicLong ACTIVE_WEBSOCKET_STREAMS = new AtomicLong(0L);

    private static volatile boolean trackingEnabled;

    private GatewayRuntimeMetrics() {
    }

    /**
     * Enable or disable data-plane tracking hooks.
     *
     * @param enabled {@code true} when gateway metrics export is active
     */
    public static void setTrackingEnabled(final boolean enabled) {
        trackingEnabled = enabled;
    }

    /**
     * Return whether data-plane tracking hooks are enabled.
     *
     * @return {@code true} when enabled
     */
    public static boolean isTrackingEnabled() {
        return trackingEnabled;
    }

    /**
     * Increment active gateway requests currently executing in the web handler.
     */
    public static void incrementInFlightRequests() {
        IN_FLIGHT_REQUESTS.incrementAndGet();
    }

    /**
     * Decrement active gateway requests, clamping at zero.
     */
    public static void decrementInFlightRequests() {
        decrementClamped(IN_FLIGHT_REQUESTS);
    }

    /**
     * Get active gateway requests currently in flight.
     *
     * @return current in-flight request count
     */
    public static long getInFlightRequests() {
        return IN_FLIGHT_REQUESTS.get();
    }

    /**
     * Increment active SSE streams.
     */
    public static void incrementSseStreams() {
        ACTIVE_SSE_STREAMS.incrementAndGet();
    }

    /**
     * Decrement active SSE streams, clamping at zero.
     */
    public static void decrementSseStreams() {
        decrementClamped(ACTIVE_SSE_STREAMS);
    }

    /**
     * Get active SSE streams.
     *
     * @return current active SSE stream count
     */
    public static long getActiveSseStreams() {
        return ACTIVE_SSE_STREAMS.get();
    }

    /**
     * Increment active proxied WebSocket sessions.
     */
    public static void incrementWebSocketStreams() {
        ACTIVE_WEBSOCKET_STREAMS.incrementAndGet();
    }

    /**
     * Decrement active proxied WebSocket sessions, clamping at zero.
     */
    public static void decrementWebSocketStreams() {
        decrementClamped(ACTIVE_WEBSOCKET_STREAMS);
    }

    /**
     * Get active proxied WebSocket sessions.
     *
     * @return current active WebSocket stream count
     */
    public static long getActiveWebSocketStreams() {
        return ACTIVE_WEBSOCKET_STREAMS.get();
    }

    /**
     * Reset all runtime counters and tracking flag. Intended for tests.
     */
    public static void reset() {
        trackingEnabled = false;
        IN_FLIGHT_REQUESTS.set(0L);
        ACTIVE_SSE_STREAMS.set(0L);
        ACTIVE_WEBSOCKET_STREAMS.set(0L);
    }

    private static void decrementClamped(final AtomicLong counter) {
        counter.updateAndGet(current -> current > 0L ? current - 1L : 0L);
    }
}

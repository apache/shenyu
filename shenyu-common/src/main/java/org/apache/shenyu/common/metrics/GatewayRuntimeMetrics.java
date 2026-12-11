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

import java.util.Collection;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.LongSupplier;

/**
 * Lightweight shared runtime counters, drain state, and thread pool snapshot registry
 * used by data-plane components without coupling them to the metrics exporter backend.
 */
public final class GatewayRuntimeMetrics {

    public static final String SHARED_POOL_NAME = "shared";

    private static final AtomicLong IN_FLIGHT_REQUESTS = new AtomicLong(0L);

    private static final AtomicLong ACTIVE_SSE_STREAMS = new AtomicLong(0L);

    private static final AtomicLong ACTIVE_WEBSOCKET_STREAMS = new AtomicLong(0L);

    private static final AtomicBoolean DRAINING = new AtomicBoolean(false);

    private static final Map<String, ThreadPoolSource> THREAD_POOLS = new ConcurrentHashMap<>();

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
     * Mark this gateway instance as draining.
     */
    public static void beginDraining() {
        DRAINING.set(true);
    }

    /**
     * Mark this gateway instance as serving traffic.
     */
    public static void resumeServing() {
        DRAINING.set(false);
    }

    /**
     * Return whether this gateway instance is draining.
     *
     * @return {@code true} when draining
     */
    public static boolean isDraining() {
        return DRAINING.get();
    }

    /**
     * Register a bounded data-plane thread pool source evaluated lazily on scrape.
     *
     * @param poolName bounded pool label
     * @param activeThreads active thread count supplier
     * @param maxThreads maximum pool size supplier
     * @param queueSize queued task count supplier
     * @param rejectedTotal cumulative rejected task count supplier
     * @return opaque registration handle for race-free unregistration
     */
    public static ThreadPoolRegistration registerThreadPool(final String poolName,
                                                            final LongSupplier activeThreads,
                                                            final LongSupplier maxThreads,
                                                            final LongSupplier queueSize,
                                                            final LongSupplier rejectedTotal) {
        Objects.requireNonNull(poolName, "poolName must not be null");
        if (poolName.isBlank()) {
            throw new IllegalArgumentException("poolName must not be blank");
        }
        ThreadPoolSource source = new ThreadPoolSource(poolName,
                Objects.requireNonNull(activeThreads, "activeThreads must not be null"),
                Objects.requireNonNull(maxThreads, "maxThreads must not be null"),
                Objects.requireNonNull(queueSize, "queueSize must not be null"),
                Objects.requireNonNull(rejectedTotal, "rejectedTotal must not be null"));
        THREAD_POOLS.put(poolName, source);
        return new ThreadPoolRegistration(poolName, source);
    }

    /**
     * Unregister a previously registered thread pool source only if it is still the active registration.
     *
     * @param registration opaque handle returned by {@link #registerThreadPool}
     */
    public static void unregisterThreadPool(final ThreadPoolRegistration registration) {
        if (Objects.nonNull(registration)) {
            registration.unregister();
        }
    }

    /**
     * Capture point-in-time snapshots of all registered data-plane thread pools.
     *
     * @return immutable snapshot collection
     */
    public static Collection<ThreadPoolSnapshot> threadPoolSnapshots() {
        return THREAD_POOLS.values().stream()
                .map(ThreadPoolSource::snapshot)
                .toList();
    }

    /**
     * Reset all runtime counters, tracking flag, drain state, and registered thread pools. Intended for tests.
     */
    public static void reset() {
        trackingEnabled = false;
        IN_FLIGHT_REQUESTS.set(0L);
        ACTIVE_SSE_STREAMS.set(0L);
        ACTIVE_WEBSOCKET_STREAMS.set(0L);
        DRAINING.set(false);
        THREAD_POOLS.clear();
    }

    private static void decrementClamped(final AtomicLong counter) {
        counter.updateAndGet(current -> current > 0L ? current - 1L : 0L);
    }

    /**
     * Opaque handle returned by {@link #registerThreadPool} so callers can unregister
     * only their own entry without evicting a newer overlapping lifecycle registration.
     */
    public static final class ThreadPoolRegistration {

        private final String poolName;

        private final ThreadPoolSource source;

        private ThreadPoolRegistration(final String poolName, final ThreadPoolSource source) {
            this.poolName = poolName;
            this.source = source;
        }

        /**
         * Remove this registration only if it is still the active entry for {@code poolName}.
         */
        public void unregister() {
            THREAD_POOLS.remove(poolName, source);
        }
    }

    private static final class ThreadPoolSource {

        private final String poolName;

        private final LongSupplier activeThreads;

        private final LongSupplier maxThreads;

        private final LongSupplier queueSize;

        private final LongSupplier rejectedTotal;

        private ThreadPoolSource(final String poolName,
                                 final LongSupplier activeThreads,
                                 final LongSupplier maxThreads,
                                 final LongSupplier queueSize,
                                 final LongSupplier rejectedTotal) {
            this.poolName = poolName;
            this.activeThreads = activeThreads;
            this.maxThreads = maxThreads;
            this.queueSize = queueSize;
            this.rejectedTotal = rejectedTotal;
        }

        private ThreadPoolSnapshot snapshot() {
            return new ThreadPoolSnapshot(
                    poolName,
                    activeThreads.getAsLong(),
                    maxThreads.getAsLong(),
                    queueSize.getAsLong(),
                    rejectedTotal.getAsLong());
        }
    }

    /**
     * Immutable point-in-time snapshot of a data-plane thread pool.
     *
     * @param poolName bounded pool label
     * @param activeThreads active worker thread count
     * @param maxThreads configured maximum pool size
     * @param queueSize queued task backlog size
     * @param rejectedTotal cumulative rejected executions
     */
    public record ThreadPoolSnapshot(String poolName,
                                     long activeThreads,
                                     long maxThreads,
                                     long queueSize,
                                     long rejectedTotal) {
    }
}

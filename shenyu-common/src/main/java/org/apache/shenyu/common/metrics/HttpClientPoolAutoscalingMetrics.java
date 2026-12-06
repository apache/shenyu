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
import java.util.EnumMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.LongAdder;
import java.util.function.IntSupplier;
import java.util.function.LongSupplier;

/**
 * Lightweight connection-pool saturation and acquisition outcome metrics registered
 * per configured HTTP client pool name without requiring Micrometer.
 */
public final class HttpClientPoolAutoscalingMetrics {

    private static final Map<String, HttpClientPoolAutoscalingMetrics> REGISTERED = new ConcurrentHashMap<>();

    private final String poolName;

    private final int maxConnections;

    private final int maxPendingAcquires;

    private final Map<String, IntSupplier> poolMetricsSuppliers = new ConcurrentHashMap<>();

    private final Map<Outcome, LongAdder> outcomes = new EnumMap<>(Outcome.class);

    private volatile LongSupplier externalPendingSupplier;

    /**
     * Create pool metrics for one configured HTTP client connection pool.
     *
     * @param poolName bounded pool name
     * @param maxConnections configured maximum connections
     * @param maxPendingAcquires configured pending acquire limit (-1 when unbounded)
     */
    public HttpClientPoolAutoscalingMetrics(final String poolName,
                                            final int maxConnections,
                                            final int maxPendingAcquires) {
        this.poolName = Objects.requireNonNull(poolName, "poolName must not be null");
        this.maxConnections = maxConnections;
        this.maxPendingAcquires = maxPendingAcquires;
        for (Outcome outcome : Outcome.values()) {
            outcomes.put(outcome, new LongAdder());
        }
    }

    /**
     * Publish this pool's metrics to the shared registry.
     */
    public void register() {
        REGISTERED.put(poolName, this);
    }

    /**
     * Remove only this pool instance and its per-endpoint suppliers from the shared registry.
     */
    public void unregister() {
        poolMetricsSuppliers.clear();
        REGISTERED.remove(poolName, this);
    }

    /**
     * Snapshot all currently registered HTTP client pool metrics.
     *
     * @return immutable list of registered pool metrics
     */
    public static Collection<HttpClientPoolAutoscalingMetrics> registered() {
        return List.copyOf(REGISTERED.values());
    }

    /**
     * Register a Reactor Netty per-destination pending-acquire gauge supplier for this pool.
     *
     * @param poolId per-destination pool key
     * @param pendingAcquireSupplier supplier returning {@code ConnectionPoolMetrics.pendingAcquireSize()}
     */
    public void registerPoolMetrics(final String poolId, final IntSupplier pendingAcquireSupplier) {
        if (Objects.nonNull(poolId) && Objects.nonNull(pendingAcquireSupplier)) {
            poolMetricsSuppliers.put(poolId, pendingAcquireSupplier);
        }
    }

    /**
     * Unregister a Reactor Netty per-destination pending-acquire supplier when its sub-pool is evicted.
     *
     * @param poolId per-destination pool key
     */
    public void unregisterPoolMetrics(final String poolId) {
        if (Objects.nonNull(poolId)) {
            poolMetricsSuppliers.remove(poolId);
        }
    }

    /**
     * Attach an external pending-acquire supplier (e.g., Micrometer gauges when {@code pool.metrics=true}).
     *
     * @param supplier pending acquire count supplier
     */
    public void setExternalPendingSupplier(final LongSupplier supplier) {
        this.externalPendingSupplier = supplier;
    }

    /**
     * Record the terminal outcome of a connection acquisition attempt.
     *
     * @param outcome terminal acquisition outcome
     */
    public void recordOutcome(final Outcome outcome) {
        outcomes.get(Objects.requireNonNull(outcome, "outcome must not be null")).increment();
    }

    /**
     * Get the bounded pool name label.
     *
     * @return pool name
     */
    public String getPoolName() {
        return poolName;
    }

    /**
     * Get the configured maximum connections.
     *
     * @return maximum connections
     */
    public int getMaxConnections() {
        return maxConnections;
    }

    /**
     * Get the configured maximum pending acquires.
     *
     * @return maximum pending acquires
     */
    public int getMaxPendingAcquires() {
        return maxPendingAcquires;
    }

    /**
     * Get the current number of connection acquisitions queued inside the connection pool.
     *
     * @return pending acquisition count
     */
    public long getPendingAcquires() {
        LongSupplier external = this.externalPendingSupplier;
        if (Objects.nonNull(external)) {
            return Math.max(0L, external.getAsLong());
        }
        long total = 0L;
        for (IntSupplier supplier : poolMetricsSuppliers.values()) {
            total += Math.max(0, supplier.getAsInt());
        }
        return total;
    }

    /**
     * Get the cumulative acquisition count for an outcome.
     *
     * @param outcome terminal acquisition outcome
     * @return cumulative count
     */
    public long getOutcomeCount(final Outcome outcome) {
        return outcomes.get(Objects.requireNonNull(outcome, "outcome must not be null")).sum();
    }

    /**
     * Bounded terminal outcomes for connection pool acquisitions.
     */
    public enum Outcome {

        SUCCESS,

        TIMEOUT,

        REJECTED,

        CANCELLED,

        ERROR;

        /**
         * Get the lowercase Prometheus label value.
         *
         * @return lowercase label value
         */
        public String labelValue() {
            return name().toLowerCase(Locale.ROOT);
        }
    }
}

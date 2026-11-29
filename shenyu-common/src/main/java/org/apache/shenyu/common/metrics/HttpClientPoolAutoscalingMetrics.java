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
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.LongAdder;

/**
 * Lightweight connection-pool saturation and acquisition outcome metrics registered
 * per configured HTTP client pool name without requiring Micrometer.
 */
public final class HttpClientPoolAutoscalingMetrics {

    private static final Map<String, HttpClientPoolAutoscalingMetrics> REGISTERED = new ConcurrentHashMap<>();

    private final String poolName;

    private final int maxConnections;

    private final int maxPendingAcquires;

    private final AtomicLong pendingAcquires = new AtomicLong(0L);

    private final Map<Outcome, LongAdder> outcomes = new EnumMap<>(Outcome.class);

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
     * Remove only this pool instance from the shared registry.
     */
    public void unregister() {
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
     * Record the start of a connection acquisition attempt.
     */
    public void acquireStarted() {
        pendingAcquires.incrementAndGet();
    }

    /**
     * Record the terminal outcome of a connection acquisition attempt.
     *
     * @param outcome terminal acquisition outcome
     */
    public void acquireFinished(final Outcome outcome) {
        pendingAcquires.updateAndGet(current -> current > 0L ? current - 1L : 0L);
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
     * Get the current number of pending connection acquisitions.
     *
     * @return pending acquisition count
     */
    public long getPendingAcquires() {
        return pendingAcquires.get();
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

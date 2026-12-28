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

import java.util.ArrayList;
import java.util.Collection;
import java.util.EnumMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.atomic.LongAdder;
import java.util.function.IntSupplier;
import java.util.function.LongSupplier;

/**
 * Lightweight connection-pool saturation and acquisition outcome metrics registered
 * per configured HTTP client pool name without requiring Micrometer.
 */
public final class HttpClientPoolAutoscalingMetrics {

    private static final String OUTCOME_NON_NULL_MESSAGE = "outcome must not be null";

    private static final Map<String, PoolGroup> REGISTERED = new ConcurrentHashMap<>();

    private final String poolName;

    private final int maxConnections;

    private final int maxPendingAcquires;

    private final Map<String, IntSupplier> poolMetricsSuppliers = new ConcurrentHashMap<>();

    private final Map<Outcome, LongAdder> outcomes = createOutcomeCounters();

    private volatile PoolGroup attachedGroup;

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
        Objects.requireNonNull(poolName, "poolName must not be null");
        if (poolName.isBlank()) {
            throw new IllegalArgumentException("poolName must not be blank");
        }
        this.poolName = poolName;
        this.maxConnections = maxConnections;
        this.maxPendingAcquires = maxPendingAcquires;
    }

    /**
     * Publish this pool's metrics to the shared registry without evicting same-named active pools.
     */
    public void register() {
        REGISTERED.compute(poolName, (ignored, group) -> {
            PoolGroup target = Objects.nonNull(group) ? group : new PoolGroup();
            synchronized (this) {
                target.add(this);
                if (attachedGroup != target) {
                    attachedGroup = target;
                    target.seedOutcomes(outcomes);
                }
            }
            return target;
        });
    }

    /**
     * Remove only this pool instance and its per-endpoint suppliers from the shared registry.
     */
    public void unregister() {
        poolMetricsSuppliers.clear();
        REGISTERED.computeIfPresent(poolName, (ignored, group) -> group.retire(this) ? null : group);
    }

    /**
     * Snapshot all currently registered HTTP client pool metrics.
     *
     * @return immutable list of registered pool metrics
     */
    public static Collection<HttpClientPoolAutoscalingMetrics> registered() {
        List<HttpClientPoolAutoscalingMetrics> result = new ArrayList<>();
        REGISTERED.values().forEach(group -> group.copyActiveInto(result));
        return List.copyOf(result);
    }

    /**
     * Aggregate registered HTTP client pools by bounded pool name for metric export.
     *
     * @return immutable snapshots keyed by unique pool name
     */
    public static Collection<PoolSnapshot> snapshots() {
        List<PoolSnapshot> result = new ArrayList<>();
        REGISTERED.forEach((name, group) -> {
            SnapshotInputs inputs = group.snapshotInputs();
            if (Objects.nonNull(inputs)) {
                result.add(aggregatePools(name, inputs));
            }
        });
        return List.copyOf(result);
    }

    private static PoolSnapshot aggregatePools(final String poolName,
                                               final SnapshotInputs inputs) {
        long pending = 0L;
        long maxConn = 0L;
        long maxPending = 0L;
        boolean unboundedPending = false;
        boolean externalSampled = false;
        Map<Outcome, Long> counts = inputs.groupOutcomes();
        for (HttpClientPoolAutoscalingMetrics pool : inputs.activePools()) {
            // Metered providers share one Micrometer gauge sum per pool name; sample externalPendingSupplier once.
            LongSupplier external = pool.externalPendingSupplier;
            if (Objects.nonNull(external)) {
                if (!externalSampled) {
                    pending += Math.max(0L, external.getAsLong());
                    externalSampled = true;
                }
            } else {
                pending += pool.getPendingAcquires();
            }
            maxConn += Math.max(0, pool.getMaxConnections());
            if (pool.getMaxPendingAcquires() < 0) {
                unboundedPending = true;
            } else if (!unboundedPending) {
                maxPending += pool.getMaxPendingAcquires();
            }
        }
        return new PoolSnapshot(
                poolName,
                pending,
                maxConn,
                unboundedPending ? -1L : maxPending,
                Map.copyOf(counts));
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
        Objects.requireNonNull(outcome, OUTCOME_NON_NULL_MESSAGE);
        PoolGroup group;
        synchronized (this) {
            outcomes.get(outcome).increment();
            group = attachedGroup;
        }
        if (Objects.nonNull(group)) {
            group.recordOutcome(outcome);
        }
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
        return outcomes.get(Objects.requireNonNull(outcome, OUTCOME_NON_NULL_MESSAGE)).sum();
    }

    private static Map<Outcome, LongAdder> createOutcomeCounters() {
        Map<Outcome, LongAdder> counters = new EnumMap<>(Outcome.class);
        for (Outcome outcome : Outcome.values()) {
            counters.put(outcome, new LongAdder());
        }
        return counters;
    }

    /**
     * Aggregated immutable snapshot for a bounded HTTP client pool name.
     *
     * @param poolName bounded pool label
     * @param pendingAcquires current queued acquisitions
     * @param maxConnections configured maximum connections
     * @param maxPendingAcquires configured maximum pending acquires (-1 when unbounded)
     * @param outcomeCounts immutable outcome totals keyed by {@link Outcome}
     */
    public record PoolSnapshot(String poolName,
                               long pendingAcquires,
                               long maxConnections,
                               long maxPendingAcquires,
                               Map<Outcome, Long> outcomeCounts) {

        /**
         * Get the aggregated count for a terminal outcome.
         *
         * @param outcome terminal acquisition outcome
         * @return cumulative count
         */
        public long outcomeCount(final Outcome outcome) {
            return outcomeCounts.getOrDefault(Objects.requireNonNull(outcome, OUTCOME_NON_NULL_MESSAGE), 0L);
        }
    }

    private record SnapshotInputs(List<HttpClientPoolAutoscalingMetrics> activePools,
                                  Map<Outcome, Long> groupOutcomes) {
    }

    private static final class PoolGroup {

        private final Set<HttpClientPoolAutoscalingMetrics> active = ConcurrentHashMap.newKeySet();

        private final Map<Outcome, LongAdder> groupOutcomes = createOutcomeCounters();

        private synchronized void add(final HttpClientPoolAutoscalingMetrics pool) {
            active.add(pool);
        }

        private void seedOutcomes(final Map<Outcome, LongAdder> poolOutcomes) {
            for (Outcome outcome : Outcome.values()) {
                long existing = poolOutcomes.get(outcome).sum();
                if (existing > 0L) {
                    groupOutcomes.get(outcome).add(existing);
                }
            }
        }

        private void recordOutcome(final Outcome outcome) {
            groupOutcomes.get(outcome).increment();
        }

        private synchronized boolean retire(final HttpClientPoolAutoscalingMetrics pool) {
            active.remove(pool);
            return active.isEmpty();
        }

        private synchronized void copyActiveInto(final Collection<HttpClientPoolAutoscalingMetrics> target) {
            target.addAll(active);
        }

        private synchronized SnapshotInputs snapshotInputs() {
            if (active.isEmpty()) {
                return null;
            }
            Map<Outcome, Long> totals = new EnumMap<>(Outcome.class);
            for (Outcome outcome : Outcome.values()) {
                totals.put(outcome, groupOutcomes.get(outcome).sum());
            }
            return new SnapshotInputs(List.copyOf(active), totals);
        }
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

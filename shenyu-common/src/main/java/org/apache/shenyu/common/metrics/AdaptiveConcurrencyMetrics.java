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
import java.util.Comparator;
import java.util.List;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.Supplier;

/**
 * Live, dependency-free adaptive upstream concurrency snapshots with bounded label cardinality.
 *
 * <p>Mirrors {@link AgentAdmissionMetrics} so {@code shenyu-plugin-base} can publish limiter state
 * without introducing Prometheus dependencies or circular module links.</p>
 */
public final class AdaptiveConcurrencyMetrics implements AutoCloseable {

    /**
     * Maximum number of distinct group labels exported individually on scrape.
     * Any excess groups are aggregated into {@link #OVERFLOW_GROUP}.
     */
    public static final int MAX_EXPORTED_GROUPS = 64;

    /**
     * Fixed fallback label used when active groups exceed {@link #MAX_EXPORTED_GROUPS}.
     */
    public static final String OVERFLOW_GROUP = "__overflow__";

    private static final String IMPLICIT_RULE_GROUP_PREFIX = "rule:";

    private static final Comparator<Snapshot> GROUP_ORDER = Comparator
            .comparing((Snapshot snapshot) -> snapshot.group().startsWith(IMPLICIT_RULE_GROUP_PREFIX))
            .thenComparing(Snapshot::group);

    private static final Set<AdaptiveConcurrencyMetrics> SOURCES = ConcurrentHashMap.newKeySet();

    private final Supplier<List<Snapshot>> source;

    private AdaptiveConcurrencyMetrics(final Supplier<List<Snapshot>> source) {
        this.source = source;
    }

    /**
     * Register a live snapshot source owned by a concurrency registry.
     *
     * @param source snapshot supplier
     * @return registration removed on {@link #close()}
     */
    public static AdaptiveConcurrencyMetrics register(final Supplier<List<Snapshot>> source) {
        AdaptiveConcurrencyMetrics registration = new AdaptiveConcurrencyMetrics(source);
        SOURCES.add(registration);
        return registration;
    }

    /**
     * Collect bounded snapshots across all registered sources.
     *
     * @return immutable list of at most {@code MAX_EXPORTED_GROUPS + 1} snapshots
     */
    public static List<Snapshot> snapshots() {
        List<Snapshot> all = SOURCES.stream()
                .flatMap(registration -> {
                    try {
                        return registration.source.get().stream();
                    } catch (RuntimeException ignored) {
                        return java.util.stream.Stream.empty();
                    }
                })
                .sorted(GROUP_ORDER)
                .toList();
        return boundCardinality(all, MAX_EXPORTED_GROUPS);
    }

    /**
     * Bound snapshot cardinality to at most {@code maxGroups} explicit groups plus one overflow bucket.
     *
     * @param snapshots snapshots to bound (explicitly named groups are prioritized ahead of implicit {@code rule:} groups)
     * @param maxGroups maximum distinct group names to retain
     * @return bounded list
     */
    public static List<Snapshot> boundCardinality(final List<Snapshot> snapshots, final int maxGroups) {
        List<Snapshot> ordered = snapshots.stream().sorted(GROUP_ORDER).toList();
        if (ordered.size() <= maxGroups) {
            return ordered;
        }
        List<Snapshot> bounded = new ArrayList<>(maxGroups + 1);
        bounded.addAll(ordered.subList(0, maxGroups));
        bounded.add(aggregateOverflow(ordered.subList(maxGroups, ordered.size())));
        return List.copyOf(bounded);
    }

    private static Snapshot aggregateOverflow(final List<Snapshot> overflow) {
        int limit = 0;
        int inFlight = 0;
        long baseRttSum = 0L;
        int baseRttCount = 0;
        long admitted = 0L;
        long rejected = 0L;
        long wouldReject = 0L;
        long increases = 0L;
        long decreases = 0L;
        for (Snapshot item : overflow) {
            limit += item.limit();
            inFlight += item.inFlight();
            if (item.baseRttNanos() > 0L) {
                baseRttSum += item.baseRttNanos();
                baseRttCount++;
            }
            admitted += item.admitted();
            rejected += item.rejected();
            wouldReject += item.wouldReject();
            increases += item.increases();
            decreases += item.decreases();
        }
        long avgBaseRtt = baseRttCount == 0 ? 0L : baseRttSum / baseRttCount;
        return new Snapshot(OVERFLOW_GROUP, limit, inFlight, avgBaseRtt, admitted, rejected,
                wouldReject, increases, decreases);
    }

    @Override
    public void close() {
        SOURCES.remove(this);
    }

    /**
     * Immutable point-in-time state for one adaptive concurrency group.
     *
     * @param group bounded group label
     * @param limit current dynamic concurrency limit
     * @param inFlight current admitted in-flight count
     * @param baseRttNanos current baseline minimum RTT in nanoseconds (0 when cold)
     * @param admitted total admitted attempts
     * @param rejected total attempts rejected in enforcement mode
     * @param wouldReject total attempts that exceeded limit in observation mode
     * @param increases total upward limit adjustments
     * @param decreases total downward limit adjustments
     */
    public record Snapshot(
            String group,
            int limit,
            int inFlight,
            long baseRttNanos,
            long admitted,
            long rejected,
            long wouldReject,
            long increases,
            long decreases) {
    }
}

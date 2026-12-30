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
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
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
     * Maximum number of distinct rule labels exported individually on scrape.
     * Any excess rules are aggregated into {@link #OVERFLOW_RULE}.
     */
    public static final int MAX_EXPORTED_RULES = 64;

    /**
     * Fixed fallback label used when active rules exceed {@link #MAX_EXPORTED_RULES}.
     */
    public static final String OVERFLOW_RULE = "__overflow__";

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
     * @return immutable list of at most {@code MAX_EXPORTED_RULES + 1} snapshots
     */
    public static List<Snapshot> snapshots() {
        List<Snapshot> all = new ArrayList<>();
        for (AdaptiveConcurrencyMetrics registration : SOURCES) {
            try {
                List<Snapshot> supplied = registration.source.get();
                if (Objects.nonNull(supplied)) {
                    all.addAll(supplied);
                }
            } catch (RuntimeException ignored) {
                // Skip failing snapshot source so other live rules remain observable.
            }
        }
        return boundCardinality(all, MAX_EXPORTED_RULES);
    }

    /**
     * Aggregate snapshots by distinct rule label and bound cardinality to at most
     * {@code maxRules} individual rules plus one overflow bucket.
     *
     * <p>Duplicate rule labels from multiple sources are merged before truncation so a single
     * rule is never split across individual and overflow entries. Any snapshot with a null label
     * or {@link #OVERFLOW_RULE} is routed directly into the single overflow bucket.</p>
     *
     * @param snapshots snapshots to merge and bound
     * @param maxRules maximum distinct rule labels to retain individually
     * @return immutable, deterministically ordered bounded list
     */
    public static List<Snapshot> boundCardinality(final List<Snapshot> snapshots, final int maxRules) {
        if (Objects.isNull(snapshots) || snapshots.isEmpty()) {
            return List.of();
        }
        Map<String, List<Snapshot>> byRule = new TreeMap<>();
        List<Snapshot> overflowItems = new ArrayList<>();
        for (Snapshot snapshot : snapshots) {
            if (Objects.isNull(snapshot)) {
                continue;
            }
            if (Objects.isNull(snapshot.rule()) || OVERFLOW_RULE.equals(snapshot.rule())) {
                overflowItems.add(snapshot);
            } else {
                byRule.computeIfAbsent(snapshot.rule(), ignored -> new ArrayList<>()).add(snapshot);
            }
        }
        int limit = Math.max(0, maxRules);
        List<Snapshot> bounded = new ArrayList<>(Math.min(byRule.size(), limit) + 1);
        int retained = 0;
        for (Map.Entry<String, List<Snapshot>> entry : byRule.entrySet()) {
            if (retained < limit) {
                bounded.add(aggregate(entry.getKey(), entry.getValue()));
                retained++;
            } else {
                overflowItems.addAll(entry.getValue());
            }
        }
        if (!overflowItems.isEmpty()) {
            bounded.add(aggregate(OVERFLOW_RULE, overflowItems));
        }
        return List.copyOf(bounded);
    }

    private static Snapshot aggregate(final String rule, final List<Snapshot> items) {
        if (items.size() == 1 && rule.equals(items.get(0).rule())) {
            return items.get(0);
        }
        int limit = 0;
        int inFlight = 0;
        long baseRttSum = 0L;
        int baseRttCount = 0;
        long admitted = 0L;
        long rejected = 0L;
        long wouldReject = 0L;
        long increases = 0L;
        long decreases = 0L;
        for (Snapshot item : items) {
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
        return new Snapshot(rule, limit, inFlight, avgBaseRtt, admitted, rejected,
                wouldReject, increases, decreases);
    }

    @Override
    public void close() {
        SOURCES.remove(this);
    }

    /**
     * Immutable point-in-time state for one adaptive concurrency rule.
     *
     * @param rule bounded rule label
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
            String rule,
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

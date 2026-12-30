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

package org.apache.shenyu.loadbalancer.cache;

import com.google.common.collect.Maps;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.common.concurrent.ShenyuThreadFactory;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.MapUtils;
import org.apache.shenyu.common.utils.UpstreamCheckUtils;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.CancellationException;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.Executor;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.concurrent.ThreadFactory;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.Consumer;
import java.util.stream.Collectors;

/**
 * Health check manager for upstream servers.
 */
public final class UpstreamCheckTask implements Runnable {

    /**
     * logger.
     */
    private static final Logger LOG = LoggerFactory.getLogger(UpstreamCheckTask.class);

    private static final int FINGERPRINT_MULTIPLIER = 31;

    private final Map<String, List<Upstream>> healthyUpstream = Maps.newConcurrentMap();

    private final Map<String, List<Upstream>> unhealthyUpstream = Maps.newConcurrentMap();

    /**
     * Read-only snapshots of {@link #healthyUpstream}, re-published inside {@link #lock}
     * on every structural or health-state change. Request-path readers take the snapshot
     * reference directly, so routing lookups no longer copy the whole healthy list per
     * request while writers own the (bounded, low-frequency) copy cost.
     */
    private final Map<String, List<Upstream>> healthySnapshot = Maps.newConcurrentMap();

    private final Object lock = new Object();

    private final Consumer<String> healthyUpstreamChanged;

    private final Set<String> dirtySelectors = new HashSet<>();

    private int updateDepth;

    private final AtomicBoolean checkStarted = new AtomicBoolean(false);

    // Only the thread that acquired checkStarted can submit or await this round's futures.
    private final List<CompletableFuture<ProbeResult>> futures = new ArrayList<>();

    private final int checkInterval;

    private Executor executor;

    private int poolSize;

    private int checkTimeout = 3000;

    private int healthyThreshold = 1;

    private int unhealthyThreshold = 1;

    private volatile long lastRoundDurationMillis;

    private volatile int lastRoundSubmittedChecks;

    private volatile int lastRoundPendingChecks;

    private volatile long lastRoundMaxEndpointLatencyMillis;

    private volatile long lastRoundOldestHealthStateMillis;

    private volatile long lastRoundCompletedAtMillis;

    private final AtomicLong totalRounds = new AtomicLong();

    private final AtomicLong totalSubmittedChecks = new AtomicLong();

    private final AtomicLong totalEndpointLatencyMillis = new AtomicLong();
    
    /**
     * Instantiates a new Upstream check task.
     *
     * @param checkInterval the check interval
     */
    public UpstreamCheckTask(final int checkInterval) {
        this(checkInterval, selectorId -> { });
    }

    UpstreamCheckTask(final int checkInterval, final Consumer<String> healthyUpstreamChanged) {
        this.checkInterval = checkInterval;
        this.healthyUpstreamChanged = healthyUpstreamChanged;
    }
    
    /**
     * get checkStarted.
     *
     * @return checkStarted check started
     */
    public AtomicBoolean getCheckStarted() {
        return checkStarted;
    }
    
    /**
     * Schedule health check task.
     */
    public void schedule() {
        // executor for health check
        ThreadFactory healthCheckFactory = ShenyuThreadFactory.create("upstream-health-check", true);
        new ScheduledThreadPoolExecutor(1, healthCheckFactory)
                .scheduleWithFixedDelay(this, 3000, checkInterval, TimeUnit.MILLISECONDS);

        // executor for async request, avoid request block health check thread
        ThreadFactory requestFactory = ShenyuThreadFactory.create("upstream-health-check-request", true);
        executor = new ScheduledThreadPoolExecutor(poolSize, requestFactory);
    }
    
    /**
     * Set check timeout.
     *
     * @param checkTimeout milliseconds
     */
    public void setCheckTimeout(final int checkTimeout) {
        this.checkTimeout = checkTimeout;
    }

    /**
     * get checkThreadPoolSize.
     *
     * @return checkThreadPoolSize
     */
    public int getPoolSize() {
        return poolSize;
    }

    /**
     * set checkThreadPoolSize.
     *
     * @param poolSize checkThreadPoolSize
     */
    public void setPoolSize(final int poolSize) {
        this.poolSize = poolSize;
    }

    /**
     * Set healthy threshold.
     *
     * @param healthyThreshold healthy threshold
     */
    public void setHealthyThreshold(final int healthyThreshold) {
        this.healthyThreshold = healthyThreshold;
    }
    
    /**
     * Set unhealthy threshold.
     *
     * @param unhealthyThreshold unhealthy threshold
     */
    public void setUnhealthyThreshold(final int unhealthyThreshold) {
        this.unhealthyThreshold = unhealthyThreshold;
    }

    @Override
    public void run() {
        healthCheck();
    }

    private void healthCheck() {
        final long startNanos = System.nanoTime();
        // Per-round scratch counters. maxEndpointLatencyMillis is mutated by the async probe
        // tasks running on the executor, so it stays an AtomicLong captured by the lambdas.
        final AtomicLong maxEndpointLatencyMillis = new AtomicLong();
        int submitted = 0;
        int pendingAtWait = 0;
        try {
            if (tryStartHealthCheck()) {
                try {
                    submitted = doHealthCheck(maxEndpointLatencyMillis);
                    pendingAtWait = countPendingFutures();
                    // Wait outside the publication lock. The batch applies only results whose
                    // selector configuration fingerprint still matches the probe snapshot.
                    applyResults(waitFinish());
                } finally {
                    futures.clear();
                    finishHealthCheck();
                }
            }
        } catch (Exception e) {
            LOG.error("[Health Check] Meet problem: ", e);
        } finally {
            recordRoundMetrics(startNanos, submitted, pendingAtWait, maxEndpointLatencyMillis.get());
        }
    }

    private int countPendingFutures() {
        int pending = 0;
        for (CompletableFuture<ProbeResult> future : futures) {
            if (!future.isDone()) {
                pending++;
            }
        }
        return pending;
    }

    private void recordRoundMetrics(final long startNanos, final int submitted, final int pendingAtWait,
                                    final long maxEndpointLatencyMillis) {
        final long durationMillis = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - startNanos);
        final long oldestHealthStateMillis = computeOldestHealthStateMillis();
        final long completedAtMillis = System.currentTimeMillis();
        this.lastRoundDurationMillis = durationMillis;
        this.lastRoundSubmittedChecks = submitted;
        this.lastRoundPendingChecks = pendingAtWait;
        this.lastRoundMaxEndpointLatencyMillis = maxEndpointLatencyMillis;
        this.lastRoundOldestHealthStateMillis = oldestHealthStateMillis;
        this.lastRoundCompletedAtMillis = completedAtMillis;
        totalRounds.incrementAndGet();
        totalSubmittedChecks.addAndGet(submitted);
        if (LOG.isDebugEnabled()) {
            LOG.debug("[Health Check] round summary: durationMs={}, submitted={}, pendingAtWait={}, "
                            + "maxEndpointLatencyMs={}, oldestHealthStateMs={}, healthySelectors={}, unhealthySelectors={}",
                    durationMillis, submitted, pendingAtWait, maxEndpointLatencyMillis, oldestHealthStateMillis,
                    healthyUpstream.size(), unhealthyUpstream.size());
        }
    }

    private long computeOldestHealthStateMillis() {
        final long now = System.currentTimeMillis();
        long oldest = 0L;
        for (List<Upstream> bucket : healthyUpstream.values()) {
            for (Upstream upstream : bucket) {
                // Skip never-measured upstreams: lastHealthTimestamp defaults to 0 for entries that
                // were registered but not probed yet, or whose health check is disabled while already
                // healthy. Without this guard now - 0 would report an epoch-sized (since 1970) age and
                // permanently dominate the metric.
                final long timestamp = upstream.getLastHealthTimestamp();
                if (timestamp > 0) {
                    final long age = now - timestamp;
                    if (age > oldest) {
                        oldest = age;
                    }
                }
            }
        }
        for (List<Upstream> bucket : unhealthyUpstream.values()) {
            for (Upstream upstream : bucket) {
                final long timestamp = upstream.getLastUnhealthyTimestamp();
                if (timestamp > 0) {
                    final long age = now - timestamp;
                    if (age > oldest) {
                        oldest = age;
                    }
                }
            }
        }
        return oldest;
    }

    private int doHealthCheck(final AtomicLong maxEndpointLatencyMillis) {
        final List<ProbeTarget> targets = captureSnapshot();
        for (ProbeTarget target : targets) {
            futures.add(submitCheck(target, maxEndpointLatencyMillis));
        }
        return targets.size();
    }

    private List<ProbeTarget> captureSnapshot() {
        synchronized (lock) {
            final List<ProbeTarget> targets = new ArrayList<>();
            final Set<String> selectors = new HashSet<>(healthyUpstream.keySet());
            selectors.addAll(unhealthyUpstream.keySet());
            for (String selectorId : selectors) {
                final long fingerprint = fingerprintOf(selectorId);
                appendTargets(targets, selectorId, fingerprint, healthyUpstream.getOrDefault(selectorId, List.of()));
                appendTargets(targets, selectorId, fingerprint, unhealthyUpstream.getOrDefault(selectorId, List.of()));
            }
            return targets;
        }
    }

    private void appendTargets(final List<ProbeTarget> targets, final String selectorId, final long fingerprint, final List<Upstream> pool) {
        for (Upstream upstream : pool) {
            targets.add(new ProbeTarget(selectorId, fingerprint, upstream, upstream.getUrl(), upstream.isHealthCheckEnabled()));
        }
    }

    private long fingerprintOf(final String selectorId) {
        return FINGERPRINT_MULTIPLIER * poolFingerprint(healthyUpstream.getOrDefault(selectorId, List.of()))
                + poolFingerprint(unhealthyUpstream.getOrDefault(selectorId, List.of()));
    }

    private long poolFingerprint(final List<Upstream> pool) {
        long fingerprint = 1L;
        for (Upstream upstream : pool) {
            fingerprint = FINGERPRINT_MULTIPLIER * fingerprint + configHashOf(upstream);
        }
        return fingerprint;
    }

    private long configHashOf(final Upstream upstream) {
        // Include the instance as well as its logical identity: a replacement may have the same address.
        // Exclude measured health, timestamps, request/latency counters and derived caches; none is a configuration change.
        long hash = System.identityHashCode(upstream);
        hash = FINGERPRINT_MULTIPLIER * hash + upstream.hashCode();
        hash = FINGERPRINT_MULTIPLIER * hash + Boolean.hashCode(upstream.isHealthCheckEnabled());
        hash = FINGERPRINT_MULTIPLIER * hash + upstream.getWeight();
        hash = FINGERPRINT_MULTIPLIER * hash + upstream.getWarmup();
        hash = FINGERPRINT_MULTIPLIER * hash + Boolean.hashCode(upstream.isStatus());
        hash = FINGERPRINT_MULTIPLIER * hash + Boolean.hashCode(upstream.isGray());
        hash = FINGERPRINT_MULTIPLIER * hash + Boolean.hashCode(upstream.isDraining());
        hash = FINGERPRINT_MULTIPLIER * hash + Boolean.hashCode(upstream.isReady());
        hash = FINGERPRINT_MULTIPLIER * hash + Objects.hashCode(upstream.getMetadata());
        return FINGERPRINT_MULTIPLIER * hash + Objects.hashCode(upstream.getLabels());
    }

    private ProbeResult probe(final ProbeTarget target, final AtomicLong maxEndpointLatencyMillis) {
        final long probeStart = System.nanoTime();
        boolean pass;
        try {
            pass = UpstreamCheckUtils.checkUrl(target.url(), checkTimeout);
        } catch (RuntimeException e) {
            // A malformed endpoint is an unsuccessful probe, not an unsuccessful round: checkUrl returns
            // false for malformed URLs rather than throwing, so treat any unexpected failure as a failed probe
            // so unhealthy endpoints can still be evicted.
            LOG.error("[Health Check] Selector [{}] upstream {} could not be probed.", target.selectorId(), target.url(), e);
            pass = false;
        } finally {
            final long latencyMillis = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - probeStart);
            maxEndpointLatencyMillis.accumulateAndGet(latencyMillis, Math::max);
            totalEndpointLatencyMillis.addAndGet(latencyMillis);
        }
        return new ProbeResult(target, pass, System.currentTimeMillis());
    }

    private CompletableFuture<ProbeResult> submitCheck(final ProbeTarget target, final AtomicLong maxEndpointLatencyMillis) {
        if (!target.checkEnabled()) {
            return CompletableFuture.completedFuture(new ProbeResult(target, true, System.currentTimeMillis()));
        }
        return CompletableFuture.supplyAsync(() -> probe(target, maxEndpointLatencyMillis), executor)
                .exceptionally(ex -> {
                    LOG.error("[Health Check] Selector [{}] upstream {} health check failed to complete.", target.selectorId(), target.url(), ex);
                    return null;
                });
    }

    private boolean tryStartHealthCheck() {
        return checkStarted.compareAndSet(false, true);
    }

    /**
     * Await the results of the current round without holding the lock.
     *
     * <p>Each future is awaited on its own, so one failed or cancelled probe does not hide the
     * results of the others, and the caller always clears the round bookkeeping afterwards.
     *
     * @return the completed probe results, in submission order
     */
    private List<ProbeResult> waitFinish() {
        final List<ProbeResult> results = new ArrayList<>(futures.size());
        for (CompletableFuture<ProbeResult> future : futures) {
            final ProbeResult result = await(future);
            if (Objects.nonNull(result)) {
                results.add(result);
            } else if (Thread.currentThread().isInterrupted()) {
                LOG.warn("[Health Check] Interrupted while awaiting probe results, abandoning this round.");
                break;
            }
        }
        return results;
    }

    private ProbeResult await(final CompletableFuture<ProbeResult> future) {
        try {
            return future.get();
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            return null;
        } catch (CancellationException | ExecutionException e) {
            // Probes complete with null instead of exceptionally, so this only covers a future
            // that was cancelled or rejected before running. Skip it and keep applying the rest.
            LOG.error("[Health Check] A probe did not complete, skipping its result for this round.", e);
            return null;
        }
    }

    /**
     * Apply the results of a round under the lock, dropping the ones whose selector configuration
     * changed while they were in flight.
     *
     * <p>A configuration update reconciles the pools itself, based on the state it found, so
     * applying a result captured before that update could reintroduce a removed or drained target,
     * undo a replacement, or override a {@code healthCheckEnabled} change. Such results are
     * discarded and the next round probes the new configuration.
     *
     * <p>The current fingerprint of a selector is read once, before its first result is applied:
     * applying a result moves endpoints between pools, which changes the fingerprint but not the
     * configuration the round is being compared against. Holding the lock here is bounded by the
     * number of results — no network work happens inside it.
     *
     * @param results the completed probe results
     */
    private void applyResults(final List<ProbeResult> results) {
        if (results.isEmpty()) {
            return;
        }
        withBatch(() -> {
            final Map<String, Long> fingerprints = new HashMap<>();
            for (ProbeResult result : results) {
                final ProbeTarget target = result.target();
                final long current = fingerprints.computeIfAbsent(target.selectorId(), this::fingerprintOf);
                if (current != target.fingerprint()) {
                    LOG.debug("[Health Check] Selector [{}] changed while its probe was in flight, "
                            + "discarding the result for {}.", target.selectorId(), target.url());
                    continue;
                }
                applyResult(result);
            }
        });
    }

    private void applyResult(final ProbeResult result) {
        final ProbeTarget target = result.target();
        final Upstream upstream = target.upstream();
        final long observedAt = result.observedAtMillis();
        if (!target.checkEnabled()) {
            if (!upstream.isHealthy()) {
                upstream.setHealthy(true);
                upstream.setLastHealthTimestamp(observedAt);
            }
        } else if (result.passed()) {
            if (upstream.isHealthy()) {
                upstream.setLastHealthTimestamp(observedAt);
            } else if (observedAt - upstream.getLastUnhealthyTimestamp() >= (long) checkInterval * healthyThreshold) {
                upstream.setHealthy(true);
                upstream.setLastHealthTimestamp(observedAt);
                LOG.info("[Health Check] Selector [{}] upstream {} health check passed, server is back online.", target.selectorId(), target.url());
            }
        } else if (!upstream.isHealthy()) {
            upstream.setLastUnhealthyTimestamp(observedAt);
        } else if (observedAt - upstream.getLastHealthTimestamp() >= (long) checkInterval * unhealthyThreshold) {
            upstream.setHealthy(false);
            upstream.setLastUnhealthyTimestamp(observedAt);
            LOG.info("[Health Check] Selector [{}] upstream {} health check failed, server is offline.", target.selectorId(), target.url());
        }
        putEntityToMap(target.selectorId(), upstream);
    }

    private void putEntityToMap(final String selectorId, final Upstream upstream) {
        if (upstream.isHealthy()) {
            putToMap(healthyUpstream, selectorId, upstream);
            removeFromMap(unhealthyUpstream, selectorId, upstream);
        } else {
            putToMap(unhealthyUpstream, selectorId, upstream);
            removeFromMap(healthyUpstream, selectorId, upstream);
        }
    }

    private void finishHealthCheck() {
        checkStarted.set(false);
    }
    
    /**
     * Add one upstream via selectorData.
     *
     * @param selectorId selectorId
     * @param upstream upstream
     */
    public void triggerAddOne(final String selectorId, final Upstream upstream) {
        putToMap(healthyUpstream, selectorId, upstream);
    }

    /**
     * Remove a specific upstream via selectorId.
     *
     * @param selectorId selectorId
     * @param upstream upstream
     */
    public void triggerRemoveOne(final String selectorId, final Upstream upstream) {
        withBatch(() -> {
            removeFromMap(healthyUpstream, selectorId, upstream);
            removeFromMap(unhealthyUpstream, selectorId, upstream);
        });
    }

    /**
     * Put upstream to specified map (for preserving health status).
     *
     * @param map the map to put upstream
     * @param selectorId the selector id
     * @param upstream the upstream
     */
    public void putToMap(final Map<String, List<Upstream>> map, final String selectorId, final Upstream upstream) {
        withBatch(() -> {
            List<Upstream> list = MapUtils.computeIfAbsent(map, selectorId, k -> new CopyOnWriteArrayList<>());
            if (!list.contains(upstream)) {
                list.add(upstream);
                if (map == healthyUpstream) {
                    dirtySelectors.add(selectorId);
                }
            }
        });
    }

    /**
     * Remove upstream from specified map.
     *
     * @param map the map to remove upstream from
     * @param selectorId the selector id
     * @param upstream the upstream
     */
    public void removeFromMap(final Map<String, List<Upstream>> map, final String selectorId, final Upstream upstream) {
        withBatch(() -> {
            List<Upstream> list = map.get(selectorId);
            if (CollectionUtils.isNotEmpty(list) && list.remove(upstream) && map == healthyUpstream) {
                dirtySelectors.add(selectorId);
            }
        });
    }

    /**
     * Run a configuration update atomically with respect to health checks.
     *
     * <p>The lock is only held for the update itself: a health round no longer holds it while
     * waiting for probes, so this call does not wait for network I/O (#8139).
     *
     * @param action configuration update
     */
    void withLock(final Runnable action) {
        synchronized (lock) {
            action.run();
        }
    }

    /**
     * Batch snapshot publication while retaining the existing lock-only operation.
     *
     * @param action upstream update
     */
    void withBatch(final Runnable action) {
        synchronized (lock) {
            updateDepth++;
            try {
                action.run();
            } finally {
                finishUpdate();
            }
        }
    }

    void markHealthyUpstreamChanged(final String selectorId) {
        withBatch(() -> dirtySelectors.add(selectorId));
    }

    private void finishUpdate() {
        updateDepth--;
        if (updateDepth == 0 && !dirtySelectors.isEmpty()) {
            Set<String> changed = new HashSet<>(dirtySelectors);
            dirtySelectors.clear();
            changed.forEach(selectorId -> {
                publishHealthySnapshot(selectorId);
                healthyUpstreamChanged.accept(selectorId);
            });
        }
    }

    /**
     * Remove all upstream via selectorId.
     *
     * @param selectorId selectorId
     */
    public void triggerRemoveAll(final String selectorId) {
        withBatch(() -> {
            if (Objects.nonNull(healthyUpstream.remove(selectorId))) {
                dirtySelectors.add(selectorId);
            }
            unhealthyUpstream.remove(selectorId);
        });
    }

    /**
     * Re-publish an immutable snapshot of the healthy list for the selector.
     * Must be called while holding {@link #lock} so readers never observe a
     * snapshot torn across concurrent structural changes.
     *
     * <p>A removed selector has no snapshot entry; an existing empty pool has an empty snapshot.
     * Publication happens once per changed selector at the end of the outermost update.
     *
     * @param selectorId selectorId
     */
    private void publishHealthySnapshot(final String selectorId) {
        List<Upstream> live = healthyUpstream.get(selectorId);
        if (Objects.isNull(live)) {
            healthySnapshot.remove(selectorId);
        } else {
            healthySnapshot.put(selectorId, List.copyOf(live));
        }
    }
    
    /**
     * Print healthy and unhealthy check log.
     */
    public void print() {
        printHealthyUpstream();
        printUnhealthyUpstream();
    }
    
    private void printHealthyUpstream() {
        healthyUpstream.forEach((k, v) -> {
            if (Objects.nonNull(v)) {
                List<String> list = v.stream().map(Upstream::getUrl).collect(Collectors.toList());
                LOG.info("[Health Check] currently healthy upstream: {}", GsonUtils.getInstance().toJson(list));
            }
        });
    }
    
    private void printUnhealthyUpstream() {
        unhealthyUpstream.forEach((k, v) -> {
            if (Objects.nonNull(v)) {
                List<String> list = v.stream().map(Upstream::getUrl).collect(Collectors.toList());
                LOG.info("[Health Check] currently unhealthy upstream: {}", GsonUtils.getInstance().toJson(list));
            }
        });
    }
    
    /**
     * Get healthy upstream map.
     *
     * @return healthy map.
     */
    public Map<String, List<Upstream>> getHealthyUpstream() {
        return healthyUpstream;
    }

    /**
     * Get healthy upstream list.
     * @param selectorId selectorId
     * @return healthy upstream list.
     */
    public List<Upstream> getHealthyUpstreamListBySelectorId(final String selectorId) {
        return getHealthyUpstream().get(selectorId);
    }

    /**
     * Get the published read-only healthy upstream snapshot of the selector.
     * The snapshot is re-published on configuration and health-state updates and
     * must not be mutated by callers.
     *
     * <p>Return contract: {@code null} when the selector has no snapshot entry at
     * all (never submitted, or removed via {@link #triggerRemoveAll}); otherwise an
     * immutable list that may be empty (all upstreams unhealthy) but never contains
     * a removed target once the removal has been published. Callers treat both the
     * {@code null} and empty cases as "no healthy upstream" via
     * {@code CollectionUtils.isEmpty}.
     *
     * @param selectorId selectorId
     * @return immutable snapshot list, or null when the selector has no entry
     */
    public List<Upstream> getHealthySnapshot(final String selectorId) {
        return healthySnapshot.get(selectorId);
    }
    
    /**
     * Get unhealthy upstream map.
     *
     * @return unhealthy map.
     */
    public Map<String, List<Upstream>> getUnhealthyUpstream() {
        return unhealthyUpstream;
    }

    /**
     * Duration of the most recent health-check round in milliseconds, measured with
     * {@link System#nanoTime()} around the whole round (snapshot, submit, wait and apply).
     * Zero until the first round completes.
     *
     * <p>Note: a round that could not start (because another was still in flight) is still recorded,
     * so a {@code 0} duration together with {@code 0} from {@link #getLastRoundSubmittedChecks()}
     * means "this round was skipped", not "the round was instant".
     *
     * @return last round duration in millis
     */
    public long getLastRoundDurationMillis() {
        return lastRoundDurationMillis;
    }

    /**
     * Number of endpoint probes submitted to the async executor during the most recent round.
     * A {@code 0} value alongside a {@code 0} {@link #getLastRoundDurationMillis()} indicates the
     * round was skipped because another round was already in flight, rather than an empty population.
     *
     * @return submitted probe count
     */
    public int getLastRoundSubmittedChecks() {
        return lastRoundSubmittedChecks;
    }

    /**
     * Number of submitted probes that were still pending when the round entered {@code waitFinish()}.
     * A persistently high value indicates the executor is the bottleneck, not the endpoints.
     *
     * @return pending probe count at wait time
     */
    public int getLastRoundPendingChecks() {
        return lastRoundPendingChecks;
    }

    /**
     * Maximum single-endpoint probe latency observed during the most recent round, in milliseconds.
     *
     * @return max endpoint latency in millis
     */
    public long getLastRoundMaxEndpointLatencyMillis() {
        return lastRoundMaxEndpointLatencyMillis;
    }

    /**
     * Age of the oldest health-state timestamp across healthy and unhealthy buckets, in milliseconds.
     * Grows when rounds fall behind the configured interval. Upstreams that have never been measured
     * (unset {@code 0} timestamp, e.g. newly registered or health-check-disabled while already healthy)
     * are skipped, so an all-unmeasured population reports {@code 0} rather than an epoch-sized age.
     *
     * @return oldest health-state age in millis
     */
    public long getLastRoundOldestHealthStateMillis() {
        return lastRoundOldestHealthStateMillis;
    }

    /**
     * Wall-clock timestamp at which the most recent round finished, in milliseconds since epoch.
     *
     * @return last round completion timestamp
     */
    public long getLastRoundCompletedAtMillis() {
        return lastRoundCompletedAtMillis;
    }

    /**
     * Total number of health-check rounds completed since this task was created.
     *
     * @return total rounds
     */
    public long getTotalRounds() {
        return totalRounds.get();
    }

    /**
     * Total number of endpoint probes submitted since this task was created.
     *
     * @return total submitted probes
     */
    public long getTotalSubmittedChecks() {
        return totalSubmittedChecks.get();
    }

    /**
     * Cumulative probe latency in milliseconds since this task was created. Divide by
     * {@link #getTotalSubmittedChecks()} for an average; only probes with health-check
     * enabled contribute.
     *
     * @return cumulative endpoint latency in millis
     */
    public long getTotalEndpointLatencyMillis() {
        return totalEndpointLatencyMillis.get();
    }

    // Capture the worker's inputs under the same lock as the fingerprint. Only the publisher needs the live upstream.
    private record ProbeTarget(String selectorId, long fingerprint, Upstream upstream, String url, boolean checkEnabled) {
    }

    private record ProbeResult(ProbeTarget target, boolean passed, long observedAtMillis) {
    }
}

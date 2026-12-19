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

package org.apache.shenyu.plugin.base.concurrency;

import org.apache.shenyu.common.dto.convert.rule.concurrency.AdaptiveConcurrencyConfig;
import org.apache.shenyu.common.dto.convert.rule.concurrency.AdaptiveConcurrencyConfig.Mode;
import org.apache.shenyu.common.metrics.AdaptiveConcurrencyMetrics;

import java.util.Objects;
import java.util.concurrent.ThreadLocalRandom;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.concurrent.atomic.LongAdder;
import java.util.function.LongSupplier;

/**
 * Fully lock-free Vegas latency-feedback adaptive concurrency controller for one upstream group.
 *
 * <p>Admission, sample accumulation, window retirement, and configuration updates all use atomic
 * immutable state transitions ({@link AtomicReference}) so Netty event-loop threads never enter
 * {@code BLOCKED} state, retired sampling windows produce coherent exact snapshots, and window
 * evaluations can never overwrite newer configuration bounds.</p>
 */
public final class AdaptiveConcurrencyLimiter {

    /**
     * Floor applied to measured RTT samples (0.1 ms) to avoid division by zero on fast loopback calls.
     */
    static final long MIN_RTT_FLOOR_NANOS = 100_000L;

    static final int MAX_PROBE_SAMPLES = 8;

    private static final int LOG_SCALE_FLOOR = 10;

    private static final double ALPHA_LIMIT_CAP_RATIO = 0.25d;

    private static final double BETA_LIMIT_CAP_RATIO = 0.50d;

    private static final double UTILIZATION_GROWTH_THRESHOLD = 0.50d;

    private static final double SEVERE_LATENCY_MULTIPLIER = 2.0d;

    private static final double PROBE_JITTER_RATIO = 0.15d;

    private static final long GOLDEN_GAMMA = 0x9E3779B97F4A7C15L;

    private static final int SPLITMIX_SHIFT_A = 30;

    private static final long SPLITMIX_MUL_A = 0xBF58476D1CE4E5B9L;

    private static final int SPLITMIX_SHIFT_B = 27;

    private static final long SPLITMIX_MUL_B = 0x94D049BB133111EBL;

    private static final int SPLITMIX_SHIFT_C = 31;

    private static final int DOUBLE_UNIT_SHIFT = 11;

    private static final double DOUBLE_UNIT = 0x1.0p-53d;

    private static final long MAX_WINDOW_EXTENSION_MULTIPLIER = 10L;

    private static final long MAX_IDLE_WINDOW_NANOS = TimeUnit.SECONDS.toNanos(60L);

    private final String group;

    private final LongSupplier nanoClock;

    private final long jitterSeed;

    private final AtomicInteger inFlight = new AtomicInteger(0);

    private final AtomicReference<ControlState> controlState;

    private final AtomicReference<SampleWindow> activeWindow;

    private final LongAdder admittedTotal = new LongAdder();

    private final LongAdder rejectedTotal = new LongAdder();

    private final LongAdder wouldRejectTotal = new LongAdder();

    private final LongAdder increasesTotal = new LongAdder();

    private final LongAdder decreasesTotal = new LongAdder();

    /**
     * Instantiates a new limiter using {@link System#nanoTime()}.
     *
     * @param group the group key
     * @param config initial validated configuration
     */
    public AdaptiveConcurrencyLimiter(final String group, final AdaptiveConcurrencyConfig config) {
        this(group, config, System::nanoTime, randomJitterSeed());
    }

    /**
     * Instantiates a new limiter with an injectable monotonic clock for deterministic tests (zero jitter).
     *
     * @param group the group key
     * @param config initial validated configuration
     * @param nanoClock monotonic nanosecond clock
     */
    public AdaptiveConcurrencyLimiter(final String group, final AdaptiveConcurrencyConfig config,
                                      final LongSupplier nanoClock) {
        this(group, config, nanoClock, 0L);
    }

    AdaptiveConcurrencyLimiter(final String group, final AdaptiveConcurrencyConfig config,
                               final LongSupplier nanoClock, final long jitterSeed) {
        this.group = Objects.requireNonNull(group, "group");
        this.nanoClock = Objects.requireNonNull(nanoClock, "nanoClock");
        this.jitterSeed = jitterSeed;
        ResolvedConfig resolved = ResolvedConfig.from(config);
        this.controlState = new AtomicReference<>(
                new ControlState(resolved, resolved.initialLimit(), 0L, ProbeState.INITIAL, -1L));
        this.activeWindow = new AtomicReference<>(new SampleWindow(nanoClock.getAsLong(), 0L, 0L));
    }

    static long randomJitterSeed() {
        long seed = ThreadLocalRandom.current().nextLong();
        return seed == 0L ? 1L : seed;
    }

    long jitterSeed() {
        return jitterSeed;
    }

    /**
     * Attempt to acquire a concurrency permit for a single upstream attempt.
     *
     * <p>The calling rule's mode controls enforcement independently so an {@link Mode#OBSERVE} rule
     * sharing a group with an {@link Mode#ENFORCE} rule never rejects traffic.</p>
     *
     * @param requestMode the calling rule's execution mode
     * @return an active permit, or {@code null} when rejected in {@link Mode#ENFORCE} mode
     */
    public AdaptiveConcurrencyPermit tryAcquire(final Mode requestMode) {
        if (requestMode == Mode.DISABLED) {
            return null;
        }
        ControlState state = controlState.get();
        if (state.isProbing()) {
            state = expireStaleProbeIfNeeded(state);
        }
        int limitSnapshot = state.limit();
        long probeEpochSnapshot = state.activeProbeEpoch();
        if (requestMode == Mode.OBSERVE) {
            int active = inFlight.incrementAndGet();
            recordPeakInFlight(active, probeEpochSnapshot);
            admittedTotal.increment();
            if (!state.isProbing() && active > limitSnapshot) {
                wouldRejectTotal.increment();
            }
            return new AdaptiveConcurrencyPermit(this, nanoClock.getAsLong(), active, probeEpochSnapshot, false);
        }
        while (true) {
            int current = inFlight.get();
            if (current >= limitSnapshot) {
                rejectedTotal.increment();
                return null;
            }
            int nextActive = current + 1;
            if (inFlight.compareAndSet(current, nextActive)) {
                recordPeakInFlight(nextActive, probeEpochSnapshot);
                admittedTotal.increment();
                return new AdaptiveConcurrencyPermit(this, nanoClock.getAsLong(), nextActive, probeEpochSnapshot, true);
            }
        }
    }

    /**
     * Update configuration bounds in place while preserving live in-flight permits.
     *
     * @param updated the new effective group configuration
     */
    public void updateConfig(final AdaptiveConcurrencyConfig updated) {
        ResolvedConfig resolved = ResolvedConfig.from(updated);
        ControlState before;
        ControlState after;
        do {
            before = controlState.get();
            after = before.withConfig(resolved, isCold(before));
        } while (!controlState.compareAndSet(before, after));
        if (before.isProbing() && !after.isProbing()) {
            reconcileActiveWindowEpoch(before.activeProbeEpoch());
        }
    }

    private boolean isCold(final ControlState state) {
        return state.baseRttNanos() <= 0L && admittedTotal.sum() == 0L;
    }

    /**
     * Gets the group key.
     *
     * @return group key
     */
    public String getGroup() {
        return group;
    }

    /**
     * Gets the current dynamic concurrency limit.
     *
     * @return current limit
     */
    public int getLimit() {
        return controlState.get().limit();
    }

    /**
     * Gets the current admitted in-flight count.
     *
     * @return current in-flight count
     */
    public int getInFlight() {
        return inFlight.get();
    }

    /**
     * Gets the current observed baseline minimum RTT in nanoseconds (0 while cold).
     *
     * @return baseline RTT in nanoseconds
     */
    public long getBaseRttNanos() {
        return controlState.get().baseRttNanos();
    }

    /**
     * Capture an immutable point-in-time metrics snapshot.
     *
     * @return metrics snapshot
     */
    public AdaptiveConcurrencyMetrics.Snapshot snapshot() {
        ControlState state = controlState.get();
        return new AdaptiveConcurrencyMetrics.Snapshot(
                group,
                state.limit(),
                inFlight.get(),
                state.baseRttNanos(),
                admittedTotal.sum(),
                rejectedTotal.sum(),
                wouldRejectTotal.sum(),
                increasesTotal.sum(),
                decreasesTotal.sum());
    }

    long nanoTime() {
        return nanoClock.getAsLong();
    }

    void releasePermit() {
        inFlight.updateAndGet(current -> current > 0 ? current - 1 : 0);
    }

    void recordSuccess(final long rttNanos) {
        recordSuccess(rttNanos, inFlight.get(), controlState.get().activeProbeEpoch(), true);
    }

    void recordSuccess(final long rttNanos, final int admittedInFlight,
                       final long admittedProbeEpoch, final boolean enforced) {
        if (!isSampleEligible(admittedProbeEpoch)) {
            return;
        }
        long boundedRtt = Math.max(MIN_RTT_FLOOR_NANOS, rttNanos);
        int observedConcurrency = Math.max(admittedInFlight, inFlight.get());
        while (true) {
            SampleWindow window = activeWindow.get();
            int outcome = window.tryRecordSuccess(boundedRtt, observedConcurrency, admittedProbeEpoch, enforced);
            if (outcome > 0) {
                maybeRotateWindow(window);
                return;
            }
            if (outcome == 0) {
                return;
            }
        }
    }

    void recordDrop() {
        recordDrop(inFlight.get(), controlState.get().activeProbeEpoch(), true);
    }

    void recordDrop(final int admittedInFlight, final long admittedProbeEpoch, final boolean enforced) {
        if (!isSampleEligible(admittedProbeEpoch)) {
            return;
        }
        int observedConcurrency = Math.max(admittedInFlight, inFlight.get());
        while (true) {
            SampleWindow window = activeWindow.get();
            int outcome = window.tryRecordDrop(observedConcurrency, admittedProbeEpoch, enforced);
            if (outcome > 0) {
                maybeRotateWindow(window);
                return;
            }
            if (outcome == 0) {
                return;
            }
        }
    }

    void evaluateSampleWindowForGeneration(final long windowGeneration, final long successes,
                                           final long rttSumNanos, final int maxInFlight) {
        long epoch = controlState.get().activeProbeEpoch();
        evaluateWindow(new WindowStats(successes, 0L, rttSumNanos, maxInFlight, true, true), windowGeneration, epoch);
    }

    private boolean isSampleEligible(final long admittedProbeEpoch) {
        long activeEpoch = controlState.get().activeProbeEpoch();
        return activeEpoch == admittedProbeEpoch;
    }

    private ControlState expireStaleProbeIfNeeded(final ControlState state) {
        SampleWindow window = activeWindow.get();
        long now = nanoClock.getAsLong();
        if (window.probeEpoch != state.activeProbeEpoch() || now - window.startNanos < maxWindowNanos(state.config())) {
            return state;
        }
        SampleWindow replacement = new SampleWindow(now, window.generation + 1L, 0L);
        if (activeWindow.compareAndSet(window, replacement)) {
            evaluateWindow(window.closeAndSnapshot(), window.generation, window.probeEpoch);
        }
        return controlState.get();
    }

    private void recordPeakInFlight(final int active, final long admittedProbeEpoch) {
        SampleWindow window = activeWindow.get();
        window.tryRecordInFlight(active, admittedProbeEpoch);
    }

    private void maybeRotateWindow(final SampleWindow window) {
        long now = nanoClock.getAsLong();
        ControlState state = controlState.get();
        ResolvedConfig cfg = state.config();
        boolean probingWindow = window.probeEpoch > 0L;
        long elapsed = now - window.startNanos;
        // Probe windows exit as soon as probe samples arrive instead of waiting a full sampling interval.
        if (!probingWindow && elapsed < cfg.samplingIntervalNanos()) {
            return;
        }
        WindowStats current = window.currentStats();
        long total = current.successes() + current.drops();
        int requiredSamples = probingWindow ? effectiveProbeSamples(cfg) : cfg.minSamples();
        if (total < requiredSamples && elapsed < maxWindowNanos(cfg)) {
            return;
        }
        SampleWindow nextWindow = new SampleWindow(now, window.generation + 1L, 0L);
        if (activeWindow.compareAndSet(window, nextWindow)) {
            evaluateWindow(window.closeAndSnapshot(), window.generation, window.probeEpoch);
        }
    }

    private static int effectiveProbeSamples(final ResolvedConfig cfg) {
        return Math.min(cfg.minSamples(), MAX_PROBE_SAMPLES);
    }

    private static long maxWindowNanos(final ResolvedConfig cfg) {
        return Math.max(cfg.samplingIntervalNanos() * MAX_WINDOW_EXTENSION_MULTIPLIER, MAX_IDLE_WINDOW_NANOS);
    }

    private void evaluateWindow(final WindowStats stats, final long windowGeneration, final long windowProbeEpoch) {
        ControlState before;
        ControlState after;
        do {
            before = controlState.get();
            after = computeNextState(before, stats, windowGeneration, windowProbeEpoch);
            if (after == before) {
                return;
            }
        } while (!controlState.compareAndSet(before, after));

        if (!before.isProbing() && after.isProbing()) {
            installFreshProbeWindow(windowGeneration, after.activeProbeEpoch());
        }
        if (after.effectiveLimit() > before.effectiveLimit()) {
            increasesTotal.increment();
        } else if (after.effectiveLimit() < before.effectiveLimit()) {
            decreasesTotal.increment();
        }
    }

    private void installFreshProbeWindow(final long evaluatedGeneration, final long probeEpoch) {
        while (true) {
            SampleWindow cur = activeWindow.get();
            if (cur.probeEpoch == probeEpoch || controlState.get().activeProbeEpoch() != probeEpoch) {
                return;
            }
            long nextGeneration = Math.max(cur.generation, evaluatedGeneration) + 1L;
            SampleWindow probeWindow = new SampleWindow(nanoClock.getAsLong(), nextGeneration, probeEpoch);
            if (activeWindow.compareAndSet(cur, probeWindow)) {
                cur.closeAndSnapshot();
                if (controlState.get().activeProbeEpoch() != probeEpoch) {
                    reconcileActiveWindowEpoch(probeEpoch);
                }
                return;
            }
        }
    }

    private void reconcileActiveWindowEpoch(final long staleProbeEpoch) {
        long staleEpoch = staleProbeEpoch;
        while (true) {
            SampleWindow cur = activeWindow.get();
            long targetEpoch = controlState.get().activeProbeEpoch();
            if (cur.probeEpoch != staleEpoch || cur.probeEpoch == targetEpoch) {
                return;
            }
            SampleWindow replacement = new SampleWindow(nanoClock.getAsLong(), cur.generation + 1L, targetEpoch);
            if (activeWindow.compareAndSet(cur, replacement)) {
                cur.closeAndSnapshot();
                if (controlState.get().activeProbeEpoch() == targetEpoch) {
                    return;
                }
                staleEpoch = targetEpoch;
            }
        }
    }

    private ControlState computeNextState(final ControlState current, final WindowStats stats,
                                          final long windowGeneration, final long windowProbeEpoch) {
        if (windowGeneration <= current.lastEvaluatedGeneration()) {
            return current;
        }
        if (current.isProbing()) {
            return computeProbeNextState(current, stats, windowGeneration, windowProbeEpoch);
        }
        if (windowProbeEpoch > 0L) {
            return current.withGeneration(windowGeneration);
        }
        ResolvedConfig cfg = current.config();
        long total = stats.successes() + stats.drops();
        if (total < cfg.minSamples()) {
            return current.withGeneration(windowGeneration);
        }
        if (shouldContractForDrops(stats.successes(), stats.drops(), total, cfg)) {
            int contracted = clamp(contractMultiplicative(current.limit(), cfg), cfg.minLimit(), cfg.maxLimit());
            return new ControlState(cfg, contracted, current.baseRttNanos(), current.probe(), windowGeneration);
        }
        if (stats.successes() <= 0L) {
            return current.withGeneration(windowGeneration);
        }
        return evaluateVegasLatency(current, stats, windowGeneration);
    }

    private static ControlState computeProbeNextState(final ControlState current, final WindowStats stats,
                                                      final long windowGeneration, final long windowProbeEpoch) {
        if (windowProbeEpoch != current.activeProbeEpoch()) {
            return current;
        }
        long total = stats.successes() + stats.drops();
        if (total < effectiveProbeSamples(current.config())) {
            return exitProbeWithoutChange(current, windowGeneration);
        }
        return finishProbeWindow(current, stats, total, windowGeneration);
    }

    private static ControlState exitProbeWithoutChange(final ControlState current, final long windowGeneration) {
        ResolvedConfig cfg = current.config();
        int restored = clamp(current.probe().preProbeLimit(), cfg.minLimit(), cfg.maxLimit());
        return new ControlState(cfg, restored, current.baseRttNanos(), current.probe().exited(), windowGeneration);
    }

    private static ControlState finishProbeWindow(final ControlState current, final WindowStats stats,
                                                final long total, final long windowGeneration) {
        ResolvedConfig cfg = current.config();
        int restoredBase = clamp(current.probe().preProbeLimit(), cfg.minLimit(), cfg.maxLimit());
        ProbeState exited = current.probe().exited();
        if (shouldContractForDrops(stats.successes(), stats.drops(), total, cfg)) {
            int contracted = clamp(contractMultiplicative(restoredBase, cfg), cfg.minLimit(), cfg.maxLimit());
            return new ControlState(cfg, contracted, current.baseRttNanos(), exited, windowGeneration);
        }
        if (stats.successes() <= 0L) {
            return new ControlState(cfg, restoredBase, current.baseRttNanos(), exited, windowGeneration);
        }
        long windowAvgRttNanos = Math.max(MIN_RTT_FLOOR_NANOS, Math.round((double) stats.rttSumNanos() / stats.successes()));
        boolean observePinnedAtMin = !stats.hasEnforced() && current.probe().preProbeLimit() <= cfg.minLimit();
        long updatedBase = shouldReanchorBaseline(
                current.baseRttNanos(), windowAvgRttNanos, stats.maxInFlight(), cfg, observePinnedAtMin)
                ? windowAvgRttNanos
                : current.baseRttNanos();
        return new ControlState(cfg, restoredBase, updatedBase, exited, windowGeneration);
    }

    private static boolean shouldReanchorBaseline(final long existingBase, final long windowAvgRttNanos,
                                                  final int peakInFlight, final ResolvedConfig cfg,
                                                  final boolean observePinnedAtMin) {
        if (existingBase <= 0L || windowAvgRttNanos < existingBase) {
            return true;
        }
        // ENFORCE proves drain via peakInFlight <= minLimit; OBSERVE-only pinned at minLimit cannot reject to drain.
        return peakInFlight <= cfg.minLimit() || observePinnedAtMin;
    }

    private static boolean shouldContractForDrops(final long successes, final long drops,
                                                  final long total, final ResolvedConfig cfg) {
        if (drops <= 0L) {
            return false;
        }
        return successes == 0L || ((double) drops / total) >= cfg.dropRatioThreshold();
    }

    private ControlState evaluateVegasLatency(final ControlState current, final WindowStats stats,
                                              final long windowGeneration) {
        ResolvedConfig cfg = current.config();
        double avgRtt = Math.max(MIN_RTT_FLOOR_NANOS, (double) stats.rttSumNanos() / stats.successes());
        long windowAvgRttNanos = Math.max(MIN_RTT_FLOOR_NANOS, Math.round(avgRtt));
        long baseRttNanos = (current.baseRttNanos() <= 0L || windowAvgRttNanos < current.baseRttNanos())
                ? windowAvgRttNanos
                : current.baseRttNanos();

        double ratio = Math.min(1.0d, (double) baseRttNanos / avgRtt);
        double queueSize = current.limit() * (1.0d - ratio);
        int candidateLimit = computeNextLimit(current, queueSize, avgRtt, baseRttNanos, stats.maxInFlight());
        int clamped = clamp(candidateLimit, cfg.minLimit(), cfg.maxLimit());
        int nextWindows = current.probe().windowsSinceProbe() + 1;
        int probeThreshold = nextProbeThreshold(cfg.probeIntervalWindows(), current.probe().epochCounter());
        if (probeThreshold > 0 && nextWindows >= probeThreshold) {
            return new ControlState(cfg, cfg.minLimit(), baseRttNanos,
                    current.probe().entered(clamped), windowGeneration);
        }
        return new ControlState(cfg, clamped, baseRttNanos,
                current.probe().withWindows(nextWindows), windowGeneration);
    }

    private int nextProbeThreshold(final int baseInterval, final long epochCounter) {
        if (baseInterval <= 0) {
            return 0;
        }
        if (jitterSeed == 0L) {
            return baseInterval;
        }
        long z = jitterSeed ^ ((epochCounter + 1L) * GOLDEN_GAMMA);
        z = (z ^ (z >>> SPLITMIX_SHIFT_A)) * SPLITMIX_MUL_A;
        z = (z ^ (z >>> SPLITMIX_SHIFT_B)) * SPLITMIX_MUL_B;
        z = z ^ (z >>> SPLITMIX_SHIFT_C);
        double unit = (z >>> DOUBLE_UNIT_SHIFT) * DOUBLE_UNIT;
        double jitterFactor = 1.0d + (unit * 2.0d - 1.0d) * PROBE_JITTER_RATIO;
        return Math.max(1, (int) Math.round(baseInterval * jitterFactor));
    }

    private static int computeNextLimit(final ControlState current, final double queueSize,
                                        final double avgRtt, final long baseRttNanos, final int peakInFlight) {
        ResolvedConfig cfg = current.config();
        int limit = current.limit();
        double logScale = Math.max(1.0d, Math.log10(Math.max(LOG_SCALE_FLOOR, limit)));
        double effectiveAlpha = Math.min(cfg.alpha() * logScale, limit * ALPHA_LIMIT_CAP_RATIO);
        double effectiveBeta = Math.max(effectiveAlpha, Math.min(cfg.beta() * logScale, limit * BETA_LIMIT_CAP_RATIO));
        int step = Math.max(1, (int) Math.round(logScale));

        if (queueSize > effectiveBeta) {
            if (avgRtt >= baseRttNanos * SEVERE_LATENCY_MULTIPLIER) {
                return contractMultiplicative(limit, cfg);
            }
            return limit - step;
        }
        if (queueSize < effectiveAlpha && peakInFlight >= Math.ceil(limit * UTILIZATION_GROWTH_THRESHOLD)) {
            return limit + step;
        }
        return limit;
    }

    private static int contractMultiplicative(final int limit, final ResolvedConfig cfg) {
        int scaled = (int) Math.floor(limit * cfg.backoffRatio());
        return Math.min(limit - 1, scaled);
    }

    private static int clamp(final int value, final int min, final int max) {
        return Math.max(min, Math.min(max, value));
    }

    private record ProbeState(int windowsSinceProbe, int preProbeLimit, long epochCounter) {

        private static final ProbeState INITIAL = new ProbeState(0, 0, 0L);

        boolean isProbing() {
            return preProbeLimit > 0;
        }

        long activeEpoch() {
            return isProbing() ? epochCounter : 0L;
        }

        ProbeState withWindows(final int nextWindows) {
            return new ProbeState(nextWindows, 0, epochCounter);
        }

        ProbeState entered(final int savedLimit) {
            return new ProbeState(0, savedLimit, epochCounter + 1L);
        }

        ProbeState exited() {
            return new ProbeState(0, 0, epochCounter);
        }

        ProbeState clamped(final int minLimit, final int maxLimit) {
            return isProbing() ? new ProbeState(0, clamp(preProbeLimit, minLimit, maxLimit), epochCounter) : this;
        }
    }

    private record ControlState(
            ResolvedConfig config,
            int limit,
            long baseRttNanos,
            ProbeState probe,
            long lastEvaluatedGeneration) {

        boolean isProbing() {
            return probe.isProbing();
        }

        long activeProbeEpoch() {
            return probe.activeEpoch();
        }

        int effectiveLimit() {
            return isProbing() ? probe.preProbeLimit() : limit;
        }

        ControlState withGeneration(final long windowGeneration) {
            return new ControlState(config, limit, baseRttNanos, probe, windowGeneration);
        }

        ControlState withConfig(final ResolvedConfig updated, final boolean cold) {
            if (cold) {
                return new ControlState(updated, updated.initialLimit(), 0L, ProbeState.INITIAL, lastEvaluatedGeneration);
            }
            if (isProbing()) {
                if (updated.probeIntervalWindows() <= 0) {
                    int restored = clamp(probe.preProbeLimit(), updated.minLimit(), updated.maxLimit());
                    return new ControlState(updated, restored, baseRttNanos, probe.exited(), lastEvaluatedGeneration);
                }
                return new ControlState(updated, updated.minLimit(), baseRttNanos,
                        probe.clamped(updated.minLimit(), updated.maxLimit()), lastEvaluatedGeneration);
            }
            int clamped = clamp(limit, updated.minLimit(), updated.maxLimit());
            ProbeState nextProbe = updated.probeIntervalWindows() <= 0 ? probe.exited() : probe;
            return new ControlState(updated, clamped, baseRttNanos, nextProbe, lastEvaluatedGeneration);
        }
    }

    private record ResolvedConfig(
            int minLimit,
            int maxLimit,
            int initialLimit,
            long samplingIntervalNanos,
            int minSamples,
            int probeIntervalWindows,
            int alpha,
            int beta,
            double backoffRatio,
            double dropRatioThreshold) {

        static ResolvedConfig from(final AdaptiveConcurrencyConfig cfg) {
            int min = Math.max(1, cfg.getMinLimit());
            int max = Math.max(min, Math.min(AdaptiveConcurrencyConfig.MAX_ALLOWED_LIMIT, cfg.getMaxLimit()));
            int initial = clamp(cfg.resolveInitialLimit(), min, max);
            long intervalMillis = Math.max(AdaptiveConcurrencyConfig.MIN_SAMPLING_INTERVAL_MILLIS,
                    Math.min(AdaptiveConcurrencyConfig.MAX_SAMPLING_INTERVAL_MILLIS, cfg.getSamplingIntervalMillis()));
            int samples = Math.max(1, Math.min(AdaptiveConcurrencyConfig.MAX_ALLOWED_MIN_SAMPLES, cfg.getMinSamples()));
            int probeWindows = Math.max(0, Math.min(
                    AdaptiveConcurrencyConfig.MAX_ALLOWED_PROBE_INTERVAL_WINDOWS, cfg.getProbeIntervalWindows()));
            int alpha = Math.max(1, cfg.getAlpha());
            int beta = Math.max(alpha, cfg.getBeta());
            double backoff = resolveBackoff(cfg.getBackoffRatio());
            double dropRatio = resolveDropRatio(cfg.getDropRatioThreshold());
            return new ResolvedConfig(min, max, initial, TimeUnit.MILLISECONDS.toNanos(intervalMillis),
                    samples, probeWindows, alpha, beta, backoff, dropRatio);
        }

        private static double resolveBackoff(final double value) {
            return Double.isFinite(value) && value > 0.0d && value < 1.0d
                    ? value : AdaptiveConcurrencyConfig.DEFAULT_BACKOFF_RATIO;
        }

        private static double resolveDropRatio(final double value) {
            return Double.isFinite(value) && value > 0.0d && value <= 1.0d
                    ? value : AdaptiveConcurrencyConfig.DEFAULT_DROP_RATIO_THRESHOLD;
        }
    }

    private record WindowStats(
            long successes,
            long drops,
            long rttSumNanos,
            int maxInFlight,
            boolean hasEnforced,
            boolean closed) {

        private static final WindowStats EMPTY = new WindowStats(0L, 0L, 0L, 0, false, false);

        WindowStats addSuccess(final long rttNanos, final int concurrency, final boolean enforced) {
            return new WindowStats(successes + 1L, drops, rttSumNanos + rttNanos,
                    Math.max(maxInFlight, concurrency), hasEnforced || enforced, false);
        }

        WindowStats addDrop(final int concurrency, final boolean enforced) {
            return new WindowStats(successes, drops + 1L, rttSumNanos,
                    Math.max(maxInFlight, concurrency), hasEnforced || enforced, false);
        }

        WindowStats withPeakInFlight(final int active) {
            return active <= maxInFlight
                    ? this
                    : new WindowStats(successes, drops, rttSumNanos, active, hasEnforced, false);
        }

        WindowStats close() {
            return new WindowStats(successes, drops, rttSumNanos, maxInFlight, hasEnforced, true);
        }
    }

    private static final class SampleWindow {

        private final long startNanos;

        private final long generation;

        private final long probeEpoch;

        private final AtomicReference<WindowStats> stats = new AtomicReference<>(WindowStats.EMPTY);

        private SampleWindow(final long startNanos, final long generation, final long probeEpoch) {
            this.startNanos = startNanos;
            this.generation = generation;
            this.probeEpoch = probeEpoch;
        }

        private WindowStats currentStats() {
            return stats.get();
        }

        private int tryRecordSuccess(final long rttNanos, final int concurrency,
                                     final long permitProbeEpoch, final boolean enforced) {
            if (permitProbeEpoch != this.probeEpoch) {
                return 0;
            }
            while (true) {
                WindowStats cur = stats.get();
                if (cur.closed()) {
                    return -1;
                }
                if (stats.compareAndSet(cur, cur.addSuccess(rttNanos, concurrency, enforced))) {
                    return 1;
                }
            }
        }

        private int tryRecordDrop(final int concurrency, final long permitProbeEpoch, final boolean enforced) {
            if (permitProbeEpoch != this.probeEpoch) {
                return 0;
            }
            while (true) {
                WindowStats cur = stats.get();
                if (cur.closed()) {
                    return -1;
                }
                if (stats.compareAndSet(cur, cur.addDrop(concurrency, enforced))) {
                    return 1;
                }
            }
        }

        private void tryRecordInFlight(final int active, final long permitProbeEpoch) {
            if (permitProbeEpoch != this.probeEpoch) {
                return;
            }
            while (true) {
                WindowStats cur = stats.get();
                if (cur.closed() || active <= cur.maxInFlight()) {
                    return;
                }
                if (stats.compareAndSet(cur, cur.withPeakInFlight(active))) {
                    return;
                }
            }
        }

        private WindowStats closeAndSnapshot() {
            return stats.updateAndGet(WindowStats::close);
        }
    }
}

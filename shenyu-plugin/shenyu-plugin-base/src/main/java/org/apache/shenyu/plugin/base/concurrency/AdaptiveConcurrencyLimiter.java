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
import java.util.concurrent.atomic.AtomicReference;
import java.util.concurrent.atomic.LongAdder;
import java.util.function.LongSupplier;

/**
 * Fully lock-free Vegas latency-feedback adaptive concurrency controller for one rule.
 *
 * <p>Admission, release, sample window ownership, probe transitions, and configuration updates
 * all linearize through a single immutable {@link AtomicReference} ({@link LimiterState}) so
 * Netty event-loop threads never enter {@code BLOCKED} state, mode/limit changes take effect
 * atomically with in-flight accounting, and old config generations can never pollute new windows.</p>
 */
public final class AdaptiveConcurrencyLimiter {

    /**
     * Floor applied to measured RTT samples (0.1 ms) to avoid division by zero on fast loopback calls.
     */
    static final long MIN_RTT_FLOOR_NANOS = 100_000L;

    static final int MAX_PROBE_SAMPLES = 8;

    private static final int VEGAS_ALPHA = 3;

    private static final int VEGAS_BETA = 6;

    private static final double VEGAS_BACKOFF_RATIO = 0.8d;

    private static final double VEGAS_DROP_RATIO_THRESHOLD = 0.05d;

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

    private final String ruleKey;

    private final LongSupplier nanoClock;

    private final long jitterSeed;

    private final Runnable beforeAcquireCas;

    private final AtomicReference<LimiterState> stateRef;

    private final LongAdder admittedTotal = new LongAdder();

    private final LongAdder rejectedTotal = new LongAdder();

    private final LongAdder wouldRejectTotal = new LongAdder();

    private final LongAdder increasesTotal = new LongAdder();

    private final LongAdder decreasesTotal = new LongAdder();

    /**
     * Instantiates a new limiter using {@link System#nanoTime()}.
     *
     * @param ruleKey the rule key
     * @param config initial validated configuration
     */
    public AdaptiveConcurrencyLimiter(final String ruleKey, final AdaptiveConcurrencyConfig config) {
        this(ruleKey, config, System::nanoTime, randomJitterSeed());
    }

    /**
     * Instantiates a new limiter with an injectable monotonic clock for deterministic tests (zero jitter).
     *
     * @param ruleKey the rule key
     * @param config initial validated configuration
     * @param nanoClock monotonic nanosecond clock
     */
    public AdaptiveConcurrencyLimiter(final String ruleKey, final AdaptiveConcurrencyConfig config,
                                      final LongSupplier nanoClock) {
        this(ruleKey, config, nanoClock, 0L);
    }

    AdaptiveConcurrencyLimiter(final String ruleKey, final AdaptiveConcurrencyConfig config,
                               final LongSupplier nanoClock, final long jitterSeed) {
        this(ruleKey, config, nanoClock, jitterSeed, null);
    }

    AdaptiveConcurrencyLimiter(final String ruleKey, final AdaptiveConcurrencyConfig config,
                               final LongSupplier nanoClock, final long jitterSeed,
                               final Runnable beforeAcquireCas) {
        this.ruleKey = Objects.requireNonNull(ruleKey, "ruleKey");
        this.nanoClock = Objects.requireNonNull(nanoClock, "nanoClock");
        this.jitterSeed = jitterSeed;
        this.beforeAcquireCas = beforeAcquireCas;
        ResolvedConfig resolved = ResolvedConfig.from(config);
        SampleWindow initialWindow = new SampleWindow(nanoClock.getAsLong(), 0L, 0L);
        ControlState initialControl = new ControlState(
                resolved, resolved.initialLimit(), 0L, 0L, ProbeState.INITIAL, initialWindow, -1L);
        this.stateRef = new AtomicReference<>(new LimiterState(initialControl, 0, 0, false));
    }

    static long randomJitterSeed() {
        long seed = ThreadLocalRandom.current().nextLong();
        return seed == 0L ? 1L : seed;
    }

    long jitterSeed() {
        return jitterSeed;
    }

    /**
     * Attempt to acquire a concurrency permit for a single upstream attempt using this limiter's mode.
     *
     * @return an active permit, or {@code null} when disabled or rejected in {@link Mode#ENFORCE} mode
     */
    public AdaptiveConcurrencyPermit tryAcquire() {
        while (true) {
            LimiterState cur = stateRef.get();
            ControlState ctrl = cur.control();
            Mode mode = ctrl.config().mode();
            if (mode == Mode.DISABLED) {
                return null;
            }
            if (maybeAdvancePendingWindow(ctrl)) {
                continue;
            }
            if (mode == Mode.ENFORCE && cur.inFlight() >= ctrl.limit()) {
                rejectedTotal.increment();
                return null;
            }
            LimiterState next = cur.admitNext();
            notifyBeforeAcquireCas();
            if (stateRef.compareAndSet(cur, next)) {
                return recordAdmittedPermit(ctrl, next.inFlight());
            }
        }
    }

    private void notifyBeforeAcquireCas() {
        if (Objects.nonNull(beforeAcquireCas)) {
            beforeAcquireCas.run();
        }
    }

    private AdaptiveConcurrencyPermit recordAdmittedPermit(final ControlState ctrl, final int nextInFlight) {
        admittedTotal.increment();
        // Do not inflate OBSERVE would_reject during the temporary minLimit dip of a baseline probe.
        if (ctrl.config().mode() == Mode.OBSERVE && !ctrl.isProbing() && nextInFlight > ctrl.limit()) {
            wouldRejectTotal.increment();
        }
        return new AdaptiveConcurrencyPermit(
                this, nextInFlight, ctrl.configGeneration(), ctrl.activeProbeEpoch());
    }

    private boolean maybeAdvancePendingWindow(final ControlState ctrl) {
        SampleWindow window = ctrl.activeWindow();
        if (window.isClosed()) {
            advanceClosedWindow(window);
            return true;
        }
        if (ctrl.isProbing() && isProbeExpired(ctrl)) {
            window.closeAndSnapshot();
            advanceClosedWindow(window);
            return true;
        }
        return false;
    }

    private boolean isProbeExpired(final ControlState ctrl) {
        return nanoClock.getAsLong() - ctrl.activeWindow().startNanos >= maxWindowNanos(ctrl.config());
    }

    /**
     * Update configuration bounds and mode in place while preserving live in-flight permits.
     *
     * @param updated the new effective rule configuration
     */
    public void updateConfig(final AdaptiveConcurrencyConfig updated) {
        ResolvedConfig resolved = ResolvedConfig.from(updated);
        while (true) {
            LimiterState cur = stateRef.get();
            ControlState before = cur.control();
            if (resolved.equals(before.config())) {
                return;
            }
            long now = nanoClock.getAsLong();
            ControlState after = before.withConfig(resolved, !cur.warmed(), now);
            if (stateRef.compareAndSet(cur, cur.withControl(after, cur.warmed()))) {
                before.activeWindow().closeAndSnapshot();
                return;
            }
        }
    }

    /**
     * Gets the rule key.
     *
     * @return rule key
     */
    public String getRuleKey() {
        return ruleKey;
    }

    /**
     * Gets the current dynamic concurrency limit.
     *
     * @return current limit
     */
    public int getLimit() {
        return stateRef.get().control().limit();
    }

    /**
     * Gets the current admitted in-flight count.
     *
     * @return current in-flight count
     */
    public int getInFlight() {
        return stateRef.get().inFlight();
    }

    /**
     * Gets the current observed baseline minimum RTT in nanoseconds (0 while cold).
     *
     * @return baseline RTT in nanoseconds
     */
    public long getBaseRttNanos() {
        return stateRef.get().control().baseRttNanos();
    }

    /**
     * Capture a metrics snapshot.
     *
     * <p>{@code limit}, {@code inFlight}, and {@code baseRttNanos} are read atomically from a
     * single {@link LimiterState}; cumulative {@link LongAdder} totals are best-effort eventually
     * consistent counters.</p>
     *
     * @return metrics snapshot
     */
    public AdaptiveConcurrencyMetrics.Snapshot snapshot() {
        LimiterState state = stateRef.get();
        ControlState ctrl = state.control();
        return new AdaptiveConcurrencyMetrics.Snapshot(
                ruleKey,
                ctrl.limit(),
                state.inFlight(),
                ctrl.baseRttNanos(),
                admittedTotal.sum(),
                rejectedTotal.sum(),
                wouldRejectTotal.sum(),
                increasesTotal.sum(),
                decreasesTotal.sum());
    }

    void releasePermit() {
        while (true) {
            LimiterState cur = stateRef.get();
            if (stateRef.compareAndSet(cur, cur.releaseOne())) {
                SampleWindow window = cur.control().activeWindow();
                if (window.isClosed()) {
                    advanceClosedWindow(window);
                }
                return;
            }
        }
    }

    void recordSuccess(final long rttNanos) {
        LimiterState state = stateRef.get();
        ControlState ctrl = state.control();
        recordSuccess(rttNanos, state.inFlight(), ctrl.configGeneration(), ctrl.activeProbeEpoch());
    }

    void recordSuccess(final long rttNanos, final int admittedInFlight,
                       final long admittedConfigGeneration, final long admittedProbeEpoch) {
        long boundedRtt = Math.max(MIN_RTT_FLOOR_NANOS, rttNanos);
        recordSample(boundedRtt, false, admittedInFlight, admittedConfigGeneration, admittedProbeEpoch);
    }

    void recordDrop(final int admittedInFlight,
                    final long admittedConfigGeneration, final long admittedProbeEpoch) {
        recordSample(0L, true, admittedInFlight, admittedConfigGeneration, admittedProbeEpoch);
    }

    private void recordSample(final long rttNanos, final boolean drop, final int admittedInFlight,
                              final long admittedConfigGeneration, final long admittedProbeEpoch) {
        while (true) {
            LimiterState state = stateRef.get();
            ControlState ctrl = state.control();
            if (!isSampleEligible(ctrl, admittedConfigGeneration, admittedProbeEpoch)) {
                return;
            }
            SampleWindow window = ctrl.activeWindow();
            int observedConcurrency = Math.max(admittedInFlight, state.inFlight());
            boolean recorded = drop
                    ? window.tryRecordDrop(observedConcurrency)
                    : window.tryRecordSuccess(rttNanos, observedConcurrency);
            if (recorded) {
                maybeRotateWindow(window, ctrl);
                return;
            }
            // Help advance an already-closed window before retrying on its successor.
            advanceClosedWindow(window);
        }
    }

    /**
     * Synthetic test hook evaluating supplied stats against the current live window generation
     * and marking the limiter warmed.
     *
     * @param windowGeneration synthetic window generation matching the current active window
     * @param successes synthetic success count
     * @param rttSumNanos synthetic RTT sum in nanoseconds
     * @param maxInFlight synthetic peak in-flight concurrency
     */
    void evaluateSampleWindowForGeneration(final long windowGeneration, final long successes,
                                           final long rttSumNanos, final int maxInFlight) {
        WindowStats stats = new WindowStats(successes, 0L, rttSumNanos, maxInFlight, true);
        while (true) {
            LimiterState cur = stateRef.get();
            ControlState before = cur.control();
            if (windowGeneration != before.activeWindow().generation
                    || windowGeneration <= before.lastEvaluatedGeneration()
                    || windowGeneration == Long.MAX_VALUE) {
                return;
            }
            long now = nanoClock.getAsLong();
            ControlState after = computeNextStateFromStats(
                    before, stats, windowGeneration, before.activeProbeEpoch(), now);
            if (after == before) {
                return;
            }
            if (stateRef.compareAndSet(cur, cur.withControl(after, true))) {
                before.activeWindow().closeAndSnapshot();
                recordAdjustmentMetrics(before, after);
                return;
            }
        }
    }

    private static boolean isSampleEligible(final ControlState ctrl,
                                            final long admittedConfigGeneration,
                                            final long admittedProbeEpoch) {
        return ctrl.config().mode() != Mode.DISABLED
                && ctrl.configGeneration() == admittedConfigGeneration
                && ctrl.activeProbeEpoch() == admittedProbeEpoch;
    }

    private void maybeRotateWindow(final SampleWindow window, final ControlState ctrl) {
        long now = nanoClock.getAsLong();
        ResolvedConfig cfg = ctrl.config();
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
        window.closeAndSnapshot();
        advanceClosedWindow(window);
    }

    private static int effectiveProbeSamples(final ResolvedConfig cfg) {
        return Math.min(cfg.minSamples(), MAX_PROBE_SAMPLES);
    }

    private static long maxWindowNanos(final ResolvedConfig cfg) {
        return Math.max(cfg.samplingIntervalNanos() * MAX_WINDOW_EXTENSION_MULTIPLIER, MAX_IDLE_WINDOW_NANOS);
    }

    private void advanceClosedWindow(final SampleWindow closedWindow) {
        while (true) {
            LimiterState cur = stateRef.get();
            ControlState before = cur.control();
            if (before.activeWindow() != closedWindow) {
                return;
            }
            WindowStats stats = closedWindow.closeAndSnapshot().withClosedPeak(cur.windowPeakInFlight());
            long now = nanoClock.getAsLong();
            ControlState after = computeNextStateFromStats(
                    before, stats, closedWindow.generation, closedWindow.probeEpoch, now);
            if (after == before) {
                return;
            }
            if (stateRef.compareAndSet(cur, cur.withControl(after, cur.warmed()))) {
                recordAdjustmentMetrics(before, after);
                return;
            }
        }
    }

    private void recordAdjustmentMetrics(final ControlState before, final ControlState after) {
        if (after.effectiveLimit() > before.effectiveLimit()) {
            increasesTotal.increment();
        } else if (after.effectiveLimit() < before.effectiveLimit()) {
            decreasesTotal.increment();
        }
    }

    private ControlState computeNextStateFromStats(final ControlState current, final WindowStats stats,
                                                   final long windowGeneration, final long windowProbeEpoch,
                                                   final long now) {
        if (windowGeneration <= current.lastEvaluatedGeneration()) {
            return current;
        }
        if (current.isProbing()) {
            return computeProbeNextState(current, stats, windowGeneration, windowProbeEpoch, now);
        }
        if (windowProbeEpoch > 0L) {
            return current.withNextWindow(now, windowGeneration, current.probe());
        }
        return computeNormalNextState(current, stats, windowGeneration, now);
    }

    private ControlState computeNormalNextState(final ControlState current, final WindowStats stats,
                                                final long windowGeneration, final long now) {
        ResolvedConfig cfg = current.config();
        long total = stats.successes() + stats.drops();
        if (total < cfg.minSamples()) {
            return current.withNextWindow(now, windowGeneration, current.probe());
        }
        if (shouldContractForDrops(stats.successes(), stats.drops(), total)) {
            int contracted = clamp(contractMultiplicative(current.limit()), cfg.minLimit(), cfg.maxLimit());
            return current.withLimitAndWindow(contracted, current.baseRttNanos(), current.probe(),
                    windowGeneration, now);
        }
        if (stats.successes() <= 0L) {
            return current.withNextWindow(now, windowGeneration, current.probe());
        }
        return evaluateVegasLatency(current, stats, windowGeneration, now);
    }

    private static ControlState computeProbeNextState(final ControlState current, final WindowStats stats,
                                                      final long windowGeneration, final long windowProbeEpoch,
                                                      final long now) {
        if (windowProbeEpoch != current.activeProbeEpoch()) {
            return current;
        }
        long total = stats.successes() + stats.drops();
        if (total < effectiveProbeSamples(current.config())) {
            return exitProbeWithoutChange(current, windowGeneration, now);
        }
        return finishProbeWindow(current, stats, windowGeneration, now);
    }

    private static ControlState exitProbeWithoutChange(final ControlState current,
                                                       final long windowGeneration, final long now) {
        ResolvedConfig cfg = current.config();
        int restored = clamp(current.probe().preProbeLimit(), cfg.minLimit(), cfg.maxLimit());
        return current.withLimitAndWindow(restored, current.baseRttNanos(), current.probe().exited(),
                windowGeneration, now);
    }

    private static ControlState finishProbeWindow(final ControlState current, final WindowStats stats,
                                                  final long windowGeneration, final long now) {
        ResolvedConfig cfg = current.config();
        long total = stats.successes() + stats.drops();
        int restoredBase = clamp(current.probe().preProbeLimit(), cfg.minLimit(), cfg.maxLimit());
        ProbeState exited = current.probe().exited();
        if (shouldContractForDrops(stats.successes(), stats.drops(), total)) {
            int contracted = clamp(contractMultiplicative(restoredBase), cfg.minLimit(), cfg.maxLimit());
            return current.withLimitAndWindow(contracted, current.baseRttNanos(), exited, windowGeneration, now);
        }
        if (stats.successes() <= 0L) {
            return current.withLimitAndWindow(restoredBase, current.baseRttNanos(), exited, windowGeneration, now);
        }
        long windowAvgRttNanos = Math.max(MIN_RTT_FLOOR_NANOS,
                Math.round((double) stats.rttSumNanos() / stats.successes()));
        boolean observePinnedAtMin = cfg.mode() == Mode.OBSERVE
                && current.probe().preProbeLimit() <= cfg.minLimit();
        long updatedBase = shouldReanchorBaseline(
                current.baseRttNanos(), windowAvgRttNanos, stats.maxInFlight(), cfg, observePinnedAtMin)
                ? windowAvgRttNanos
                : current.baseRttNanos();
        return current.withLimitAndWindow(restoredBase, updatedBase, exited, windowGeneration, now);
    }

    private static boolean shouldReanchorBaseline(final long existingBase, final long windowAvgRttNanos,
                                                  final int peakInFlight, final ResolvedConfig cfg,
                                                  final boolean observePinnedAtMin) {
        if (existingBase <= 0L || windowAvgRttNanos < existingBase) {
            return true;
        }
        // ENFORCE proves drain via peakInFlight <= minLimit; OBSERVE pinned at minLimit cannot reject to drain.
        return peakInFlight <= cfg.minLimit() || observePinnedAtMin;
    }

    private static boolean shouldContractForDrops(final long successes, final long drops, final long total) {
        if (drops <= 0L) {
            return false;
        }
        return successes == 0L || ((double) drops / total) >= VEGAS_DROP_RATIO_THRESHOLD;
    }

    private ControlState evaluateVegasLatency(final ControlState current, final WindowStats stats,
                                              final long windowGeneration, final long now) {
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
            return current.withLimitAndWindow(cfg.minLimit(), baseRttNanos,
                    current.probe().entered(clamped), windowGeneration, now);
        }
        return current.withLimitAndWindow(clamped, baseRttNanos,
                current.probe().withWindows(nextWindows), windowGeneration, now);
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
        int limit = current.limit();
        double logScale = Math.max(1.0d, Math.log10(Math.max(LOG_SCALE_FLOOR, limit)));
        double effectiveAlpha = Math.min(VEGAS_ALPHA * logScale, limit * ALPHA_LIMIT_CAP_RATIO);
        double effectiveBeta = Math.max(effectiveAlpha, Math.min(VEGAS_BETA * logScale, limit * BETA_LIMIT_CAP_RATIO));
        int step = Math.max(1, (int) Math.round(logScale));

        if (queueSize > effectiveBeta) {
            if (avgRtt >= baseRttNanos * SEVERE_LATENCY_MULTIPLIER) {
                return contractMultiplicative(limit);
            }
            return limit - step;
        }
        if (queueSize < effectiveAlpha && peakInFlight >= Math.ceil(limit * UTILIZATION_GROWTH_THRESHOLD)) {
            return limit + step;
        }
        return limit;
    }

    private static int contractMultiplicative(final int limit) {
        int scaled = (int) Math.floor(limit * VEGAS_BACKOFF_RATIO);
        return Math.min(limit - 1, scaled);
    }

    private static int clamp(final int value, final int min, final int max) {
        return Math.max(min, Math.min(max, value));
    }

    private record LimiterState(ControlState control, int inFlight, int windowPeakInFlight, boolean warmed) {

        LimiterState admitNext() {
            int nextInFlight = inFlight + 1;
            return new LimiterState(control, nextInFlight, Math.max(windowPeakInFlight, nextInFlight), true);
        }

        LimiterState releaseOne() {
            int nextInFlight = inFlight > 0 ? inFlight - 1 : 0;
            return new LimiterState(control, nextInFlight, windowPeakInFlight, warmed);
        }

        LimiterState withControl(final ControlState nextControl, final boolean nextWarmed) {
            return new LimiterState(nextControl, inFlight, 0, nextWarmed);
        }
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
    }

    private record ControlState(
            ResolvedConfig config,
            int limit,
            long baseRttNanos,
            long configGeneration,
            ProbeState probe,
            SampleWindow activeWindow,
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

        ControlState withNextWindow(final long now, final long windowGeneration, final ProbeState nextProbe) {
            SampleWindow nextWindow = new SampleWindow(now, windowGeneration + 1L, nextProbe.activeEpoch());
            return new ControlState(config, limit, baseRttNanos, configGeneration, nextProbe,
                    nextWindow, windowGeneration);
        }

        ControlState withLimitAndWindow(final int nextLimit, final long nextBaseRtt,
                                        final ProbeState nextProbe, final long windowGeneration,
                                        final long now) {
            SampleWindow nextWindow = new SampleWindow(now, windowGeneration + 1L, nextProbe.activeEpoch());
            return new ControlState(config, nextLimit, nextBaseRtt, configGeneration, nextProbe,
                    nextWindow, windowGeneration);
        }

        ControlState withConfig(final ResolvedConfig updated, final boolean cold, final long now) {
            long nextConfigGen = configGeneration + 1L;
            long nextLastEvaluated = Math.max(lastEvaluatedGeneration, activeWindow.generation);
            SampleWindow nextWindow = new SampleWindow(now, nextLastEvaluated + 1L, 0L);
            if (cold) {
                // Keep epochCounter monotonic across cold reloads so old probe epochs can never collide.
                return new ControlState(updated, updated.initialLimit(), 0L, nextConfigGen,
                        probe.exited(), nextWindow, nextLastEvaluated);
            }
            if (isProbing()) {
                int restored = clamp(probe.preProbeLimit(), updated.minLimit(), updated.maxLimit());
                return new ControlState(updated, restored, baseRttNanos, nextConfigGen,
                        probe.exited(), nextWindow, nextLastEvaluated);
            }
            int clamped = clamp(limit, updated.minLimit(), updated.maxLimit());
            ProbeState nextProbe = updated.probeIntervalWindows() <= 0 ? probe.exited() : probe;
            return new ControlState(updated, clamped, baseRttNanos, nextConfigGen,
                    nextProbe, nextWindow, nextLastEvaluated);
        }
    }

    private record ResolvedConfig(
            Mode mode,
            int minLimit,
            int maxLimit,
            int initialLimit,
            long samplingIntervalNanos,
            int minSamples,
            int probeIntervalWindows) {

        static ResolvedConfig from(final AdaptiveConcurrencyConfig cfg) {
            Mode mode = cfg.resolveMode();
            int min = Math.max(1, cfg.getMinLimit());
            int max = Math.max(min, Math.min(AdaptiveConcurrencyConfig.MAX_ALLOWED_LIMIT, cfg.getMaxLimit()));
            int initial = clamp(cfg.resolveInitialLimit(), min, max);
            long intervalMillis = Math.max(AdaptiveConcurrencyConfig.MIN_SAMPLING_INTERVAL_MILLIS,
                    Math.min(AdaptiveConcurrencyConfig.MAX_SAMPLING_INTERVAL_MILLIS, cfg.getSamplingIntervalMillis()));
            int samples = Math.max(1, Math.min(AdaptiveConcurrencyConfig.MAX_ALLOWED_MIN_SAMPLES, cfg.getMinSamples()));
            int probeWindows = Math.max(0, Math.min(
                    AdaptiveConcurrencyConfig.MAX_ALLOWED_PROBE_INTERVAL_WINDOWS, cfg.getProbeIntervalWindows()));
            return new ResolvedConfig(mode, min, max, initial, TimeUnit.MILLISECONDS.toNanos(intervalMillis),
                    samples, probeWindows);
        }
    }

    private record WindowStats(
            long successes,
            long drops,
            long rttSumNanos,
            int maxInFlight,
            boolean closed) {

        private static final WindowStats EMPTY = new WindowStats(0L, 0L, 0L, 0, false);

        WindowStats addSuccess(final long rttNanos, final int concurrency) {
            return new WindowStats(successes + 1L, drops, rttSumNanos + rttNanos,
                    Math.max(maxInFlight, concurrency), false);
        }

        WindowStats addDrop(final int concurrency) {
            return new WindowStats(successes, drops + 1L, rttSumNanos,
                    Math.max(maxInFlight, concurrency), false);
        }

        WindowStats withClosedPeak(final int peak) {
            if (closed && peak <= maxInFlight) {
                return this;
            }
            return new WindowStats(successes, drops, rttSumNanos, Math.max(maxInFlight, peak), true);
        }

        WindowStats close() {
            return new WindowStats(successes, drops, rttSumNanos, maxInFlight, true);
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

        private boolean isClosed() {
            return stats.get().closed();
        }

        private boolean tryRecordSuccess(final long rttNanos, final int concurrency) {
            while (true) {
                WindowStats cur = stats.get();
                if (cur.closed()) {
                    return false;
                }
                if (stats.compareAndSet(cur, cur.addSuccess(rttNanos, concurrency))) {
                    return true;
                }
            }
        }

        private boolean tryRecordDrop(final int concurrency) {
            while (true) {
                WindowStats cur = stats.get();
                if (cur.closed()) {
                    return false;
                }
                if (stats.compareAndSet(cur, cur.addDrop(concurrency))) {
                    return true;
                }
            }
        }

        private WindowStats closeAndSnapshot() {
            return stats.updateAndGet(cur -> cur.closed() ? cur : cur.close());
        }
    }
}

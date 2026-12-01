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

    private static final int LOG_SCALE_FLOOR = 10;

    private static final double ALPHA_LIMIT_CAP_RATIO = 0.25d;

    private static final double BETA_LIMIT_CAP_RATIO = 0.50d;

    private static final double UTILIZATION_GROWTH_THRESHOLD = 0.50d;

    private static final double SEVERE_LATENCY_MULTIPLIER = 2.0d;

    private static final int LIGHT_LOAD_RECALIBRATION_WINDOWS = 10;

    private static final long BASE_RTT_RECALIBRATION_DIVISOR = 4L;

    private final String group;

    private final LongSupplier nanoClock;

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
        this(group, config, System::nanoTime);
    }

    /**
     * Instantiates a new limiter with an injectable monotonic clock for deterministic tests.
     *
     * @param group the group key
     * @param config initial validated configuration
     * @param nanoClock monotonic nanosecond clock
     */
    public AdaptiveConcurrencyLimiter(final String group, final AdaptiveConcurrencyConfig config,
                                      final LongSupplier nanoClock) {
        this.group = Objects.requireNonNull(group, "group");
        this.nanoClock = Objects.requireNonNull(nanoClock, "nanoClock");
        ResolvedConfig resolved = ResolvedConfig.from(config);
        this.controlState = new AtomicReference<>(new ControlState(resolved, resolved.initialLimit(), 0L, 0));
        this.activeWindow = new AtomicReference<>(new SampleWindow(nanoClock.getAsLong()));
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
        int limitSnapshot = controlState.get().limit();
        if (requestMode == Mode.OBSERVE) {
            int active = inFlight.incrementAndGet();
            recordPeakInFlight(active);
            admittedTotal.increment();
            if (active > limitSnapshot) {
                wouldRejectTotal.increment();
            }
            return new AdaptiveConcurrencyPermit(this, nanoClock.getAsLong());
        }
        while (true) {
            int current = inFlight.get();
            if (current >= limitSnapshot) {
                rejectedTotal.increment();
                return null;
            }
            if (inFlight.compareAndSet(current, current + 1)) {
                recordPeakInFlight(current + 1);
                admittedTotal.increment();
                return new AdaptiveConcurrencyPermit(this, nanoClock.getAsLong());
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
        controlState.updateAndGet(cur -> cur.withConfig(resolved));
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
        long boundedRtt = Math.max(MIN_RTT_FLOOR_NANOS, rttNanos);
        while (true) {
            SampleWindow window = activeWindow.get();
            if (window.tryRecordSuccess(boundedRtt)) {
                maybeRotateWindow(window);
                return;
            }
        }
    }

    void recordDrop() {
        while (true) {
            SampleWindow window = activeWindow.get();
            if (window.tryRecordDrop()) {
                maybeRotateWindow(window);
                return;
            }
        }
    }

    private void recordPeakInFlight(final int active) {
        SampleWindow window = activeWindow.get();
        window.tryRecordInFlight(active);
    }

    private void maybeRotateWindow(final SampleWindow window) {
        long now = nanoClock.getAsLong();
        if (now - window.startNanos < controlState.get().config().samplingIntervalNanos()) {
            return;
        }
        if (activeWindow.compareAndSet(window, new SampleWindow(now))) {
            WindowStats closed = window.closeAndSnapshot();
            evaluateWindow(closed);
        }
    }

    private void evaluateWindow(final WindowStats stats) {
        ControlState before;
        ControlState after;
        do {
            before = controlState.get();
            after = computeNextState(before, stats);
            if (after == before) {
                return;
            }
        } while (!controlState.compareAndSet(before, after));

        if (after.limit() > before.limit()) {
            increasesTotal.increment();
        } else if (after.limit() < before.limit()) {
            decreasesTotal.increment();
        }
    }

    private static ControlState computeNextState(final ControlState current, final WindowStats stats) {
        ResolvedConfig cfg = current.config();
        long total = stats.successes() + stats.drops();
        if (total < cfg.minSamples()) {
            return current;
        }
        if (shouldContractForDrops(stats.successes(), stats.drops(), total, cfg)) {
            int contracted = clamp(contractMultiplicative(current.limit(), cfg), cfg.minLimit(), cfg.maxLimit());
            return new ControlState(cfg, contracted, current.baseRttNanos(), 0);
        }
        if (stats.successes() <= 0L) {
            return current;
        }
        return evaluateVegasLatency(current, stats);
    }

    private static boolean shouldContractForDrops(final long successes, final long drops,
                                                  final long total, final ResolvedConfig cfg) {
        if (drops <= 0L) {
            return false;
        }
        return successes == 0L || ((double) drops / total) >= cfg.dropRatioThreshold();
    }

    private static ControlState evaluateVegasLatency(final ControlState current, final WindowStats stats) {
        ResolvedConfig cfg = current.config();
        long windowMinRtt = Math.max(MIN_RTT_FLOOR_NANOS, stats.minRttNanos());
        double avgRtt = Math.max(windowMinRtt, (double) stats.rttSumNanos() / stats.successes());
        BaselineUpdate baseline = updateBaselineRtt(current, windowMinRtt, stats.maxInFlight());

        double ratio = Math.min(1.0d, (double) baseline.baseRttNanos() / avgRtt);
        double queueSize = current.limit() * (1.0d - ratio);
        int candidateLimit = computeNextLimit(current, queueSize, avgRtt, baseline.baseRttNanos(), stats.maxInFlight());
        int clamped = clamp(candidateLimit, cfg.minLimit(), cfg.maxLimit());
        return new ControlState(cfg, clamped, baseline.baseRttNanos(), baseline.lightLoadWindows());
    }

    private static BaselineUpdate updateBaselineRtt(final ControlState current, final long windowMinRtt,
                                                    final int peakInFlight) {
        long existingBase = current.baseRttNanos();
        if (existingBase <= 0L || windowMinRtt < existingBase) {
            return new BaselineUpdate(windowMinRtt, 0);
        }
        if (peakInFlight < current.limit() && peakInFlight <= current.config().minLimit()) {
            int nextCount = current.consecutiveLightLoadWindows() + 1;
            if (nextCount >= LIGHT_LOAD_RECALIBRATION_WINDOWS) {
                long recalibrated = existingBase + (windowMinRtt - existingBase) / BASE_RTT_RECALIBRATION_DIVISOR;
                return new BaselineUpdate(recalibrated, 0);
            }
            return new BaselineUpdate(existingBase, nextCount);
        }
        return new BaselineUpdate(existingBase, 0);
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

    private record BaselineUpdate(long baseRttNanos, int lightLoadWindows) {
    }

    private record ControlState(
            ResolvedConfig config,
            int limit,
            long baseRttNanos,
            int consecutiveLightLoadWindows) {

        ControlState withConfig(final ResolvedConfig updated) {
            int clamped = clamp(limit, updated.minLimit(), updated.maxLimit());
            return new ControlState(updated, clamped, baseRttNanos, consecutiveLightLoadWindows);
        }
    }

    private record ResolvedConfig(
            int minLimit,
            int maxLimit,
            int initialLimit,
            long samplingIntervalNanos,
            int minSamples,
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
            int alpha = Math.max(1, cfg.getAlpha());
            int beta = Math.max(alpha, cfg.getBeta());
            double backoff = resolveBackoff(cfg.getBackoffRatio());
            double dropRatio = resolveDropRatio(cfg.getDropRatioThreshold());
            return new ResolvedConfig(min, max, initial, TimeUnit.MILLISECONDS.toNanos(intervalMillis),
                    samples, alpha, beta, backoff, dropRatio);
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
            long minRttNanos,
            int maxInFlight,
            boolean closed) {

        private static final WindowStats EMPTY = new WindowStats(0L, 0L, 0L, Long.MAX_VALUE, 0, false);

        WindowStats addSuccess(final long rttNanos) {
            return new WindowStats(successes + 1L, drops, rttSumNanos + rttNanos,
                    Math.min(minRttNanos, rttNanos), maxInFlight, false);
        }

        WindowStats addDrop() {
            return new WindowStats(successes, drops + 1L, rttSumNanos, minRttNanos, maxInFlight, false);
        }

        WindowStats withPeakInFlight(final int active) {
            return active <= maxInFlight
                    ? this
                    : new WindowStats(successes, drops, rttSumNanos, minRttNanos, active, false);
        }

        WindowStats close() {
            return new WindowStats(successes, drops, rttSumNanos, minRttNanos, maxInFlight, true);
        }
    }

    private static final class SampleWindow {

        private final long startNanos;

        private final AtomicReference<WindowStats> stats = new AtomicReference<>(WindowStats.EMPTY);

        private SampleWindow(final long startNanos) {
            this.startNanos = startNanos;
        }

        private boolean tryRecordSuccess(final long rttNanos) {
            while (true) {
                WindowStats cur = stats.get();
                if (cur.closed()) {
                    return false;
                }
                if (stats.compareAndSet(cur, cur.addSuccess(rttNanos))) {
                    return true;
                }
            }
        }

        private boolean tryRecordDrop() {
            while (true) {
                WindowStats cur = stats.get();
                if (cur.closed()) {
                    return false;
                }
                if (stats.compareAndSet(cur, cur.addDrop())) {
                    return true;
                }
            }
        }

        private void tryRecordInFlight(final int active) {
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

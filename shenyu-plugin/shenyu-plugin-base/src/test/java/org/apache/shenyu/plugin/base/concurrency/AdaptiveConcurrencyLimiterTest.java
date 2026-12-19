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
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.LongSupplier;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Deterministic unit tests for {@link AdaptiveConcurrencyLimiter}.
 */
public final class AdaptiveConcurrencyLimiterTest {

    private static final long MILLIS = 1_000_000L;

    @Test
    void testHealthySlowFailingRecoveringConvergence() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 60, 20);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("svc-a", cfg, clock::get);

        // Phase 1: Healthy upstream (10ms) under high utilization -> conservative growth.
        for (int w = 0; w < 6; w++) {
            runWindow(limiter, clock, Mode.ENFORCE, limiter.getLimit(), 25, 10L * MILLIS, 0);
        }
        int healthyLimit = limiter.getLimit();
        assertTrue(healthyLimit > 20 && healthyLimit <= 60, "Healthy limit should grow conservatively: " + healthyLimit);

        // Phase 2: Slow upstream (80ms, 8x baseline) -> contracts rapidly and bounds in-flight.
        for (int w = 0; w < 8; w++) {
            runWindow(limiter, clock, Mode.ENFORCE, limiter.getLimit(), 25, 80L * MILLIS, 0);
        }
        int slowLimit = limiter.getLimit();
        assertTrue(slowLimit < healthyLimit / 2, "Slow upstream should contract significantly: " + slowLimit + " vs " + healthyLimit);
        assertTrue(slowLimit >= cfg.getMinLimit());

        // Phase 3: Failing upstream (5xx / timeouts) -> contracts further to floor without poisoning baseRtt.
        long baseBeforeFailures = limiter.getBaseRttNanos();
        for (int w = 0; w < 6; w++) {
            runWindow(limiter, clock, Mode.ENFORCE, limiter.getLimit(), 25, 2L * MILLIS, 20);
        }
        int failingLimit = limiter.getLimit();
        assertTrue(failingLimit <= slowLimit && failingLimit >= cfg.getMinLimit());
        assertEquals(baseBeforeFailures, limiter.getBaseRttNanos(), "Fast failures must not lower baseRtt");

        // Phase 4: Recovering upstream (back to 10ms) -> recovers conservatively without overshoot.
        int previous = failingLimit;
        for (int w = 0; w < 10; w++) {
            runWindow(limiter, clock, Mode.ENFORCE, limiter.getLimit(), 25, 10L * MILLIS, 0);
            int current = limiter.getLimit();
            assertTrue(current >= previous, "Recovery should be monotonic at 10ms: " + current + " vs " + previous);
            assertTrue(current - previous <= 3, "Recovery step should stay conservative: " + (current - previous));
            previous = current;
        }
        assertTrue(limiter.getLimit() > failingLimit);
        assertEquals(0, limiter.getInFlight());
    }

    @Test
    void testSustainedSaturationDoesNotCreepLimitUpward() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 200, 25);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("saturated", cfg, clock::get);

        // Establish 10ms unloaded baseline first.
        runWindow(limiter, clock, Mode.ENFORCE, 20, 25, 10L * MILLIS, 0);

        // Sustained saturation: RTT = max(10ms, limit ms) for 600 windows.
        for (int w = 0; w < 600; w++) {
            int active = limiter.getLimit();
            long rttNanos = Math.max(10L, active) * MILLIS;
            runWindow(limiter, clock, Mode.ENFORCE, active, 25, rttNanos, 0);
        }
        assertTrue(limiter.getLimit() <= 30,
                "Sustained saturation must not drift limit upward via baseRtt aging, got: " + limiter.getLimit());
    }

    @Test
    void testSustainedSaturationAtMinLimitDoesNotDriftBaseRtt() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 40, 4);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("min-saturated", cfg, clock::get);

        // Establish 10ms baseline, then run 30 saturated windows at peakInFlight == limit == minLimit (4) with 60ms RTT.
        runWindow(limiter, clock, Mode.ENFORCE, 4, 25, 10L * MILLIS, 0);
        long baseline = limiter.getBaseRttNanos();
        for (int w = 0; w < 30; w++) {
            runWindow(limiter, clock, Mode.ENFORCE, 4, 25, 60L * MILLIS, 0);
        }
        assertEquals(baseline, limiter.getBaseRttNanos(),
                "Saturated windows at limit == minLimit must not recalibrate baseRtt upward");
        assertEquals(4, limiter.getLimit());
    }

    @Test
    void testColdStartSparseTrafficAndLowUtilizationKeepSafeLimit() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 200, 20);
        cfg.setMinSamples(20);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("sparse", cfg, clock::get);

        // Sparse traffic (< minSamples) keeps initialLimit.
        for (int w = 0; w < 10; w++) {
            runWindow(limiter, clock, Mode.ENFORCE, 5, 10, 5L * MILLIS, 0);
            assertEquals(20, limiter.getLimit());
        }

        // Enough samples but low utilization (inFlight = 2 << 50% of 20) does not blindly inflate limit.
        for (int w = 0; w < 10; w++) {
            runWindow(limiter, clock, Mode.ENFORCE, 2, 25, 5L * MILLIS, 0);
            assertEquals(20, limiter.getLimit());
        }
    }

    @Test
    void testObserveModeNeverRejectsAndTracksWouldReject() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.OBSERVE, 2, 10, 2);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("obs", cfg, clock::get);

        List<AdaptiveConcurrencyPermit> permits = new ArrayList<>();
        for (int i = 0; i < 5; i++) {
            AdaptiveConcurrencyPermit permit = limiter.tryAcquire(Mode.OBSERVE);
            assertNotNull(permit);
            permits.add(permit);
        }
        assertEquals(5, limiter.getInFlight());
        assertEquals(3L, limiter.snapshot().wouldReject());
        assertEquals(0L, limiter.snapshot().rejected());
        permits.forEach(AdaptiveConcurrencyPermit::release);
        assertEquals(0, limiter.getInFlight());
    }

    @Test
    void testEnforceModeRejectsAtLimitAndReleasesExactlyOnce() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 2, 10, 2);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("enf", cfg, clock::get);

        AdaptiveConcurrencyPermit p1 = limiter.tryAcquire(Mode.ENFORCE);
        AdaptiveConcurrencyPermit p2 = limiter.tryAcquire(Mode.ENFORCE);
        assertNotNull(p1);
        assertNotNull(p2);
        assertNull(limiter.tryAcquire(Mode.ENFORCE));
        assertEquals(1L, limiter.snapshot().rejected());

        // Double release must not decrement twice.
        p1.release();
        p1.release();
        assertEquals(1, limiter.getInFlight());

        AdaptiveConcurrencyPermit p3 = limiter.tryAcquire(Mode.ENFORCE);
        assertNotNull(p3);
        p2.release();
        p3.release();
        assertEquals(0, limiter.getInFlight());
    }

    @Test
    void testConcurrentAcquireAndReleaseNeverExceedsLimitOrLeaks() throws InterruptedException {
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 8, 8, 8);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("concurrent", cfg);
        int threads = 8;
        int iterationsPerThread = 2000;
        ExecutorService pool = Executors.newFixedThreadPool(threads);
        CountDownLatch start = new CountDownLatch(1);
        CountDownLatch done = new CountDownLatch(threads);
        AtomicInteger maxObserved = new AtomicInteger(0);

        for (int t = 0; t < threads; t++) {
            pool.execute(() -> {
                try {
                    start.await();
                    for (int i = 0; i < iterationsPerThread; i++) {
                        AdaptiveConcurrencyPermit permit = limiter.tryAcquire(Mode.ENFORCE);
                        if (Objects.nonNull(permit)) {
                            maxObserved.accumulateAndGet(limiter.getInFlight(), Math::max);
                            permit.recordSuccess();
                            permit.release();
                            permit.release();
                        }
                    }
                } catch (InterruptedException ex) {
                    Thread.currentThread().interrupt();
                } finally {
                    done.countDown();
                }
            });
        }
        start.countDown();
        assertTrue(done.await(15, TimeUnit.SECONDS));
        pool.shutdownNow();
        assertTrue(maxObserved.get() <= 8, "Observed in-flight exceeded limit: " + maxObserved.get());
        assertEquals(0, limiter.getInFlight());
    }

    @Test
    void testUpdateConfigClampsLimitAndPreservesInFlightPermits() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 100, 50);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("reconfig", cfg, clock::get);

        List<AdaptiveConcurrencyPermit> held = new ArrayList<>();
        for (int i = 0; i < 15; i++) {
            held.add(limiter.tryAcquire(Mode.ENFORCE));
        }
        AdaptiveConcurrencyConfig tighter = baseConfig(Mode.ENFORCE, 4, 10, 8);
        limiter.updateConfig(tighter);
        assertEquals(10, limiter.getLimit());
        assertEquals(15, limiter.getInFlight());
        // No new permits admitted while existing in-flight exceeds reduced limit.
        assertNull(limiter.tryAcquire(Mode.ENFORCE));

        held.forEach(AdaptiveConcurrencyPermit::release);
        assertEquals(0, limiter.getInFlight());
    }

    @Test
    void testConcurrentIdenticalRttWritersNeverProduceFalseDecreases() throws InterruptedException {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 60, 20);
        cfg.setMinSamples(10);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("coherent", cfg, clock::get);

        // Seed baseline 10ms.
        runWindow(limiter, clock, Mode.ENFORCE, 10, 15, 10L * MILLIS, 0);
        assertEquals(0L, limiter.snapshot().decreases());

        int threads = 8;
        ExecutorService pool = Executors.newFixedThreadPool(threads);
        for (int w = 0; w < 20; w++) {
            CountDownLatch start = new CountDownLatch(1);
            CountDownLatch done = new CountDownLatch(threads);
            for (int t = 0; t < threads; t++) {
                pool.execute(() -> {
                    try {
                        start.await();
                        for (int i = 0; i < 40; i++) {
                            limiter.recordSuccess(10L * MILLIS);
                        }
                    } catch (InterruptedException ex) {
                        Thread.currentThread().interrupt();
                    } finally {
                        done.countDown();
                    }
                });
            }
            start.countDown();
            assertTrue(done.await(10, TimeUnit.SECONDS));
            clock.addAndGet(1_000L * MILLIS);
            limiter.recordSuccess(10L * MILLIS);
        }
        pool.shutdownNow();
        assertEquals(0L, limiter.snapshot().decreases(),
                "Identical 10ms RTT samples under concurrent writers must never trigger false decreases");
    }

    @Test
    void testDispersedHealthyLatencyDistributionDoesNotCollapseLimit() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 100, 20);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("dispersed", cfg, clock::get);

        // Bimodal healthy latency (5ms & 25ms -> 15ms mean) with occasional 1ms fast cache hits.
        long[] healthySamples = {
                1L * MILLIS, 5L * MILLIS, 5L * MILLIS, 5L * MILLIS, 5L * MILLIS,
                5L * MILLIS, 5L * MILLIS, 5L * MILLIS, 5L * MILLIS, 5L * MILLIS,
                5L * MILLIS, 5L * MILLIS, 5L * MILLIS, 25L * MILLIS, 25L * MILLIS,
                25L * MILLIS, 25L * MILLIS, 25L * MILLIS, 25L * MILLIS, 25L * MILLIS,
                25L * MILLIS, 25L * MILLIS, 25L * MILLIS, 25L * MILLIS, 25L * MILLIS,
        };
        for (int w = 0; w < 20; w++) {
            runWindowSamples(limiter, clock, Mode.ENFORCE, limiter.getLimit(), healthySamples);
        }
        assertTrue(limiter.getLimit() >= 20,
                "Dispersed healthy RTT distribution must not collapse limit, got: " + limiter.getLimit());
        assertEquals(0, limiter.getInFlight());
    }

    @Test
    void testSlowUpstreamExtendsWindowInsteadOfFreezingLimit() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 40, 4);
        cfg.setSamplingIntervalMillis(1000L);
        cfg.setMinSamples(20);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("slow-upstream", cfg, clock::get);

        // With limit=4 and 300ms RTT, max throughput is ~13 req/s (< minSamples=20 in 1s).
        // Extended windows must accumulate across 1s ticks rather than discarding forever.
        for (int wave = 0; wave < 15; wave++) {
            runWaveWithoutForcedRotation(limiter, clock, Mode.ENFORCE, 4, 4, 300L * MILLIS);
        }
        assertTrue(limiter.getLimit() > 4,
                "Slow upstream below 20 req/s must extend window and grow above minLimit, got: " + limiter.getLimit());

        // Idle timeout (>60s) resets under-sampled window safely without mutating limit.
        final int beforeIdle = limiter.getLimit();
        AdaptiveConcurrencyPermit stalePermit = limiter.tryAcquire(Mode.ENFORCE);
        assertNotNull(stalePermit);
        clock.addAndGet(TimeUnit.SECONDS.toNanos(65L));
        stalePermit.recordSuccess();
        stalePermit.release();
        assertEquals(beforeIdle, limiter.getLimit());
        assertEquals(0, limiter.getInFlight());
    }

    @Test
    void testPermanentLatencyShiftRecoversViaPeriodicProbe() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 60, 20);
        cfg.setProbeIntervalWindows(60);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("perm-shift", cfg, clock::get);

        // Seed 10ms baseline.
        runWindow(limiter, clock, Mode.ENFORCE, 20, 25, 10L * MILLIS, 0);
        assertEquals(10L * MILLIS, limiter.getBaseRttNanos());

        // Permanently shift upstream latency to 25ms -> contracts to minLimit=4, then probes at 60 windows.
        boolean collapsedToMin = false;
        for (int w = 0; w < 68; w++) {
            int active = Math.min(limiter.getLimit(), 4);
            runWindow(limiter, clock, Mode.ENFORCE, limiter.getLimit(), 25, 25L * MILLIS, 0);
            if (limiter.getLimit() == cfg.getMinLimit() && active > 0) {
                collapsedToMin = true;
            }
        }
        assertTrue(collapsedToMin, "Expected permanent latency shift to contract to minLimit before probe");
        assertEquals(25L * MILLIS, limiter.getBaseRttNanos(),
                "Periodic baseline probe must re-anchor baseRtt to 25ms");
        assertTrue(limiter.getLimit() > cfg.getMinLimit(),
                "After re-anchoring baseRtt, limit must recover above minLimit, got: " + limiter.getLimit());
    }

    @Test
    void testConcurrentWritersAndConcurrentWindowRotationNeverProduceFalseDecreases() throws InterruptedException {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 60, 20);
        cfg.setMinSamples(10);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("concurrent-rotate", cfg, clock::get);

        runWindow(limiter, clock, Mode.ENFORCE, 10, 15, 10L * MILLIS, 0);
        assertEquals(0L, limiter.snapshot().decreases());

        int writers = 6;
        ExecutorService pool = Executors.newFixedThreadPool(writers + 1);
        CountDownLatch start = new CountDownLatch(1);
        CountDownLatch done = new CountDownLatch(writers);
        AtomicInteger stopClock = new AtomicInteger(0);
        for (int t = 0; t < writers; t++) {
            pool.execute(() -> {
                try {
                    start.await();
                    for (int i = 0; i < 600; i++) {
                        limiter.recordSuccess(10L * MILLIS);
                    }
                } catch (InterruptedException ex) {
                    Thread.currentThread().interrupt();
                } finally {
                    done.countDown();
                }
            });
        }
        pool.execute(() -> {
            try {
                start.await();
                while (stopClock.get() == 0) {
                    clock.addAndGet(1_000L * MILLIS);
                    Thread.yield();
                }
            } catch (InterruptedException ex) {
                Thread.currentThread().interrupt();
            }
        });
        start.countDown();
        assertTrue(done.await(15, TimeUnit.SECONDS));
        stopClock.set(1);
        pool.shutdownNow();
        assertEquals(0L, limiter.snapshot().decreases(),
                "Concurrent writers racing with live window rotation must never produce false decreases");
    }

    @Test
    void testPreProbeCarryoverRequestsCannotFalselyReanchorBaseline() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 60, 20);
        cfg.setProbeIntervalWindows(60);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("carryover", cfg, clock::get);

        // Run 59 windows at 10ms so the next window triggers periodic baseline probing.
        for (int w = 0; w < 59; w++) {
            runWindow(limiter, clock, Mode.ENFORCE, limiter.getLimit(), 25, 10L * MILLIS, 0);
        }
        assertEquals(10L * MILLIS, limiter.getBaseRttNanos());
        assertTrue(limiter.getLimit() >= 20);

        // Hold 15 pre-probe carryover permits while closing window 60 into probe entry (limit -> 4).
        final List<AdaptiveConcurrencyPermit> carryover = new ArrayList<>();
        for (int i = 0; i < 15; i++) {
            AdaptiveConcurrencyPermit held = limiter.tryAcquire(Mode.ENFORCE);
            assertNotNull(held);
            carryover.add(held);
        }
        runWindow(limiter, clock, Mode.OBSERVE, 5, 25, 10L * MILLIS, 0);
        assertEquals(cfg.getMinLimit(), limiter.getLimit(), "Window 60 must enter probe mode");

        // Advance past probe RTT & sampling interval and complete carryover permits at saturated 80ms RTT.
        clock.addAndGet(80L * MILLIS);
        for (AdaptiveConcurrencyPermit held : carryover) {
            held.recordSuccess();
            held.release();
        }
        clock.addAndGet(1_000L * MILLIS);
        assertEquals(10L * MILLIS, limiter.getBaseRttNanos(),
                "Pre-probe carryover completions must not re-anchor baseline to saturated RTT");

        // Now complete drained probe samples at 10ms -> restores normal limit cleanly.
        runWindow(limiter, clock, Mode.ENFORCE, cfg.getMinLimit(), 25, 10L * MILLIS, 0);
        assertEquals(10L * MILLIS, limiter.getBaseRttNanos());
        assertTrue(limiter.getLimit() >= 20, "Limit must restore cleanly after drained probe: " + limiter.getLimit());
        assertEquals(0, limiter.getInFlight());
    }

    @Test
    void testStaleOlderWindowEvaluationCannotAbortNewlyStartedProbe() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 60, 20);
        cfg.setProbeIntervalWindows(60);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("stale-gen", cfg, clock::get);

        for (int w = 0; w < 60; w++) {
            runWindow(limiter, clock, Mode.ENFORCE, limiter.getLimit(), 25, 10L * MILLIS, 0);
        }
        assertEquals(cfg.getMinLimit(), limiter.getLimit(), "Expected limiter to be in probe mode");

        // Simulate an older paused thread evaluating window generation 0 out of order.
        limiter.evaluateSampleWindowForGeneration(0L, 25L, 25L * 50L * MILLIS, 4);
        assertEquals(cfg.getMinLimit(), limiter.getLimit(),
                "Stale older window evaluation must not prematurely abort an active probe");
        assertEquals(10L * MILLIS, limiter.getBaseRttNanos());
    }

    @Test
    void testExpiredProbeRestoresLimitOnAdmissionWithoutSampledCompletion() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 60, 20);
        cfg.setProbeIntervalWindows(60);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("expired-probe", cfg, clock::get);

        for (int w = 0; w < 60; w++) {
            runWindow(limiter, clock, Mode.ENFORCE, limiter.getLimit(), 25, 10L * MILLIS, 0);
        }
        assertEquals(cfg.getMinLimit(), limiter.getLimit());

        // Only ignored samples arrive inside the probe window, then traffic goes idle past 60s.
        AdaptiveConcurrencyPermit ignored = limiter.tryAcquire(Mode.ENFORCE);
        assertNotNull(ignored);
        ignored.ignoreSample();
        ignored.release();
        clock.addAndGet(TimeUnit.SECONDS.toNanos(65L));

        // Next admission restores preProbeLimit immediately without requiring a sampled completion.
        final List<AdaptiveConcurrencyPermit> admitted = new ArrayList<>();
        for (int i = 0; i < 10; i++) {
            AdaptiveConcurrencyPermit permit = limiter.tryAcquire(Mode.ENFORCE);
            assertNotNull(permit, "Expired probe must restore limit on admission instead of locking at minLimit");
            admitted.add(permit);
        }
        assertTrue(limiter.getLimit() >= 20);
        admitted.forEach(AdaptiveConcurrencyPermit::release);
        assertEquals(0, limiter.getInFlight());
    }

    @Test
    void testSlowProbeAPermitDoesNotContaminateProbeB() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 60, 20);
        cfg.setProbeIntervalWindows(60);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("probe-epoch", cfg, clock::get);

        // Enter Probe A after 60 windows at 10ms.
        for (int w = 0; w < 60; w++) {
            runWindow(limiter, clock, Mode.ENFORCE, limiter.getLimit(), 25, 10L * MILLIS, 0);
        }
        assertEquals(cfg.getMinLimit(), limiter.getLimit());

        // Acquire a slow permit during Probe A, complete Probe A cleanly via MAX_PROBE_SAMPLES, and advance until Probe B starts.
        final AdaptiveConcurrencyPermit slowProbeAPermit = limiter.tryAcquire(Mode.ENFORCE);
        assertNotNull(slowProbeAPermit);
        runWaveWithoutForcedRotation(limiter, clock, Mode.OBSERVE, cfg.getMinLimit(),
                AdaptiveConcurrencyLimiter.MAX_PROBE_SAMPLES, 10L * MILLIS);
        assertEquals(10L * MILLIS, limiter.getBaseRttNanos());
        assertTrue(limiter.getLimit() >= 20);

        for (int w = 0; w < 60; w++) {
            runWindow(limiter, clock, Mode.OBSERVE, limiter.getLimit(), 25, 10L * MILLIS, 0);
        }
        assertEquals(cfg.getMinLimit(), limiter.getLimit(), "Expected limiter to enter Probe B");

        // Completing slowProbeAPermit inside Probe B (>60s elapsed!) must not pollute or close Probe B.
        slowProbeAPermit.recordSuccess();
        slowProbeAPermit.release();
        assertEquals(10L * MILLIS, limiter.getBaseRttNanos(),
                "Slow Probe A completion must not re-anchor Probe B baseline");

        runWindow(limiter, clock, Mode.ENFORCE, cfg.getMinLimit(), 25, 10L * MILLIS, 0);
        assertEquals(10L * MILLIS, limiter.getBaseRttNanos());
        assertTrue(limiter.getLimit() >= 20);
        assertEquals(0, limiter.getInFlight());
    }

    @Test
    void testProbeExitsImmediatelyAtProbeSamplesWithoutWaitingSamplingInterval() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 60, 20);
        cfg.setSamplingIntervalMillis(1000L);
        cfg.setMinSamples(20);
        cfg.setProbeIntervalWindows(10);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("fast-probe", cfg, clock::get);

        for (int w = 0; w < 10; w++) {
            runWindow(limiter, clock, Mode.ENFORCE, limiter.getLimit(), 25, 20L * MILLIS, 0);
        }
        assertEquals(cfg.getMinLimit(), limiter.getLimit(), "Expected limiter to enter probe mode");

        // Complete exactly MAX_PROBE_SAMPLES (8) at 20ms RTT in 2 waves (= 40ms << 1000ms sampling interval).
        final long probeStartNanos = clock.get();
        runWaveWithoutForcedRotation(limiter, clock, Mode.ENFORCE, cfg.getMinLimit(),
                AdaptiveConcurrencyLimiter.MAX_PROBE_SAMPLES, 20L * MILLIS);
        long probeElapsedNanos = clock.get() - probeStartNanos;
        assertTrue(probeElapsedNanos < 200L * MILLIS,
                "Probe should finish without waiting samplingIntervalMillis, took ns=" + probeElapsedNanos);
        assertTrue(limiter.getLimit() >= 20, "Probe should restore normal limit immediately: " + limiter.getLimit());
        assertEquals(0, limiter.getInFlight());
    }

    @Test
    void testProbeCanBeDisabledWithZeroInterval() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 60, 20);
        cfg.setProbeIntervalWindows(0);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("no-probe", cfg, clock::get);

        for (int w = 0; w < 120; w++) {
            runWindow(limiter, clock, Mode.ENFORCE, limiter.getLimit(), 25, 10L * MILLIS, 0);
            assertTrue(limiter.getLimit() >= 20, "Disabled probing must never drop limit to minLimit at window " + w);
        }
        assertEquals(0L, limiter.snapshot().rejected());
    }

    @Test
    void testProbeIntervalJitterDesynchronizesIndependentLimiters() {
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 60, 20);
        cfg.setProbeIntervalWindows(40);
        final int windowA = findFirstProbeWindow(cfg, 101L);
        final int windowB = findFirstProbeWindow(cfg, 999L);

        assertTrue(windowA >= 34 && windowA <= 46, "Jittered interval out of +-15% bounds: " + windowA);
        assertTrue(windowB >= 34 && windowB <= 46, "Jittered interval out of +-15% bounds: " + windowB);
        assertTrue(windowA != windowB, "Distinct jitter seeds should desynchronize probe entry");
    }

    @Test
    void testObserveModePermanentLatencyShiftRecoversWithoutFalseProbeWouldReject() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.OBSERVE, 4, 60, 20);
        cfg.setProbeIntervalWindows(60);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("obs-shift", cfg, clock::get);

        // Seed 10ms baseline under concurrency=20.
        runWindow(limiter, clock, Mode.OBSERVE, 20, 25, 10L * MILLIS, 0);
        assertEquals(10L * MILLIS, limiter.getBaseRttNanos());

        // Permanent shift 10ms -> 25ms under sustained concurrency=20 in OBSERVE mode -> recovers after probe.
        for (int w = 0; w < 75; w++) {
            runWindow(limiter, clock, Mode.OBSERVE, 20, 25, 25L * MILLIS, 0);
        }
        assertEquals(25L * MILLIS, limiter.getBaseRttNanos(),
                "OBSERVE mode pinned at minLimit must re-anchor baseline via periodic probe");
        assertTrue(limiter.getLimit() >= 20,
                "OBSERVE mode limit must recover above 20 after baseline shift, got: " + limiter.getLimit());

        // Healthy OBSERVE traffic during a probe window must NOT record false would_reject counts.
        AtomicLong cleanClock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig healthyCfg = baseConfig(Mode.OBSERVE, 4, 60, 20);
        healthyCfg.setProbeIntervalWindows(5);
        AdaptiveConcurrencyLimiter healthyObserve = new AdaptiveConcurrencyLimiter("obs-clean", healthyCfg, cleanClock::get);
        for (int w = 0; w < 5; w++) {
            runWindow(healthyObserve, cleanClock, Mode.OBSERVE, 10, 25, 10L * MILLIS, 0);
        }
        assertEquals(healthyCfg.getMinLimit(), healthyObserve.getLimit());
        long wouldBeforeProbe = healthyObserve.snapshot().wouldReject();
        runWaveWithoutForcedRotation(healthyObserve, cleanClock, Mode.OBSERVE, 10,
                AdaptiveConcurrencyLimiter.MAX_PROBE_SAMPLES, 10L * MILLIS);
        assertEquals(wouldBeforeProbe, healthyObserve.snapshot().wouldReject(),
                "Temporary minLimit during probe must not inflate OBSERVE would_reject");
    }

    @Test
    void disablingProbingDuringActiveProbeRestoresNormalAdaptation() {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 20, 10);
        cfg.setMinSamples(4);
        cfg.setProbeIntervalWindows(1);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("probe-disable", cfg, clock::get, 0L);

        // Complete one healthy window so the limiter enters active probing at minLimit (4).
        runWindow(limiter, clock, Mode.ENFORCE, 10, 4, 10L * MILLIS, 0);
        assertEquals(4, limiter.getLimit(), "Limiter should enter probe at minLimit");

        // Disabling probing mid-probe must exit probing AND reset activeWindow to epoch 0.
        AdaptiveConcurrencyConfig updated = baseConfig(Mode.ENFORCE, 4, 20, 10);
        updated.setMinSamples(4);
        updated.setProbeIntervalWindows(0);
        limiter.updateConfig(updated);
        int restoredLimit = limiter.getLimit();
        assertTrue(restoredLimit > 4, "Disabling probing must restore pre-probe limit: " + restoredLimit);

        // A subsequent overload window through new permits must still rotate and contract the limit.
        runWindow(limiter, clock, Mode.ENFORCE, restoredLimit, 4, 10L * MILLIS, 4);
        assertTrue(limiter.getLimit() < restoredLimit,
                "Adaptation must resume after disabling probing mid-probe: " + limiter.getLimit());
    }

    @Test
    void disablingProbingMidProbeWindowInstallationStillRestoresAdaptation() {
        final AtomicLong clock = new AtomicLong(0L);
        final AtomicBoolean injected = new AtomicBoolean(false);
        final AtomicReference<AdaptiveConcurrencyLimiter> limiterRef = new AtomicReference<>();
        AdaptiveConcurrencyConfig cfg = baseConfig(Mode.ENFORCE, 4, 20, 10);
        cfg.setMinSamples(4);
        cfg.setProbeIntervalWindows(1);
        AdaptiveConcurrencyConfig disabled = baseConfig(Mode.ENFORCE, 4, 20, 10);
        disabled.setMinSamples(4);
        disabled.setProbeIntervalWindows(0);
        LongSupplier hookedClock = () -> {
            AdaptiveConcurrencyLimiter current = limiterRef.get();
            // Fires inside installFreshProbeWindow right between its controlState check and its CAS.
            if (Objects.nonNull(current) && current.getLimit() == 4 && injected.compareAndSet(false, true)) {
                current.updateConfig(disabled);
            }
            return clock.get();
        };
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("probe-install-race", cfg, hookedClock, 0L);
        limiterRef.set(limiter);

        runWindow(limiter, clock, Mode.ENFORCE, 10, 4, 10L * MILLIS, 0);
        assertTrue(injected.get(), "Expected interleaving hook to fire during probe window installation");
        int restoredLimit = limiter.getLimit();
        assertTrue(restoredLimit > 4, "Pre-probe limit should be restored after exit: " + restoredLimit);

        runWindow(limiter, clock, Mode.ENFORCE, restoredLimit, 4, 10L * MILLIS, 4);
        assertTrue(limiter.getLimit() < restoredLimit,
                "Adaptation must not freeze after stale probe installation race: " + limiter.getLimit());
    }

    private static int findFirstProbeWindow(final AdaptiveConcurrencyConfig cfg, final long jitterSeed) {
        AtomicLong clock = new AtomicLong(0L);
        AdaptiveConcurrencyLimiter limiter = new AdaptiveConcurrencyLimiter("jitter", cfg, clock::get, jitterSeed);
        for (int w = 1; w <= 60; w++) {
            runWindow(limiter, clock, Mode.ENFORCE, limiter.getLimit(), 25, 10L * MILLIS, 0);
            if (limiter.getLimit() == cfg.getMinLimit()) {
                return w;
            }
        }
        return -1;
    }

    private static AdaptiveConcurrencyConfig baseConfig(final Mode mode, final int min, final int max, final int initial) {
        AdaptiveConcurrencyConfig cfg = new AdaptiveConcurrencyConfig();
        cfg.setMode(mode.name());
        cfg.setMinLimit(min);
        cfg.setMaxLimit(max);
        cfg.setInitialLimit(initial);
        cfg.setSamplingIntervalMillis(1000L);
        cfg.setMinSamples(20);
        cfg.setAlpha(3);
        cfg.setBeta(6);
        cfg.setBackoffRatio(0.8d);
        cfg.setDropRatioThreshold(0.05d);
        return cfg;
    }

    private static void runWindow(final AdaptiveConcurrencyLimiter limiter, final AtomicLong clock,
                                  final Mode mode, final int concurrency, final int totalSamples,
                                  final long rttNanos, final int drops) {
        int heldCount = Math.max(1, Math.min(concurrency, totalSamples));
        List<AdaptiveConcurrencyPermit> batch = new ArrayList<>(heldCount);
        int recorded = 0;
        while (recorded < totalSamples) {
            int wave = Math.min(heldCount, totalSamples - recorded);
            batch.clear();
            for (int i = 0; i < wave; i++) {
                AdaptiveConcurrencyPermit permit = limiter.tryAcquire(mode);
                if (Objects.nonNull(permit)) {
                    batch.add(permit);
                }
            }
            clock.addAndGet(rttNanos);
            for (AdaptiveConcurrencyPermit permit : batch) {
                if (recorded < drops) {
                    permit.recordDrop();
                } else {
                    permit.recordSuccess();
                }
                permit.release();
                recorded++;
            }
        }
        // Advance past the 1s window boundary and trigger rotation with one sample.
        clock.addAndGet(1_000L * MILLIS);
        AdaptiveConcurrencyPermit trigger = limiter.tryAcquire(mode);
        if (Objects.nonNull(trigger)) {
            clock.addAndGet(rttNanos);
            if (drops > 0 && drops >= totalSamples) {
                trigger.recordDrop();
            } else {
                trigger.recordSuccess();
            }
            trigger.release();
        }
    }

    private static void runWindowSamples(final AdaptiveConcurrencyLimiter limiter, final AtomicLong clock,
                                         final Mode mode, final int concurrency, final long[] sampleRtts) {
        int heldCount = Math.max(1, Math.min(concurrency, sampleRtts.length));
        List<AdaptiveConcurrencyPermit> batch = new ArrayList<>(heldCount);
        int index = 0;
        while (index < sampleRtts.length) {
            int wave = Math.min(heldCount, sampleRtts.length - index);
            batch.clear();
            for (int i = 0; i < wave; i++) {
                AdaptiveConcurrencyPermit permit = limiter.tryAcquire(mode);
                if (Objects.nonNull(permit)) {
                    batch.add(permit);
                }
            }
            for (AdaptiveConcurrencyPermit permit : batch) {
                long rtt = sampleRtts[index++];
                clock.addAndGet(rtt);
                permit.recordSuccess();
                permit.release();
            }
        }
        clock.addAndGet(1_000L * MILLIS);
        AdaptiveConcurrencyPermit trigger = limiter.tryAcquire(mode);
        if (Objects.nonNull(trigger)) {
            clock.addAndGet(sampleRtts[0]);
            trigger.recordSuccess();
            trigger.release();
        }
    }

    private static void runWaveWithoutForcedRotation(final AdaptiveConcurrencyLimiter limiter, final AtomicLong clock,
                                                     final Mode mode, final int concurrency, final int count,
                                                     final long rttNanos) {
        List<AdaptiveConcurrencyPermit> batch = new ArrayList<>(concurrency);
        int done = 0;
        while (done < count) {
            int wave = Math.min(concurrency, count - done);
            batch.clear();
            for (int i = 0; i < wave; i++) {
                AdaptiveConcurrencyPermit permit = limiter.tryAcquire(mode);
                if (Objects.nonNull(permit)) {
                    batch.add(permit);
                }
            }
            clock.addAndGet(rttNanos);
            for (AdaptiveConcurrencyPermit permit : batch) {
                permit.recordSuccess();
                permit.release();
                done++;
            }
        }
    }
}

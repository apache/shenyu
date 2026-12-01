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
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;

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
}

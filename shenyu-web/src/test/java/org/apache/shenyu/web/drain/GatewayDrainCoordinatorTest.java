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

package org.apache.shenyu.web.drain;

import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import reactor.test.StepVerifier;
import reactor.test.scheduler.VirtualTimeScheduler;

import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests for {@link GatewayDrainCoordinator} state transitions, concurrency, and accounting.
 */
public final class GatewayDrainCoordinatorTest {

    @BeforeEach
    public void setUp() {
        GatewayRuntimeMetrics.reset();
    }

    @AfterEach
    public void tearDown() {
        VirtualTimeScheduler.reset();
        GatewayRuntimeMetrics.reset();
    }

    @Test
    public void testRejectsNonPositiveDeadline() {
        assertThrows(IllegalArgumentException.class, () -> new GatewayDrainCoordinator(0L));
        assertThrows(IllegalArgumentException.class, () -> new GatewayDrainCoordinator(-100L));
    }

    @Test
    public void testNaturalCompletionBeforeDeadlineTransitionsToDrainedCompleted() {
        final VirtualTimeScheduler scheduler = VirtualTimeScheduler.getOrSet();
        GatewayDrainCoordinator coordinator = new GatewayDrainCoordinator(5_000L);
        DrainHandle handle = coordinator.tryAdmit();
        assertNotNull(handle);

        coordinator.startShutdownDrain();
        assertTrue(GatewayRuntimeMetrics.isDraining());
        assertFalse(coordinator.isServing());
        DrainSnapshot draining = coordinator.snapshot();
        assertEquals(DrainState.DRAINING, draining.getState());
        assertNull(draining.getOutcome());
        assertEquals(1L, draining.getRequested());
        assertEquals(1L, draining.getActive());
        assertFalse(draining.isOverdue());

        assertNull(coordinator.tryAdmit());
        handle.release();
        // Repeated release is idempotent.
        handle.release();

        DrainSnapshot drained = coordinator.snapshot();
        assertEquals(DrainState.DRAINED, drained.getState());
        assertEquals(DrainOutcome.COMPLETED, drained.getOutcome());
        assertEquals(1L, drained.getCompleted());
        assertEquals(0L, drained.getActive());
        assertEquals(0L, drained.getExpired());
        assertEquals(1L, drained.getRejected());
        assertFalse(drained.isOverdue());

        // Advancing past the original deadline must not alter the drained outcome.
        scheduler.advanceTimeBy(Duration.ofSeconds(10));
        assertEquals(DrainOutcome.COMPLETED, coordinator.snapshot().getOutcome());
        assertFalse(coordinator.snapshot().isOverdue());
    }

    @Test
    public void testStartShutdownDrainWithZeroInFlightCompletesImmediately() {
        GatewayDrainCoordinator coordinator = new GatewayDrainCoordinator(5_000L);
        coordinator.startShutdownDrain();
        // Repeated stop is a no-op.
        coordinator.startShutdownDrain();

        DrainSnapshot snapshot = coordinator.snapshot();
        assertEquals(DrainState.DRAINED, snapshot.getState());
        assertEquals(DrainOutcome.COMPLETED, snapshot.getOutcome());
        assertEquals(0L, snapshot.getRequested());
        assertEquals(0L, snapshot.getActive());
        assertTrue(GatewayRuntimeMetrics.isDraining());
    }

    @Test
    public void testDeadlineExpiryKeepsDrainingOverdueUntilHandleReleases() {
        final VirtualTimeScheduler scheduler = VirtualTimeScheduler.getOrSet();
        GatewayDrainCoordinator coordinator = new GatewayDrainCoordinator(2_000L);
        DrainHandle handle = coordinator.tryAdmit();
        assertNotNull(handle);

        coordinator.startShutdownDrain();
        StepVerifier verifier = StepVerifier.create(handle.expiry())
                .expectError(GatewayDrainTimeoutException.class)
                .verifyLater();

        scheduler.advanceTimeBy(Duration.ofSeconds(2));
        verifier.verify(Duration.ofSeconds(1));

        // Terminated handle has not released yet: state must remain DRAINING and overdue.
        DrainSnapshot overdueSnapshot = coordinator.snapshot();
        assertEquals(DrainState.DRAINING, overdueSnapshot.getState());
        assertNull(overdueSnapshot.getOutcome());
        assertTrue(overdueSnapshot.isOverdue());
        assertEquals(1L, overdueSnapshot.getActive());
        assertEquals(0L, overdueSnapshot.getExpired());

        handle.markExpired();
        handle.release();

        DrainSnapshot drained = coordinator.snapshot();
        assertEquals(DrainState.DRAINED, drained.getState());
        assertEquals(DrainOutcome.EXPIRED, drained.getOutcome());
        assertEquals(0L, drained.getActive());
        assertEquals(1L, drained.getExpired());
        assertEquals(0L, drained.getCompleted());
        assertTrue(drained.isOverdue());
    }

    @Test
    public void testDeadlineFiringWithoutAnyExpiredHandlesStillCompletesAsCompleted() {
        final VirtualTimeScheduler scheduler = VirtualTimeScheduler.getOrSet();
        GatewayDrainCoordinator coordinator = new GatewayDrainCoordinator(1_000L);
        DrainHandle handle = coordinator.tryAdmit();
        assertNotNull(handle);

        coordinator.startShutdownDrain();
        scheduler.advanceTimeBy(Duration.ofSeconds(1));

        // Simulate a request that finished naturally concurrently with expiry signalling.
        assertTrue(coordinator.snapshot().isOverdue());
        handle.release();

        DrainSnapshot drained = coordinator.snapshot();
        assertEquals(DrainState.DRAINED, drained.getState());
        assertEquals(DrainOutcome.COMPLETED, drained.getOutcome());
        assertEquals(0L, drained.getExpired());
        assertEquals(1L, drained.getCompleted());
    }

    @Test
    public void testConcurrentAdmissionAndGateCloseHaveZeroDrift() throws Exception {
        GatewayDrainCoordinator coordinator = new GatewayDrainCoordinator(30_000L);
        int workerCount = 8;
        int requestsPerWorker = 200;
        ExecutorService executor = Executors.newFixedThreadPool(workerCount + 1);
        CountDownLatch startGate = new CountDownLatch(1);
        AtomicInteger admittedCount = new AtomicInteger();
        AtomicInteger rejectedCount = new AtomicInteger();
        List<Future<?>> futures = Collections.synchronizedList(new ArrayList<>());

        try {
            for (int i = 0; i < workerCount; i++) {
                futures.add(executor.submit(() -> {
                    awaitLatch(startGate);
                    for (int j = 0; j < requestsPerWorker; j++) {
                        DrainHandle handle = coordinator.tryAdmit();
                        if (Objects.isNull(handle)) {
                            rejectedCount.incrementAndGet();
                            continue;
                        }
                        admittedCount.incrementAndGet();
                        if (j % 3 == 0) {
                            handle.release();
                            handle.release();
                        } else {
                            handle.release();
                        }
                    }
                }));
            }
            futures.add(executor.submit(() -> {
                awaitLatch(startGate);
                try {
                    Thread.sleep(1L);
                } catch (InterruptedException ex) {
                    Thread.currentThread().interrupt();
                }
                coordinator.startShutdownDrain();
            }));

            startGate.countDown();
            for (Future<?> future : futures) {
                future.get(10L, TimeUnit.SECONDS);
            }
        } finally {
            executor.shutdownNow();
        }

        DrainSnapshot snapshot = coordinator.snapshot();
        assertEquals(DrainState.DRAINED, snapshot.getState());
        assertEquals(DrainOutcome.COMPLETED, snapshot.getOutcome());
        assertEquals(0L, snapshot.getActive());
        assertEquals(0L, snapshot.getExpired());
        assertEquals(rejectedCount.get(), snapshot.getRejected());
        assertEquals(workerCount * requestsPerWorker, admittedCount.get() + rejectedCount.get());
        assertEquals(snapshot.getRequested(), snapshot.getCompleted());
        assertNull(coordinator.tryAdmit());
    }

    @Test
    public void testConcurrentMultiRequestDeadlineExpiryWithSlowCancellationCallback() throws Exception {
        GatewayDrainCoordinator coordinator = new GatewayDrainCoordinator(50L);
        int handleCount = 16;
        CountDownLatch slowEntered = new CountDownLatch(1);
        CountDownLatch releaseSlow = new CountDownLatch(1);
        CountDownLatch anyFastDone = new CountDownLatch(1);
        CountDownLatch fastDone = new CountDownLatch(handleCount - 1);
        CountDownLatch allDone = new CountDownLatch(handleCount);

        for (int i = 0; i < handleCount; i++) {
            DrainHandle handle = coordinator.tryAdmit();
            assertNotNull(handle);
            boolean slow = i == 0;
            handle.expiry().doOnError(GatewayDrainTimeoutException.class, error -> {
                if (slow) {
                    slowEntered.countDown();
                    awaitLatch(releaseSlow);
                }
                handle.markExpired();
                handle.release();
                if (!slow) {
                    anyFastDone.countDown();
                    fastDone.countDown();
                }
                allDone.countDown();
            }).subscribe(ignored -> { }, ignored -> { });
        }

        coordinator.startShutdownDrain();
        try {
            assertTrue(slowEntered.await(5L, TimeUnit.SECONDS), "Slow handle expiry should start");
            if (Runtime.getRuntime().availableProcessors() > 1) {
                assertTrue(anyFastDone.await(5L, TimeUnit.SECONDS),
                        "At least one fast handle should expire and release while slow callback is blocked");
            }
        } finally {
            releaseSlow.countDown();
        }
        assertTrue(fastDone.await(5L, TimeUnit.SECONDS), "Fast handles should expire and release promptly");
        assertTrue(allDone.await(5L, TimeUnit.SECONDS), "All handles including slow callback should finish");

        DrainSnapshot drained = coordinator.snapshot();
        assertEquals(DrainState.DRAINED, drained.getState());
        assertEquals(DrainOutcome.EXPIRED, drained.getOutcome());
        assertEquals(handleCount, drained.getExpired());
        assertEquals(0L, drained.getActive());
    }

    private static void awaitLatch(final CountDownLatch latch) {
        try {
            latch.await();
        } catch (InterruptedException ex) {
            Thread.currentThread().interrupt();
        }
    }
}

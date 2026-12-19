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

import org.apache.shenyu.common.concurrent.MemorySafeTaskQueue;
import org.apache.shenyu.common.concurrent.ShenyuThreadFactory;
import org.apache.shenyu.common.concurrent.ShenyuThreadPoolExecutor;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.Collection;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.RejectedExecutionException;
import java.util.concurrent.RejectedExecutionHandler;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests for {@link GatewayRuntimeMetrics} and {@link ShenyuThreadPoolExecutor} rejection counting.
 */
public final class GatewayRuntimeMetricsTest {

    @BeforeEach
    public void setUp() {
        GatewayRuntimeMetrics.reset();
    }

    @AfterEach
    public void tearDown() {
        GatewayRuntimeMetrics.reset();
    }

    @Test
    public void testCountersAndDrainStateClampAtZeroAndResetClearsState() {
        GatewayRuntimeMetrics.decrementInFlightRequests();
        GatewayRuntimeMetrics.decrementSseStreams();
        GatewayRuntimeMetrics.decrementWebSocketStreams();
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());

        assertFalse(GatewayRuntimeMetrics.isTrackingEnabled());
        GatewayRuntimeMetrics.setTrackingEnabled(true);
        assertTrue(GatewayRuntimeMetrics.isTrackingEnabled());

        GatewayRuntimeMetrics.incrementInFlightRequests();
        GatewayRuntimeMetrics.incrementSseStreams();
        GatewayRuntimeMetrics.incrementWebSocketStreams();
        GatewayRuntimeMetrics.beginDraining();
        assertEquals(1L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(1L, GatewayRuntimeMetrics.getActiveSseStreams());
        assertEquals(1L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
        assertTrue(GatewayRuntimeMetrics.isDraining());

        GatewayRuntimeMetrics.decrementInFlightRequests();
        GatewayRuntimeMetrics.decrementSseStreams();
        GatewayRuntimeMetrics.decrementWebSocketStreams();
        GatewayRuntimeMetrics.resumeServing();
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
        assertFalse(GatewayRuntimeMetrics.isDraining());

        GatewayRuntimeMetrics.incrementInFlightRequests();
        GatewayRuntimeMetrics.incrementSseStreams();
        GatewayRuntimeMetrics.incrementWebSocketStreams();
        GatewayRuntimeMetrics.beginDraining();
        GatewayRuntimeMetrics.registerThreadPool(
                GatewayRuntimeMetrics.SHARED_POOL_NAME, () -> 1L, () -> 2L, () -> 0L, () -> 0L);
        GatewayRuntimeMetrics.reset();
        assertFalse(GatewayRuntimeMetrics.isTrackingEnabled());
        assertFalse(GatewayRuntimeMetrics.isDraining());
        assertEquals(0L, GatewayRuntimeMetrics.getInFlightRequests());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveSseStreams());
        assertEquals(0L, GatewayRuntimeMetrics.getActiveWebSocketStreams());
        assertTrue(GatewayRuntimeMetrics.threadPoolSnapshots().isEmpty());
    }

    @Test
    public void testExecutorCountsRejectedExecutions() throws InterruptedException {
        ShenyuThreadPoolExecutor shutdownExecutor = new ShenyuThreadPoolExecutor(1, 1, 60L, TimeUnit.SECONDS,
                new MemorySafeTaskQueue<>(Integer.MAX_VALUE),
                ShenyuThreadFactory.create("reject-shutdown-test", true),
                new ThreadPoolExecutor.AbortPolicy());
        shutdownExecutor.shutdown();
        assertThrows(RejectedExecutionException.class, () -> shutdownExecutor.execute(() -> { }));
        assertEquals(1L, shutdownExecutor.getRejectedCount());

        // Queue capacity full rejection must increment rejectedCount once per failed execute call.
        MemorySafeTaskQueue<Runnable> fullQueue = new MemorySafeTaskQueue<>(1) {
            @Override
            public boolean doOffer(final Runnable runnable) {
                return false;
            }

            @Override
            public boolean offer(final Runnable runnable, final long timeout, final TimeUnit unit) {
                return false;
            }
        };
        ShenyuThreadPoolExecutor fullExecutor = new ShenyuThreadPoolExecutor(1, 1, 60L, TimeUnit.SECONDS,
                fullQueue,
                ShenyuThreadFactory.create("reject-full-test", true),
                new ThreadPoolExecutor.AbortPolicy());
        CountDownLatch started = new CountDownLatch(1);
        CountDownLatch release = new CountDownLatch(1);
        try {
            fullExecutor.execute(() -> {
                started.countDown();
                try {
                    release.await();
                } catch (InterruptedException ignored) {
                    Thread.currentThread().interrupt();
                }
            });
            assertTrue(started.await(5, TimeUnit.SECONDS));
            assertThrows(RejectedExecutionException.class, () -> fullExecutor.execute(() -> { }));
            assertEquals(1L, fullExecutor.getRejectedCount());
        } finally {
            release.countDown();
            fullExecutor.shutdownNow();
        }
    }

    @Test
    public void testExecutorCountsNonThrowingDiscardPolicyAndExposesUnwrappedHandler() throws InterruptedException {
        final RejectedExecutionHandler discardPolicy = new ThreadPoolExecutor.DiscardPolicy();
        final ShenyuThreadPoolExecutor executor = new ShenyuThreadPoolExecutor(1, 1, 60L, TimeUnit.SECONDS,
                new MemorySafeTaskQueue<>(Integer.MAX_VALUE),
                ShenyuThreadFactory.create("reject-discard-test", true),
                discardPolicy);
        assertInstanceOf(ThreadPoolExecutor.DiscardPolicy.class, executor.getRejectedExecutionHandler());

        executor.shutdown();
        executor.execute(() -> { });
        assertEquals(1L, executor.getRejectedCount());

        final RejectedExecutionHandler discardOldest = new ThreadPoolExecutor.DiscardOldestPolicy();
        executor.setRejectedExecutionHandler(discardOldest);
        assertInstanceOf(ThreadPoolExecutor.DiscardOldestPolicy.class, executor.getRejectedExecutionHandler());
        executor.execute(() -> { });
        assertEquals(2L, executor.getRejectedCount());
    }

    @Test
    public void testExecutorSuccessfulQueueRetryDoesNotIncrementRejectedCount() throws InterruptedException {
        final MemorySafeTaskQueue<Runnable> queue = new MemorySafeTaskQueue<>(10);
        final ShenyuThreadPoolExecutor executor = new ShenyuThreadPoolExecutor(1, 1, 60L, TimeUnit.SECONDS,
                queue,
                ShenyuThreadFactory.create("retry-success-test", true),
                new ThreadPoolExecutor.AbortPolicy());
        final CountDownLatch started = new CountDownLatch(1);
        final CountDownLatch release = new CountDownLatch(1);
        final CountDownLatch retriedDone = new CountDownLatch(1);
        try {
            executor.execute(() -> {
                started.countDown();
                try {
                    release.await();
                } catch (InterruptedException ignored) {
                    Thread.currentThread().interrupt();
                }
            });
            assertTrue(started.await(5, TimeUnit.SECONDS));
            executor.execute(retriedDone::countDown);
            assertEquals(0L, executor.getRejectedCount());
        } finally {
            release.countDown();
            assertTrue(retriedDone.await(5, TimeUnit.SECONDS));
            executor.shutdownNow();
        }
    }

    @Test
    public void testThreadPoolSnapshotRegistrationAndUnregistration() {
        assertThrows(IllegalArgumentException.class, () -> GatewayRuntimeMetrics.registerThreadPool(
                " ", () -> 0L, () -> 1L, () -> 0L, () -> 0L));

        final GatewayRuntimeMetrics.ThreadPoolRegistration first = GatewayRuntimeMetrics.registerThreadPool(
                GatewayRuntimeMetrics.SHARED_POOL_NAME, () -> 3L, () -> 16L, () -> 5L, () -> 2L);
        Collection<GatewayRuntimeMetrics.ThreadPoolSnapshot> snapshots = GatewayRuntimeMetrics.threadPoolSnapshots();
        assertEquals(1, snapshots.size());
        GatewayRuntimeMetrics.ThreadPoolSnapshot snapshot = snapshots.iterator().next();
        assertEquals(GatewayRuntimeMetrics.SHARED_POOL_NAME, snapshot.poolName());
        assertEquals(3L, snapshot.activeThreads());
        assertEquals(16L, snapshot.maxThreads());
        assertEquals(5L, snapshot.queueSize());
        assertEquals(2L, snapshot.rejectedTotal());

        GatewayRuntimeMetrics.unregisterThreadPool(null);
        assertEquals(1, GatewayRuntimeMetrics.threadPoolSnapshots().size());

        // Overlapping lifecycle: unregistering an older handle must not evict a newer registration.
        final GatewayRuntimeMetrics.ThreadPoolRegistration second = GatewayRuntimeMetrics.registerThreadPool(
                GatewayRuntimeMetrics.SHARED_POOL_NAME, () -> 7L, () -> 32L, () -> 1L, () -> 0L);
        GatewayRuntimeMetrics.unregisterThreadPool(first);
        Collection<GatewayRuntimeMetrics.ThreadPoolSnapshot> afterStaleUnregister =
                GatewayRuntimeMetrics.threadPoolSnapshots();
        assertEquals(1, afterStaleUnregister.size());
        assertEquals(7L, afterStaleUnregister.iterator().next().activeThreads());

        GatewayRuntimeMetrics.unregisterThreadPool(second);
        assertTrue(GatewayRuntimeMetrics.threadPoolSnapshots().isEmpty());
    }
}

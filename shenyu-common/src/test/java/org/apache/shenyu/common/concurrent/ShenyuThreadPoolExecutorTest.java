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

package org.apache.shenyu.common.concurrent;

import net.bytebuddy.agent.ByteBuddyAgent;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;

import java.lang.instrument.Instrumentation;
import java.util.Objects;
import java.util.concurrent.Callable;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Future;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;
import java.util.stream.Stream;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Test cases for ShenyuThreadPoolExecutor.
 */
public class ShenyuThreadPoolExecutorTest {

    private static Instrumentation instrumentation;

    @BeforeAll
    public static void initialExecutor() {
        ByteBuddyAgent.install();
        instrumentation = ByteBuddyAgent.getInstrumentation();
    }

    @Test
    public void testNullCommand() {
        ShenyuThreadPoolExecutor executor = getTestExecutor(new MemoryLimitedTaskQueue<>(instrumentation));
        assertThrows(NullPointerException.class, () -> executor.execute(null));
    }

    @ParameterizedTest
    @MethodSource("taskQueues")
    public void testGrowsWhenCoreWorkerIsBusy(final TaskQueue<Runnable> queue) throws Exception {
        ShenyuThreadPoolExecutor executor = getTestExecutor(queue);
        CountDownLatch started = new CountDownLatch(1);
        CountDownLatch release = new CountDownLatch(1);
        try {
            final Future<?> first = executor.submit(() -> {
                started.countDown();
                release.await();
                return null;
            });
            assertTrue(started.await(5, TimeUnit.SECONDS));
            executor.submit(() -> { }).get(5, TimeUnit.SECONDS);
            release.countDown();
            first.get(5, TimeUnit.SECONDS);
        } finally {
            release.countDown();
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(5, TimeUnit.SECONDS));
        }
    }

    @ParameterizedTest
    @MethodSource("taskQueues")
    public void testBurstGrowsPoolBeforeActiveCountCatchesUp(final TaskQueue<Runnable> queue) throws Exception {
        CountDownLatch release = new CountDownLatch(1);
        ShenyuThreadPoolExecutor executor = new ShenyuThreadPoolExecutor(1, 2, 60, TimeUnit.SECONDS, queue,
                ShenyuThreadFactory.create("Test", true), new ThreadPoolExecutor.AbortPolicy()) {
            // Pin the old offer policy's stale snapshot so the regression is independent of worker startup timing.
            @Override
            public int getActiveCount() {
                return 0;
            }
        };
        try {
            Callable<Void> blockingTask = () -> {
                release.await();
                return null;
            };
            final Future<?> first = executor.submit(blockingTask);
            final Future<?> second = executor.submit(blockingTask);
            assertEquals(2, executor.getPoolSize());
            assertTrue(queue.isEmpty());
            final Future<?> third = executor.submit(() -> { });
            assertSame(third, queue.peek());
            release.countDown();
            first.get(5, TimeUnit.SECONDS);
            second.get(5, TimeUnit.SECONDS);
            third.get(5, TimeUnit.SECONDS);
        } finally {
            release.countDown();
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(5, TimeUnit.SECONDS));
        }
    }

    @ParameterizedTest
    @MethodSource("taskQueues")
    public void testFixedPoolSkipsHandoffTracking(final TaskQueue<Runnable> queue) throws Exception {
        ShenyuThreadPoolExecutor executor = getTestExecutor(queue);
        executor.setMaximumPoolSize(1);
        try {
            Runnable task = () -> { };
            ShenyuThreadPoolExecutor.awaitTask(executor, () -> {
                // A wait entered while fixed must not become a spare slot when growth is enabled.
                executor.setMaximumPoolSize(2);
                assertFalse(queue.offer(task));
                return null;
            });
            assertNull(queue.poll(0, TimeUnit.MILLISECONDS));
            assertFalse(queue.offer(task));
        } finally {
            executor.shutdownNow();
        }
    }

    @ParameterizedTest
    @MethodSource("taskQueues")
    public void testRemoveReleasesReservedWorker(final TaskQueue<Runnable> queue) throws Exception {
        ShenyuThreadPoolExecutor executor = getTestExecutor(queue);
        Runnable first = () -> { };
        Runnable replacement = () -> { };
        try {
            // Hold the wait open so the worker cannot dequeue the task before remove.
            assertSame(replacement, ShenyuThreadPoolExecutor.awaitTask(executor, () -> {
                assertTrue(queue.offer(first));
                assertTrue(executor.remove(first));
                assertTrue(queue.offer(replacement));
                return queue.poll();
            }));
        } finally {
            executor.shutdownNow();
        }
    }

    @ParameterizedTest
    @MethodSource("taskQueues")
    public void testRemoveDuringHandoffPreservesReservation(final TaskQueue<Runnable> queue) throws Exception {
        ShenyuThreadPoolExecutor executor = getTestExecutor(queue);
        Runnable reserved = () -> { };
        Runnable unreserved = () -> { };
        ShenyuThreadPoolExecutor.TaskWait wait = () -> {
            assertTrue(queue.offer(reserved));
            // Simulate a dequeue inside take(), before awaitTask has unregistered the worker.
            final Runnable pickedUp = queue.poll();
            assertSame(reserved, pickedUp);
            assertFalse(executor.remove(reserved));
            assertFalse(queue.offer(unreserved));

            // At the limit execute queues the task without a reservation.
            executor.setMaximumPoolSize(1);
            executor.execute(unreserved);
            executor.setMaximumPoolSize(2);
            assertTrue(executor.remove(unreserved));
            executor.execute(unreserved);
            assertEquals(2, executor.getPoolSize());
            return pickedUp;
        };
        try {
            Future<Runnable> handoff = executor.submit(() -> ShenyuThreadPoolExecutor.awaitTask(executor, wait));
            assertSame(reserved, handoff.get(5, TimeUnit.SECONDS));
        } finally {
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(5, TimeUnit.SECONDS));
        }
    }

    @Test
    public void testFailedMemoryCheckReleasesIdleWorker() throws Exception {
        MemoryLimitedTaskQueue<Runnable> queue = new MemoryLimitedTaskQueue<>(1, instrumentation);
        ShenyuThreadPoolExecutor executor = getTestExecutor(queue);
        try {
            Thread worker = executor.submit(Thread::currentThread).get(5, TimeUnit.SECONDS);
            await().atMost(5, TimeUnit.SECONDS).until(() -> worker.getState() == Thread.State.WAITING);
            assertFalse(queue.offer(() -> { }));
            queue.setMemoryLimit(Integer.MAX_VALUE);
            assertSame(worker, executor.submit(Thread::currentThread).get(5, TimeUnit.SECONDS));
        } finally {
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(5, TimeUnit.SECONDS));
        }
    }

    @Test
    public void testBurstDuringWorkerHandoff() throws Exception {
        AtomicReference<Thread> worker = new AtomicReference<>();
        CountDownLatch pickedUp = new CountDownLatch(1);
        CountDownLatch release = new CountDownLatch(1);
        TaskQueue<Runnable> queue = new MemorySafeTaskQueue<>(1) {
            @Override
            public Runnable take() throws InterruptedException {
                worker.set(Thread.currentThread());
                final Runnable task = super.take();
                pickedUp.countDown();
                release.await();
                return task;
            }
        };
        ShenyuThreadPoolExecutor executor = getTestExecutor(queue);
        try {
            assertTrue(executor.prestartCoreThread());
            await().atMost(5, TimeUnit.SECONDS).until(() -> Objects.nonNull(worker.get()) && worker.get().getState() == Thread.State.WAITING);
            final Future<?> first = executor.submit(() -> { });
            assertTrue(pickedUp.await(5, TimeUnit.SECONDS));
            assertEquals(1, executor.getPoolSize());
            assertFalse(first.isDone());
            executor.submit(() -> { }).get(5, TimeUnit.SECONDS);
            release.countDown();
            first.get(5, TimeUnit.SECONDS);
        } finally {
            release.countDown();
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(5, TimeUnit.SECONDS));
        }
    }

    @ParameterizedTest
    @MethodSource("taskQueues")
    public void testReusesWorkerInTimedPoll(final TaskQueue<Runnable> queue) throws Exception {
        ShenyuThreadPoolExecutor executor = getTestExecutor(queue);
        executor.allowCoreThreadTimeOut(true);
        try {
            Thread worker = executor.submit(Thread::currentThread).get(5, TimeUnit.SECONDS);
            await().atMost(5, TimeUnit.SECONDS).until(() -> worker.getState() == Thread.State.TIMED_WAITING);
            assertSame(worker, executor.submit(Thread::currentThread).get(5, TimeUnit.SECONDS));
            assertEquals(1, executor.getLargestPoolSize());
        } finally {
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(5, TimeUnit.SECONDS));
        }
    }

    @ParameterizedTest
    @MethodSource("taskQueues")
    public void testOffersToIdleWorker(final TaskQueue<Runnable> queue) {
        EagerExecutorService executor = mock(EagerExecutorService.class);
        when(executor.getPoolSize()).thenReturn(2);
        when(executor.getActiveCount()).thenReturn(1);
        when(executor.getMaximumPoolSize()).thenReturn(3);
        queue.setExecutor(executor);
        Runnable task = () -> { };

        assertTrue(queue.offer(task));
        assertSame(task, queue.poll());
    }

    private static Stream<TaskQueue<Runnable>> taskQueues() {
        return Stream.of(new MemorySafeTaskQueue<>(1), new MemoryLimitedTaskQueue<>(instrumentation));
    }

    private ShenyuThreadPoolExecutor getTestExecutor(final TaskQueue<Runnable> queue) {
        return new ShenyuThreadPoolExecutor(1, 2, 60, TimeUnit.SECONDS, queue,
                ShenyuThreadFactory.create("Test", true), new ThreadPoolExecutor.AbortPolicy());
    }

}

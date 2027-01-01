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

import com.google.common.util.concurrent.Monitor;
import net.bytebuddy.agent.ByteBuddyAgent;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

import java.lang.instrument.Instrumentation;
import java.util.Objects;
import java.util.concurrent.Callable;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Future;
import java.util.concurrent.FutureTask;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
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
            Thread worker = executor.submit(Thread::currentThread).get(5, TimeUnit.SECONDS);
            await().atMost(5, TimeUnit.SECONDS).until(() -> worker.getState() == Thread.State.WAITING);
            // A wait entered while fixed must not become a spare slot when growth is enabled.
            executor.setMaximumPoolSize(2);
            assertFalse(queue.offer(() -> { }));
            assertNull(queue.poll(0, TimeUnit.MILLISECONDS));
            assertFalse(queue.offer(() -> { }));
            assertEquals(1, executor.getPoolSize());
        } finally {
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(5, TimeUnit.SECONDS));
        }
    }

    @ParameterizedTest
    @MethodSource("taskQueues")
    public void testRemovalMakesWaitingWorkerAvailable(final TaskQueue<Runnable> queue) throws Exception {
        ShenyuThreadPoolExecutor executor = getTestExecutor(queue);
        Monitor monitor = monitorOf(queue);
        Runnable first = () -> { };
        CountDownLatch replacement = new CountDownLatch(1);
        try {
            Thread worker = executor.submit(Thread::currentThread).get(5, TimeUnit.SECONDS);
            await().atMost(5, TimeUnit.SECONDS).until(() -> worker.getState() == Thread.State.WAITING);
            // Hold the queue lock so the worker cannot take the task before removal.
            monitor.enter();
            try {
                assertTrue(queue.offer(first));
                assertFalse(queue.offer(first));
                assertTrue(executor.remove(first));
                assertTrue(queue.retryOffer(first, 0, TimeUnit.SECONDS));
                assertFalse(queue.offer(first));
                queue.clear();
                assertTrue(queue.offer(replacement::countDown));
            } finally {
                monitor.leave();
            }
            assertTrue(replacement.await(5, TimeUnit.SECONDS));
            assertEquals(1, executor.getLargestPoolSize());
        } finally {
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(5, TimeUnit.SECONDS));
        }
    }

    private static Monitor monitorOf(final TaskQueue<Runnable> queue) {
        return queue instanceof MemorySafeTaskQueue<?> safe ? safe.mutationMonitor() : ((MemoryLimitedTaskQueue<?>) queue).mutationMonitor();
    }

    @Test
    public void testZeroTimeoutRetryWaitsForQueueLock() throws Exception {
        MemorySafeTaskQueue<Runnable> queue = new MemorySafeTaskQueue<>(1);
        ShenyuThreadPoolExecutor executor = getTestExecutor(queue);
        CountDownLatch ran = new CountDownLatch(1);
        Monitor monitor = queue.mutationMonitor();
        try {
            Future<Boolean> retry;
            monitor.enter();
            try {
                // The first worker starts directly and must contend for the monitor on retry.
                retry = executor.submit(() -> queue.retryOffer(ran::countDown, 0, TimeUnit.MILLISECONDS));
                await().atMost(5, TimeUnit.SECONDS).until(() -> monitor.hasQueuedThreads() || retry.isDone());
            } finally {
                monitor.leave();
            }
            assertTrue(retry.get(5, TimeUnit.SECONDS));
            assertTrue(ran.await(5, TimeUnit.SECONDS));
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

    @ParameterizedTest
    @MethodSource("gatedQueues")
    public void testBurstDuringWorkerHandoff(final TaskQueue<Runnable> queue, final DequeueGate gate) throws Exception {
        ShenyuThreadPoolExecutor executor = getTestExecutor(queue);
        try {
            Thread worker = executor.submit(Thread::currentThread).get(5, TimeUnit.SECONDS);
            await().atMost(5, TimeUnit.SECONDS).until(() -> worker.getState() == Thread.State.WAITING);
            Future<?> first = executor.submit(gate::runTask);
            assertTrue(gate.pickedUp.await(5, TimeUnit.SECONDS));
            assertGrowsDuringHandoff(executor, queue, gate, first);
        } finally {
            gate.release(executor);
        }
    }

    @ParameterizedTest
    @MethodSource("gatedQueues")
    public void testGrowthAfterAtMaxDequeue(final TaskQueue<Runnable> queue, final DequeueGate gate) throws Exception {
        ShenyuThreadPoolExecutor executor = getTestExecutor(queue);
        try {
            Thread worker = executor.submit(Thread::currentThread).get(5, TimeUnit.SECONDS);
            await().atMost(5, TimeUnit.SECONDS).until(() -> worker.getState() == Thread.State.WAITING);
            // Model the pool being full at insertion and having room again during pickup.
            executor.setMaximumPoolSize(1);
            Future<?> first = executor.submit(gate::runTask);
            assertTrue(gate.pickedUp.await(5, TimeUnit.SECONDS));
            executor.setMaximumPoolSize(2);
            assertGrowsDuringHandoff(executor, queue, gate, first);
        } finally {
            gate.release(executor);
        }
    }

    @ParameterizedTest
    @MethodSource("gatedQueues")
    public void testReplacementPicksUpTaskAfterLastWaiterTimesOut(final TaskQueue<Runnable> queue, final DequeueGate gate) throws Exception {
        ShenyuThreadPoolExecutor executor = getTestExecutor(queue);
        try {
            executor.allowCoreThreadTimeOut(true);
            executor.setKeepAliveTime(10, TimeUnit.MILLISECONDS);
            Thread worker = executor.submit(Thread::currentThread).get(5, TimeUnit.SECONDS);
            // processWorkerExit can still start a replacement after the pool size drops to zero.
            worker.join(TimeUnit.SECONDS.toMillis(5));
            assertFalse(worker.isAlive());
            assertEquals(0, executor.getPoolSize());
            assertFalse(queue.offer(() -> { }));
            executor.setKeepAliveTime(60, TimeUnit.SECONDS);
            FutureTask<Void> first = new FutureTask<>(gate::runTask);
            assertTrue(queue.retryOffer(first, 0, TimeUnit.SECONDS));
            assertTrue(executor.prestartCoreThread());
            assertTrue(gate.pickedUp.await(5, TimeUnit.SECONDS));
            assertGrowsDuringHandoff(executor, queue, gate, first);
        } finally {
            gate.release(executor);
        }
    }

    @ParameterizedTest
    @MethodSource("gatedQueues")
    public void testRetryAndHandoffCoverBothWaiters(final TaskQueue<Runnable> queue, final DequeueGate gate) throws Exception {
        ShenyuThreadPoolExecutor executor = new ShenyuThreadPoolExecutor(2, 3, 60, TimeUnit.SECONDS, queue,
                ShenyuThreadFactory.create("Test", true), new ThreadPoolExecutor.AbortPolicy());
        try {
            Thread firstWorker = executor.submit(Thread::currentThread).get(5, TimeUnit.SECONDS);
            Thread secondWorker = executor.submit(Thread::currentThread).get(5, TimeUnit.SECONDS);
            await().atMost(5, TimeUnit.SECONDS).until(() -> firstWorker.getState() == Thread.State.WAITING
                    && secondWorker.getState() == Thread.State.WAITING);
            FutureTask<Void> first = new FutureTask<>(gate::runTask);
            FutureTask<Void> retry = new FutureTask<>(gate::runTask);
            Monitor monitor = monitorOf(queue);
            monitor.enter();
            try {
                assertTrue(queue.offer(first));
                assertTrue(queue.retryOffer(retry, 0, TimeUnit.SECONDS));
            } finally {
                monitor.leave();
            }
            assertTrue(gate.pickedUp.await(5, TimeUnit.SECONDS));
            assertSame(retry, queue.peek());
            assertGrowsDuringHandoff(executor, queue, gate, first);
            retry.get(5, TimeUnit.SECONDS);
        } finally {
            gate.release(executor);
        }
    }

    private void assertGrowsDuringHandoff(final ShenyuThreadPoolExecutor executor, final TaskQueue<Runnable> queue,
                                         final DequeueGate gate, final Future<?> first) throws Exception {
        assertEquals(executor.getCorePoolSize() - 1, queue.size());
        assertEquals(executor.getCorePoolSize(), executor.getPoolSize());
        CompletableFuture<Future<?>> next = CompletableFuture.supplyAsync(() -> executor.submit(() -> { }));
        await().atMost(5, TimeUnit.SECONDS).until(() -> monitorOf(queue).hasQueuedThreads() || next.isDone());
        gate.finishDequeue.countDown();
        next.get(5, TimeUnit.SECONDS).get(5, TimeUnit.SECONDS);
        assertEquals(executor.getMaximumPoolSize(), executor.getPoolSize());
        assertFalse(executor.remove((Runnable) first));
        assertFalse(first.isDone());
        gate.finishTask.countDown();
        first.get(5, TimeUnit.SECONDS);
    }

    private static Stream<Arguments> gatedQueues() {
        DequeueGate safe = new DequeueGate();
        DequeueGate limited = new DequeueGate();
        return Stream.of(Arguments.of(new MemorySafeTaskQueue<>(1) {
            @Override
            public Runnable poll() {
                return safe.afterDequeue(super.poll());
            }
        }, safe), Arguments.of(new MemoryLimitedTaskQueue<>(instrumentation) {
            @Override
            public Runnable poll() {
                return limited.afterDequeue(super.poll());
            }
        }, limited));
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

    private static final class DequeueGate {

        private final CountDownLatch pickedUp = new CountDownLatch(1);

        private final CountDownLatch finishDequeue = new CountDownLatch(1);

        private final CountDownLatch finishTask = new CountDownLatch(1);

        private Runnable afterDequeue(final Runnable task) {
            if (Objects.nonNull(task)) {
                pickedUp.countDown();
                try {
                    finishDequeue.await();
                } catch (InterruptedException ex) {
                    Thread.currentThread().interrupt();
                }
            }
            return task;
        }

        private Void runTask() throws InterruptedException {
            finishTask.await();
            return null;
        }

        private void release(final ShenyuThreadPoolExecutor executor) throws InterruptedException {
            finishDequeue.countDown();
            finishTask.countDown();
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(5, TimeUnit.SECONDS));
        }
    }
}

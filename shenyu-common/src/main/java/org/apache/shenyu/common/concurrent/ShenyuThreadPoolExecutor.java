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

import java.util.Objects;
import java.util.concurrent.RejectedExecutionException;
import java.util.concurrent.RejectedExecutionHandler;
import java.util.concurrent.ThreadFactory;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.LongAdder;

/**
 * ShenyuThreadPoolExecutor.
 */
public class ShenyuThreadPoolExecutor extends ThreadPoolExecutor implements EagerExecutorService {

    private final LongAdder rejectedCount = new LongAdder();

    private final WorkerHandoffs handoffs = new WorkerHandoffs();

    public ShenyuThreadPoolExecutor(final int corePoolSize,
                                    final int maximumPoolSize,
                                    final long keepAliveTime,
                                    final TimeUnit unit,
                                    final TaskQueue<Runnable> workQueue,
                                    final ThreadFactory threadFactory,
                                    final RejectedExecutionHandler handler) {
        super(corePoolSize, maximumPoolSize, keepAliveTime, unit, workQueue, threadFactory, handler);
        super.setRejectedExecutionHandler(new CountingRejectedExecutionHandler(
                unwrapHandler(Objects.requireNonNull(handler, "handler must not be null")),
                rejectedCount));
        workQueue.setExecutor(this);
    }

    static Runnable awaitTask(final EagerExecutorService executor, final TaskWait wait) throws InterruptedException {
        if (!(executor instanceof ShenyuThreadPoolExecutor pool)) {
            return wait.await();
        }
        pool.handoffs.beginWait();
        Runnable task = null;
        try {
            task = wait.await();
            return task;
        } finally {
            pool.handoffs.endWait(Objects.nonNull(task));
        }
    }

    boolean offerTask(final TaskQueue<Runnable> queue, final Runnable task) {
        if (getPoolSize() >= getMaximumPoolSize()) {
            return queue.doOffer(task);
        }
        // Keep the reservation through dequeue, when the task is already invisible to size()
        // but the worker can still be missing from getActiveCount().
        if (!handoffs.reserve(queue.size())) {
            return false;
        }
        boolean offered = false;
        try {
            offered = queue.doOffer(task);
            return offered;
        } finally {
            if (!offered) {
                handoffs.release();
            }
        }
    }

    @Override
    public boolean remove(final Runnable task) {
        if (!super.remove(task)) {
            return false;
        }
        handoffs.release();
        return true;
    }

    /**
     * Get cumulative executions rejected after queue retry or by a non-throwing handler.
     *
     * @return cumulative rejected task count
     */
    public long getRejectedCount() {
        return rejectedCount.sum();
    }

    @Override
    public void setRejectedExecutionHandler(final RejectedExecutionHandler handler) {
        Objects.requireNonNull(handler, "handler must not be null");
        if (Objects.isNull(this.rejectedCount)) {
            super.setRejectedExecutionHandler(handler);
            return;
        }
        super.setRejectedExecutionHandler(new CountingRejectedExecutionHandler(
                unwrapHandler(handler), this.rejectedCount));
    }

    @Override
    public RejectedExecutionHandler getRejectedExecutionHandler() {
        return unwrapHandler(super.getRejectedExecutionHandler());
    }

    @Override
    public void execute(final Runnable command) {
        if (Objects.isNull(command)) {
            throw new NullPointerException();
        }

        try {
            super.execute(command);
        } catch (RejectedExecutionException e) {
            // retry to offer the task into queue.
            final TaskQueue<Runnable> queue = (TaskQueue<Runnable>) super.getQueue();
            final boolean offered;
            try {
                offered = queue.retryOffer(command, 0, TimeUnit.MILLISECONDS);
            } catch (RejectedExecutionException retryRejected) {
                rejectedCount.increment();
                throw retryRejected;
            } catch (InterruptedException t) {
                rejectedCount.increment();
                throw new RejectedExecutionException(t);
            }
            if (!offered) {
                rejectedCount.increment();
                throw new RejectedExecutionException("Queue capacity is full.", e);
            }
        }
    }

    private static RejectedExecutionHandler unwrapHandler(final RejectedExecutionHandler handler) {
        if (handler instanceof CountingRejectedExecutionHandler countingHandler) {
            return countingHandler.delegate;
        }
        return handler;
    }

    @FunctionalInterface
    interface TaskWait {
        Runnable await() throws InterruptedException;
    }

    // Only protect the counts. Queue operations and rejection handlers run outside this lock.
    private static final class WorkerHandoffs {

        private int waiting;

        private int reserved;

        synchronized void beginWait() {
            waiting++;
        }

        synchronized boolean reserve(final int queued) {
            if (waiting <= Math.max(queued, reserved)) {
                return false;
            }
            reserved++;
            return true;
        }

        synchronized void endWait(final boolean received) {
            waiting--;
            if (received || reserved > waiting) {
                release();
            }
        }

        synchronized void release() {
            if (reserved > 0) {
                reserved--;
            }
        }
    }

    private static final class CountingRejectedExecutionHandler implements RejectedExecutionHandler {

        private final RejectedExecutionHandler delegate;

        private final LongAdder rejectedCount;

        private CountingRejectedExecutionHandler(final RejectedExecutionHandler delegate,
                                               final LongAdder rejectedCount) {
            this.delegate = delegate;
            this.rejectedCount = rejectedCount;
        }

        @Override
        public void rejectedExecution(final Runnable runnable, final ThreadPoolExecutor executor) {
            delegate.rejectedExecution(runnable, executor);
            rejectedCount.increment();
        }
    }
}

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
 * Eager executor for the memory-aware task queues. In a growable pool, blocking
 * queue consumers are assumed to be pool workers. An external caller of
 * {@code getQueue().take()} or timed {@code poll} also counts as a waiter.
 */
public class ShenyuThreadPoolExecutor extends ThreadPoolExecutor implements EagerExecutorService {

    private final LongAdder rejectedCount = new LongAdder();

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

    boolean canGrow() {
        return getMaximumPoolSize() > getCorePoolSize();
    }

    boolean needsIdleWorker() {
        // Read the pool size before locking the queue. shutdownNow drains it while holding mainLock.
        final int maximum = getMaximumPoolSize();
        return maximum > getCorePoolSize() && getPoolSize() < maximum;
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

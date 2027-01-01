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

import java.util.Collection;
import java.util.concurrent.TimeUnit;

/**
 * Free-memory checked queue for {@link ShenyuThreadPoolExecutor}. Below the maximum
 * pool size, {@code offer} queues work only for a worker waiting in {@code take}
 * or timed {@code poll}. If queued tasks cover all waiters, it returns
 * {@code false} to let the executor start another worker. Fixed and full pools
 * queue tasks subject to the usual memory check.
 */
public class MemorySafeTaskQueue<R extends Runnable> extends MemorySafeLinkedBlockingQueue<Runnable> implements TaskQueue<Runnable> {

    private static final long serialVersionUID = -1998413481091670338L;

    private final Monitor mutations = new Monitor();

    private final Monitor.Guard notFull = mutations.newGuard(() -> super.remainingCapacity() > 0);

    private final TaskQueueWaiters waiters = new TaskQueueWaiters(this, mutations);

    private EagerExecutorService executor;

    public MemorySafeTaskQueue(final int maxFreeMemory) {
        super(maxFreeMemory);
    }

    public MemorySafeTaskQueue(final Collection<? extends Runnable> c, final int maxFreeMemory) {
        super(c, maxFreeMemory);
    }

    final Monitor mutationMonitor() {
        return mutations;
    }

    @Override
    public EagerExecutorService getExecutor() {
        return this.executor;
    }

    @Override
    public void setExecutor(final EagerExecutorService executor) {
        this.executor = executor;
    }

    @Override
    public Runnable take() throws InterruptedException {
        return executor instanceof ShenyuThreadPoolExecutor pool && pool.canGrow() ? waiters.take() : super.take();
    }

    @Override
    public Runnable poll(final long timeout, final TimeUnit unit) throws InterruptedException {
        return executor instanceof ShenyuThreadPoolExecutor pool && pool.canGrow() ? waiters.poll(timeout, unit) : super.poll(timeout, unit);
    }

    @Override
    public boolean offer(final Runnable runnable) {
        if (!(executor instanceof ShenyuThreadPoolExecutor pool)) {
            return TaskQueue.super.offer(runnable);
        }
        if (!pool.needsIdleWorker()) {
            return doOffer(runnable);
        }
        mutations.enter();
        try {
            if (!waiters.hasSpareWorker()) {
                return false;
            }
            if (hasRemainedMemory()) {
                return super.offerWithoutMemoryCheck(runnable);
            }
        } finally {
            mutations.leave();
        }
        // A user-supplied rejector can call back into the executor.
        reject(runnable);
        return false;
    }

    @Override
    public boolean offer(final Runnable runnable, final long timeout, final TimeUnit unit) throws InterruptedException {
        if (!checkMemory(runnable)) {
            return false;
        }
        // Match LinkedBlockingQueue: even a zero-timeout retry can wait for the lock.
        mutations.enterInterruptibly();
        try {
            return mutations.waitFor(notFull, timeout, unit) && super.offerWithoutMemoryCheck(runnable);
        } finally {
            mutations.leave();
        }
    }

    @Override
    public void put(final Runnable runnable) throws InterruptedException {
        if (checkMemory(runnable)) {
            mutations.enterWhen(notFull);
            enqueueAndLeave(runnable);
        }
    }

    @Override
    public boolean doOffer(final Runnable runnable) {
        return super.offer(runnable);
    }

    @Override
    boolean offerWithoutMemoryCheck(final Runnable runnable) {
        if ((executor instanceof ShenyuThreadPoolExecutor pool && pool.canGrow()) || waiters.hasWaiters()) {
            mutations.enter();
            return enqueueAndLeave(runnable);
        }
        final boolean offered = super.offerWithoutMemoryCheck(runnable);
        // Growth may have been enabled while the fixed-pool offer was in progress.
        if (waiters.hasWaiters()) {
            mutations.enter();
            mutations.leave();
        }
        return offered;
    }

    private boolean enqueueAndLeave(final Runnable runnable) {
        try {
            return super.offerWithoutMemoryCheck(runnable);
        } finally {
            mutations.leave();
        }
    }
}

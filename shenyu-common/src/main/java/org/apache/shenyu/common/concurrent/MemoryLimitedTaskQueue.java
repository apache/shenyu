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

import java.lang.instrument.Instrumentation;
import java.util.concurrent.TimeUnit;

/**
 * Memory-limited queue for {@link ShenyuThreadPoolExecutor}. Below the maximum
 * pool size, {@code offer} queues work only for a worker waiting in {@code take}
 * or timed {@code poll}. If queued tasks cover all waiters, it returns
 * {@code false} to let the executor start another worker. Fixed and full pools
 * queue tasks subject to the usual memory limit.
 */
public class MemoryLimitedTaskQueue<R extends Runnable> extends MemoryLimitedLinkedBlockingQueue<Runnable> implements TaskQueue<Runnable> {

    private static final long serialVersionUID = -2635853580887179627L;

    private final TaskQueueWaiters waiters = new TaskQueueWaiters(this, mutationMonitor());

    private EagerExecutorService executor;

    public MemoryLimitedTaskQueue(final Instrumentation inst) {
        super(inst);
    }

    public MemoryLimitedTaskQueue(final long memoryLimit, final Instrumentation inst) {
        super(memoryLimit, inst);
    }

    @Override
    public EagerExecutorService getExecutor() {
        return executor;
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
        mutationMonitor().enter();
        try {
            return waiters.hasSpareWorker() && super.offer(runnable);
        } finally {
            mutationMonitor().leave();
        }
    }

    @Override
    public boolean doOffer(final Runnable runnable) {
        return super.offer(runnable);
    }
}

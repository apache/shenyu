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

import java.util.Objects;
import java.util.concurrent.TimeUnit;

/**
 * Coordinates eager offers with workers sleeping on an empty task queue. A worker
 * leaves the wait count under the same lock that protects its dequeue, including
 * when the task was inserted at the pool limit or by a retry.
 */
final class TaskQueueWaiters {

    private final TaskQueue<Runnable> queue;

    private final Monitor monitor;

    private final Monitor.Guard notEmpty;

    private volatile int waiting;

    TaskQueueWaiters(final TaskQueue<Runnable> queue, final Monitor monitor) {
        this.queue = queue;
        this.monitor = monitor;
        this.notEmpty = monitor.newGuard(() -> !queue.isEmpty());
    }

    boolean hasWaiters() {
        return waiting > 0;
    }

    boolean hasSpareWorker() {
        return waiting > queue.size();
    }

    Runnable take() throws InterruptedException {
        monitor.enterInterruptibly();
        try {
            return dequeue(false, 0L);
        } finally {
            monitor.leave();
        }
    }

    Runnable poll(final long timeout, final TimeUnit unit) throws InterruptedException {
        final long nanos = Math.max(0L, unit.toNanos(timeout));
        final long deadline = System.nanoTime() + nanos;
        if (!monitor.enterInterruptibly(nanos, TimeUnit.NANOSECONDS)) {
            return null;
        }
        try {
            return dequeue(true, deadline);
        } finally {
            monitor.leave();
        }
    }

    private Runnable dequeue(final boolean timed, final long deadline) throws InterruptedException {
        Runnable task = queue.poll();
        if (Objects.nonNull(task)) {
            return task;
        }
        waiting++;
        try {
            // A direct removal can win the race with a signalled worker on the JDK queue.
            do {
                if (timed) {
                    if (!monitor.waitFor(notEmpty, deadline - System.nanoTime(), TimeUnit.NANOSECONDS)) {
                        return null;
                    }
                } else {
                    monitor.waitFor(notEmpty);
                }
                task = queue.poll();
            } while (Objects.isNull(task));
            return task;
        } finally {
            waiting--;
        }
    }
}

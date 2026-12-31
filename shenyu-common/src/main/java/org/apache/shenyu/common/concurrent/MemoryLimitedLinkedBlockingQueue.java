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

import java.lang.instrument.Instrumentation;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Iterator;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.TimeUnit;
import java.util.function.Predicate;

/**
 * Can completely solve the OOM problem caused by {@link java.util.concurrent.LinkedBlockingQueue}.
 *
 * @see org.apache.shenyu.common.concurrent.MemoryLimiter
 * @see org.apache.shenyu.common.concurrent.MemoryLimitCalculator
 */
public class MemoryLimitedLinkedBlockingQueue<E> extends LinkedBlockingQueue<E> {

    private static final long serialVersionUID = -6106022470621447542L;

    private final MemoryLimiter memoryLimiter;

    // Serialize structural mutations so an iterator can tell whether its own node was unlinked.
    private final Monitor mutations = new Monitor();

    private final Monitor.Guard notEmpty = mutations.newGuard(() -> super.size() > 0);

    private final Monitor.Guard notFull = mutations.newGuard(() -> super.remainingCapacity() > 0);

    public MemoryLimitedLinkedBlockingQueue(final Instrumentation inst) {
        this(Integer.MAX_VALUE, inst);
    }

    public MemoryLimitedLinkedBlockingQueue(final long memoryLimit,
                                            final Instrumentation inst) {
        super(Integer.MAX_VALUE);
        this.memoryLimiter = new MemoryLimiter(memoryLimit, inst);
    }

    public MemoryLimitedLinkedBlockingQueue(final Collection<? extends E> c,
                                            final long memoryLimit,
                                            final Instrumentation inst) {
        super(c);
        this.memoryLimiter = new MemoryLimiter(memoryLimit, inst);
        for (final E element : this) {
            if (!this.memoryLimiter.acquire(element)) {
                throw new IllegalStateException("memory limit exceeded");
            }
        }
    }

    final Monitor mutationMonitor() {
        return mutations;
    }

    /**
     * set the memory limit.
     *
     * @param memoryLimit the memory limit
     */
    public void setMemoryLimit(final long memoryLimit) {
        memoryLimiter.setMemoryLimit(memoryLimit);
    }

    /**
     * get the memory limit.
     *
     * @return the memory limit
     */
    public long getMemoryLimit() {
        return memoryLimiter.getMemoryLimit();
    }

    /**
     * get the current memory.
     *
     * @return the current memory
     */
    public long getCurrentMemory() {
        return memoryLimiter.getCurrentMemory();
    }

    /**
     * get the current remain memory.
     *
     * @return the current remain memory
     */
    public long getCurrentRemainMemory() {
        return memoryLimiter.getCurrentRemainMemory();
    }

    @Override
    public void put(final E e) throws InterruptedException {
        memoryLimiter.acquireInterruptibly(e);
        try {
            mutations.enterWhen(notFull);
        } catch (InterruptedException ex) {
            memoryLimiter.release(e);
            throw ex;
        }
        enqueueAndLeave(e);
    }

    @Override
    public boolean offer(final E e, final long timeout, final TimeUnit unit) throws InterruptedException {
        final long timeoutNanos = Math.max(0L, unit.toNanos(timeout));
        final long start = System.nanoTime();
        if (!memoryLimiter.acquire(e, timeout, unit)) {
            return false;
        }
        try {
            final long remaining = timeoutNanos - (System.nanoTime() - start);
            if (mutations.enterWhen(notFull, remaining, TimeUnit.NANOSECONDS)) {
                enqueueAndLeave(e);
                return true;
            }
        } catch (InterruptedException ex) {
            memoryLimiter.release(e);
            throw ex;
        }
        memoryLimiter.release(e);
        return false;
    }

    @Override
    public boolean offer(final E e) {
        Objects.requireNonNull(e);
        if (!mutations.enterIf(notFull)) {
            return false;
        }
        try {
            return memoryLimiter.acquire(e) && super.offer(e);
        } finally {
            mutations.leave();
        }
    }

    private void enqueueAndLeave(final E e) {
        try {
            super.offer(e);
        } finally {
            mutations.leave();
        }
    }

    @Override
    public E take() throws InterruptedException {
        mutations.enterWhen(notEmpty);
        return dequeueAndLeave();
    }

    @Override
    public E poll(final long timeout, final TimeUnit unit) throws InterruptedException {
        return mutations.enterWhen(notEmpty, timeout, unit) ? dequeueAndLeave() : null;
    }

    @Override
    public E poll() {
        mutations.enter();
        return dequeueAndLeave();
    }

    private E dequeueAndLeave() {
        try {
            final E element = super.poll();
            memoryLimiter.release(element);
            return element;
        } finally {
            mutations.leave();
        }
    }

    @Override
    public boolean remove(final Object o) {
        if (Objects.isNull(o)) {
            return false;
        }
        mutations.enter();
        try {
            final Iterator<E> elements = super.iterator();
            while (elements.hasNext()) {
                final E element = elements.next();
                if (o.equals(element)) {
                    elements.remove();
                    memoryLimiter.release(element);
                    return true;
                }
            }
            return false;
        } finally {
            mutations.leave();
        }
    }

    @Override
    public int drainTo(final Collection<? super E> c) {
        return drainTo(c, Integer.MAX_VALUE);
    }

    @Override
    public int drainTo(final Collection<? super E> c, final int maxElements) {
        if (Objects.isNull(c)) {
            throw new NullPointerException();
        }
        if (c == this) {
            throw new IllegalArgumentException();
        }
        final List<E> drained = new ArrayList<>();
        mutations.enter();
        try {
            super.drainTo(drained, maxElements);
            memoryLimiter.releaseAll(drained.iterator());
        } finally {
            mutations.leave();
        }
        for (E element : drained) {
            c.add(element);
        }
        return drained.size();
    }

    @Override
    public Iterator<E> iterator() {
        return new AccountingIterator();
    }

    @Override
    public boolean removeIf(final Predicate<? super E> filter) {
        Objects.requireNonNull(filter);
        boolean modified = false;
        final AccountingIterator elements = new AccountingIterator();
        while (elements.hasNext()) {
            if (filter.test(elements.next())) {
                modified |= elements.removeCurrent();
            }
        }
        return modified;
    }

    @Override
    public boolean removeAll(final Collection<?> c) {
        Objects.requireNonNull(c);
        return removeIf(c::contains);
    }

    @Override
    public boolean retainAll(final Collection<?> c) {
        Objects.requireNonNull(c);
        return removeIf(element -> !c.contains(element));
    }

    @Override
    public void clear() {
        mutations.enter();
        try {
            memoryLimiter.releaseAll(super.iterator());
            super.clear();
        } finally {
            mutations.leave();
        }
    }

    private final class AccountingIterator implements Iterator<E> {

        private final Iterator<E> delegate = MemoryLimitedLinkedBlockingQueue.super.iterator();

        private E current;

        @Override
        public boolean hasNext() {
            return delegate.hasNext();
        }

        @Override
        public E next() {
            current = delegate.next();
            return current;
        }

        @Override
        public void remove() {
            removeCurrent();
        }

        private boolean removeCurrent() {
            mutations.enter();
            try {
                final int previousSize = MemoryLimitedLinkedBlockingQueue.super.size();
                delegate.remove();
                if (MemoryLimitedLinkedBlockingQueue.super.size() == previousSize) {
                    return false;
                }
                memoryLimiter.release(current);
                return true;
            } finally {
                mutations.leave();
            }
        }
    }
}

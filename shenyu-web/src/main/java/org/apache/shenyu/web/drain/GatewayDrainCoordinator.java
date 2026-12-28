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
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import reactor.core.Disposable;
import reactor.core.scheduler.Scheduler;
import reactor.core.scheduler.Schedulers;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.RejectedExecutionException;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Instance-scoped coordinator enforcing an atomic admission gate and bounded drain deadline
 * for graceful gateway shutdown.
 *
 * <p>Operates independently of {@link GatewayRuntimeMetrics#isTrackingEnabled()} and mirrors
 * only the draining flag without bridging request or stream counters.</p>
 */
public final class GatewayDrainCoordinator {

    private static final Logger LOG = LoggerFactory.getLogger(GatewayDrainCoordinator.class);

    private static final long GATE_CLOSED_MASK = Long.MIN_VALUE;

    private static final long ACTIVE_COUNT_MASK = Long.MAX_VALUE;

    private final long deadlineMillis;

    private final Object controlLock = new Object();

    private final AtomicLong gateState = new AtomicLong(0L);

    private final AtomicLong expiredCount = new AtomicLong(0L);

    private final AtomicLong rejectedCount = new AtomicLong(0L);

    private final Set<DrainHandle> activeHandles = ConcurrentHashMap.newKeySet();

    private volatile DrainState state = DrainState.SERVING;

    private volatile DrainOutcome outcome;

    private volatile boolean overdue;

    private volatile long requestedCount;

    private Disposable deadlineTask;

    /**
     * Create a drain coordinator with the given deadline.
     *
     * @param deadlineMillis positive drain deadline in milliseconds
     */
    public GatewayDrainCoordinator(final long deadlineMillis) {
        if (deadlineMillis <= 0L) {
            throw new IllegalArgumentException("Gateway drain deadline must be positive");
        }
        this.deadlineMillis = deadlineMillis;
    }

    /**
     * Atomically check whether the admission gate is open and register one active request.
     *
     * @return admission handle if admitted, or {@code null} when the gate is closed
     */
    public DrainHandle tryAdmit() {
        while (true) {
            long current = gateState.get();
            if ((current & GATE_CLOSED_MASK) != 0L) {
                rejectedCount.incrementAndGet();
                return null;
            }
            if (gateState.compareAndSet(current, current + 1L)) {
                break;
            }
        }
        DrainHandle handle = new DrainHandle(this);
        activeHandles.add(handle);
        if (overdue) {
            handle.signalExpiry(deadlineMillis);
        }
        return handle;
    }

    /**
     * Initiate a one-way, non-blocking shutdown drain.
     *
     * <p>Repeated calls after draining has started are no-ops.</p>
     */
    public void startShutdownDrain() {
        synchronized (controlLock) {
            if (state != DrainState.SERVING) {
                return;
            }
            state = DrainState.DRAINING;
            long previous = gateState.getAndUpdate(value -> value | GATE_CLOSED_MASK);
            long activeAtClose = previous & ACTIVE_COUNT_MASK;
            requestedCount = activeAtClose;
            GatewayRuntimeMetrics.beginDraining();
            DrainSnapshot closed = snapshot();
            LOG.info("Gateway drain gate closed (requested={}, deadlineMillis={})", closed.getRequested(), deadlineMillis);
            if (activeAtClose == 0L) {
                completeDrainLocked();
                return;
            }
            deadlineTask = Schedulers.parallel().schedule(this::onDeadlineExpired, deadlineMillis, TimeUnit.MILLISECONDS);
        }
    }

    /**
     * Return whether the coordinator is still serving traffic.
     *
     * @return {@code true} when state is {@link DrainState#SERVING}
     */
    public boolean isServing() {
        return state == DrainState.SERVING;
    }

    /**
     * Get the configured drain deadline in milliseconds.
     *
     * @return deadline in milliseconds
     */
    public long getDeadlineMillis() {
        return deadlineMillis;
    }

    /**
     * Capture a point-in-time snapshot of drain state and accounting counters.
     *
     * @return immutable drain snapshot
     */
    public DrainSnapshot snapshot() {
        synchronized (controlLock) {
            DrainState currentState = state;
            DrainOutcome currentOutcome = outcome;
            boolean currentOverdue = overdue;
            long requested = requestedCount;
            long active = gateState.get() & ACTIVE_COUNT_MASK;
            long expired = expiredCount.get();
            long rejected = rejectedCount.get();
            long completed = currentState == DrainState.SERVING ? 0L : Math.max(0L, requested - active - expired);
            return new DrainSnapshot(currentState, currentOutcome, currentOverdue, requested, active, expired, completed, rejected);
        }
    }

    void releaseHandle(final DrainHandle handle, final boolean expired) {
        activeHandles.remove(handle);
        // Record expiry before decrementing active count so the thread that reaches zero sees final expired count.
        if (expired) {
            expiredCount.incrementAndGet();
        }
        long updated = gateState.decrementAndGet();
        if (updated == GATE_CLOSED_MASK) {
            completeDrainIfDraining();
        }
    }

    private void onDeadlineExpired() {
        List<DrainHandle> handles;
        synchronized (controlLock) {
            if (state != DrainState.DRAINING) {
                return;
            }
            deadlineTask = null;
            if ((gateState.get() & ACTIVE_COUNT_MASK) == 0L) {
                completeDrainLocked();
                return;
            }
            overdue = true;
            handles = new ArrayList<>(activeHandles);
            DrainSnapshot overdueSnapshot = snapshot();
            LOG.warn("Gateway drain deadline expired with remaining work (active={}, overdue={})",
                    overdueSnapshot.getActive(), overdueSnapshot.isOverdue());
        }
        signalHandles(handles);
    }

    private void signalHandles(final List<DrainHandle> handles) {
        Scheduler scheduler = Schedulers.parallel();
        for (DrainHandle handle : handles) {
            try {
                // Dispatch each expiry independently so a slow cancellation callback cannot delay unrelated handles.
                scheduler.schedule(() -> signalHandle(handle));
            } catch (RejectedExecutionException ex) {
                signalHandle(handle);
            }
        }
    }

    private void signalHandle(final DrainHandle handle) {
        try {
            handle.signalExpiry(deadlineMillis);
        } catch (Throwable throwable) {
            LOG.warn("Failed to signal drain expiry for an active handle", throwable);
        }
    }

    private void completeDrainIfDraining() {
        synchronized (controlLock) {
            if (state == DrainState.DRAINING && (gateState.get() & ACTIVE_COUNT_MASK) == 0L) {
                completeDrainLocked();
            }
        }
    }

    private void completeDrainLocked() {
        if (Objects.nonNull(deadlineTask)) {
            deadlineTask.dispose();
            deadlineTask = null;
        }
        outcome = expiredCount.get() > 0L ? DrainOutcome.EXPIRED : DrainOutcome.COMPLETED;
        state = DrainState.DRAINED;
        DrainSnapshot drained = snapshot();
        LOG.info("Gateway drain completed (state={}, outcome={}, completed={}, expired={}, rejected={})",
                drained.getState(), drained.getOutcome(), drained.getCompleted(), drained.getExpired(), drained.getRejected());
    }
}

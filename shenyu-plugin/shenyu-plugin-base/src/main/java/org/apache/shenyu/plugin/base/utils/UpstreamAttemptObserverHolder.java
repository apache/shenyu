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

package org.apache.shenyu.plugin.base.utils;

import java.util.Objects;
import java.util.concurrent.ArrayBlockingQueue;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Holds the process-wide {@link UpstreamAttemptObserver}. Registration is opt-in:
 * an observability consumer (metrics, agent, tracing) registers its implementation at
 * startup, mirroring how {@code MetricsReporter} registers metric backends. With no
 * observer registered the HTTP transport path allocates no observation objects at all,
 * preserving the uninstrumented behavior and overhead (#8209).
 *
 * <p>Callbacks are delivered on a dedicated daemon thread through a bounded queue,
 * never on the transport or Reactor event-loop thread: a slow or blocking observer
 * cannot stall forwarding, and a full queue drops facts instead of growing without
 * bound. Delivery is ordered; registering a new observer shuts the previous dispatcher
 * down.
 */
public final class UpstreamAttemptObserverHolder {

    private static final int DELIVERY_QUEUE_CAPACITY = 1024;

    private static final String DELIVERY_THREAD_NAME = "shenyu-upstream-attempt-observer";

    private static final UpstreamAttemptObserver NOOP = new UpstreamAttemptObserver() {
        @Override
        public void onAttemptStarted(final UpstreamAttemptObservation observation) {
        }

        @Override
        public void onHeadersReady(final UpstreamAttemptObservation observation) {
        }

        @Override
        public void onAttemptFinished(final UpstreamAttemptObservation observation) {
        }
    };

    private static final AtomicReference<UpstreamAttemptObserver> OBSERVER = new AtomicReference<>(NOOP);

    private static final AtomicReference<ExecutorService> DELIVERY = new AtomicReference<>();

    private UpstreamAttemptObserverHolder() {
    }

    /**
     * Register the process-wide observer, replacing any previous one. Registering the
     * returned {@code NOOP} disables the instrumentation.
     *
     * @param observer the observer, must not be null
     */
    public static void register(final UpstreamAttemptObserver observer) {
        Objects.requireNonNull(observer, "observer");
        final ExecutorService delivery = new ThreadPoolExecutor(1, 1, 0L, TimeUnit.MILLISECONDS,
                new ArrayBlockingQueue<>(DELIVERY_QUEUE_CAPACITY),
                runnable -> {
                    final Thread thread = new Thread(runnable, DELIVERY_THREAD_NAME);
                    thread.setDaemon(true);
                    return thread;
                },
                new ThreadPoolExecutor.DiscardPolicy());
        final ExecutorService previous = DELIVERY.getAndSet(delivery);
        OBSERVER.set(new BoundedDeliveryObserver(observer, delivery));
        if (Objects.nonNull(previous)) {
            previous.shutdownNow();
        }
    }

    /**
     * Get the current observer. Never null; the default no-op implementation is
     * returned when nothing is registered, so callers can either compare against
     * {@link #isInstrumented()} to skip allocation or invoke it directly.
     *
     * @return the current observer
     */
    public static UpstreamAttemptObserver get() {
        return OBSERVER.get();
    }

    /**
     * Remove the registered observer, restoring the no-op default and stopping its dispatcher.
     */
    public static void unregister() {
        OBSERVER.set(NOOP);
        final ExecutorService previous = DELIVERY.getAndSet(null);
        if (Objects.nonNull(previous)) {
            previous.shutdownNow();
        }
    }

    /**
     * Whether an observability consumer registered an observer. When false, the
     * transport path skips observation allocation entirely.
     *
     * @return true when instrumented
     */
    public static boolean isInstrumented() {
        return OBSERVER.get() != NOOP;
    }

    /**
     * Submits observer callbacks to the bounded dispatcher, isolating the transport
     * path from slow, blocking or throwing observers.
     */
    private static final class BoundedDeliveryObserver implements UpstreamAttemptObserver {

        private final UpstreamAttemptObserver delegate;

        private final ExecutorService delivery;

        BoundedDeliveryObserver(final UpstreamAttemptObserver delegate, final ExecutorService delivery) {
            this.delegate = delegate;
            this.delivery = delivery;
        }

        @Override
        public void onAttemptStarted(final UpstreamAttemptObservation observation) {
            deliver(() -> delegate.onAttemptStarted(observation));
        }

        @Override
        public void onHeadersReady(final UpstreamAttemptObservation observation) {
            deliver(() -> delegate.onHeadersReady(observation));
        }

        @Override
        public void onAttemptFinished(final UpstreamAttemptObservation observation) {
            deliver(() -> delegate.onAttemptFinished(observation));
        }

        private void deliver(final Runnable callback) {
            delivery.execute(() -> {
                try {
                    callback.run();
                } catch (RuntimeException ignored) {
                    // an observer must never fail the forwarding path (#8209)
                }
            });
        }
    }
}

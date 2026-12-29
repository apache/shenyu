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

package org.apache.shenyu.admin.discovery;

import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.common.concurrent.ShenyuThreadFactory;
import org.apache.shenyu.common.exception.ShenyuException;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.core.NestedRuntimeException;

import java.util.Collection;
import java.util.Collections;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * Repeats the synchronization of discoveries whose registry could not be reached.
 *
 * <p>A registry watch that fails to start is not started by anything else, so the changes of its instances would be
 * missed until the next synchronization is requested.
 */
public class DiscoverySyncRetryer {

    private static final Logger LOG = LoggerFactory.getLogger(DiscoverySyncRetryer.class);

    private static final long INITIAL_DELAY_SECONDS = 10;

    private static final long MAX_DELAY_SECONDS = 120;

    /**
     * With the delays above, the last attempt is made after about 55 minutes.
     */
    private static final int MAX_ATTEMPTS = 30;

    /**
     * The number of failed attempts by discovery id.
     */
    private final Map<String, Integer> pendingDiscoveries = new ConcurrentHashMap<>();

    private final Set<String> immediateDiscoveries = ConcurrentHashMap.newKeySet();

    private final AtomicBoolean scheduled = new AtomicBoolean();

    private final Synchronizer synchronizer;

    private final ScheduledExecutorService executor;

    private volatile long delaySeconds = INITIAL_DELAY_SECONDS;

    /**
     * DiscoverySyncRetryer.
     *
     * @param synchronizer synchronizes one discovery
     */
    public DiscoverySyncRetryer(final Synchronizer synchronizer) {
        this.synchronizer = synchronizer;
        // Start the worker lazily and discard any queued recovery after close.
        this.executor = new ScheduledThreadPoolExecutor(1, ShenyuThreadFactory.create("discovery-sync-retry", true),
                new ThreadPoolExecutor.DiscardPolicy());
    }

    /**
     * Synchronize these discoveries again later, and count their attempts from the beginning.
     *
     * @param discoveryIds the discovery ids
     */
    public void retryLater(final Collection<String> discoveryIds) {
        discoveryIds.forEach(discoveryId -> pendingDiscoveries.put(discoveryId, 0));
        schedule();
    }

    /**
     * Run the startup scan again if the database is temporarily unavailable.
     *
     * @param recovery startup synchronization
     * @param async use the discovery worker to keep the election thread available
     */
    public void recover(final Runnable recovery, final boolean async) {
        if (async) {
            executor.execute(() -> recover(recovery, 0));
        } else {
            recover(recovery, 0);
        }
    }

    private void recover(final Runnable recovery, final int attempt) {
        try {
            recovery.run();
        } catch (NestedRuntimeException ex) {
            if (attempt < MAX_ATTEMPTS) {
                LOG.warn("Cannot read persisted discoveries, retrying startup scan", ex);
                executor.schedule(() -> recover(recovery, attempt + 1), INITIAL_DELAY_SECONDS, TimeUnit.SECONDS);
            } else {
                LOG.error("Discovery startup scan exhausted its retries", ex);
            }
        } catch (RuntimeException ex) {
            LOG.error("Discovery startup scan failed", ex);
        }
    }

    /**
     * Try the same synchronization used for retries immediately.
     *
     * @param discoveryId discovery to synchronize
     */
    public void syncNow(final String discoveryId) {
        if (!synchronize(discoveryId)) {
            retryLater(Collections.singleton(discoveryId));
        }
    }

    /**
     * Apply the same retry policy to a registration failure during a batch sync.
     *
     * @param discoveryId failed discovery
     * @param failure client or watch registration failure
     */
    public void retryIfTransient(final String discoveryId, final RuntimeException failure) {
        if (shouldRetry(discoveryId, failure)) {
            retryLater(Collections.singleton(discoveryId));
        }
    }

    /**
     * Retry a pending discovery immediately.
     *
     * @param discoveryId discovery id
     */
    public void retryNow(final String discoveryId) {
        Integer failedAttempts = pendingDiscoveries.remove(discoveryId);
        if (Objects.nonNull(failedAttempts)) {
            immediateDiscoveries.add(discoveryId);
            executor.execute(() -> {
                if (immediateDiscoveries.remove(discoveryId) && !synchronize(discoveryId)) {
                    keepPending(discoveryId, failedAttempts + 1);
                }
            });
        }
    }

    /**
     * Synchronize the pending discoveries, and keep those that have to be tried again.
     *
     * <p>The delay doubles as long as discoveries are pending.
     */
    void retry() {
        try {
            Map.copyOf(pendingDiscoveries).forEach((discoveryId, failedAttempts) -> {
                if (immediateDiscoveries.contains(discoveryId)) {
                    return;
                }
                // keep the new count of a synchronization that failed since this round started
                pendingDiscoveries.remove(discoveryId, failedAttempts);
                if (!synchronize(discoveryId)) {
                    keepPending(discoveryId, failedAttempts + 1);
                }
            });
        } finally {
            delaySeconds = pendingDiscoveries.isEmpty() ? INITIAL_DELAY_SECONDS : Math.min(delaySeconds * 2, MAX_DELAY_SECONDS);
            scheduled.set(false);
            schedule();
        }
    }

    /**
     * Stop retrying.
     */
    public void close() {
        executor.shutdownNow();
    }

    private boolean synchronize(final String discoveryId) {
        try {
            return synchronizer.trySync(discoveryId);
        } catch (RuntimeException e) {
            return !shouldRetry(discoveryId, e);
        }
    }

    private boolean shouldRetry(final String discoveryId, final RuntimeException failure) {
        if (failure instanceof ShenyuAdminException) {
            LOG.error("shenyu discovery {} is not configured correctly, stop retrying", discoveryId, failure);
            return false;
        }
        if (failure instanceof ShenyuException || failure instanceof NestedRuntimeException) {
            LOG.warn("shenyu discovery {} cannot be synchronized yet: {}", discoveryId, failure.getMessage());
            return true;
        }
        LOG.error("shenyu discovery {} cannot be synchronized, stop retrying", discoveryId, failure);
        return false;
    }

    private void keepPending(final String discoveryId, final int failedAttempts) {
        if (failedAttempts < MAX_ATTEMPTS) {
            // a synchronization that failed in the meantime has started a new count
            pendingDiscoveries.putIfAbsent(discoveryId, failedAttempts);
        } else if (!pendingDiscoveries.containsKey(discoveryId)) {
            LOG.error("shenyu discovery {} cannot be synchronized after {} attempts, stop retrying until another synchronization fails",
                    discoveryId, failedAttempts);
        }
    }

    private void schedule() {
        if (!pendingDiscoveries.isEmpty() && scheduled.compareAndSet(false, true)) {
            executor.schedule(this::retry, delaySeconds, TimeUnit.SECONDS);
        }
    }

    /**
     * Synchronizes one discovery.
     */
    @FunctionalInterface
    public interface Synchronizer {

        /**
         * Try to synchronize a discovery.
         *
         * @param discoveryId the discovery id
         * @return true if the discovery is done, false if it has to be tried again
         */
        boolean trySync(String discoveryId);
    }
}

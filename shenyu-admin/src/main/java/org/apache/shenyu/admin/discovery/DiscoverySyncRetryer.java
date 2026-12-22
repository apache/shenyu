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

import org.apache.shenyu.common.concurrent.ShenyuThreadFactory;
import org.apache.shenyu.common.exception.ShenyuException;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.core.NestedRuntimeException;

import java.util.Collection;
import java.util.List;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.Predicate;

/**
 * Repeats the synchronization of discoveries whose registry could not be reached.
 *
 * <p>A registry watch that fails to start is not started by anything else, so the changes of its instances would be
 * missed until the next synchronization is requested.
 */
public class DiscoverySyncRetryer {

    private static final Logger LOG = LoggerFactory.getLogger(DiscoverySyncRetryer.class);

    private static final long RETRY_DELAY_SECONDS = 10;

    private final Set<String> pendingDiscoveryIds = ConcurrentHashMap.newKeySet();

    private final AtomicBoolean scheduled = new AtomicBoolean();

    private final Predicate<String> synchronizer;

    private final ScheduledExecutorService executor;

    /**
     * DiscoverySyncRetryer.
     *
     * @param synchronizer synchronizes the discovery of the given id, returns false when it has to be tried again
     */
    public DiscoverySyncRetryer(final Predicate<String> synchronizer) {
        this.synchronizer = synchronizer;
        // the thread is only started by the first failed synchronization
        this.executor = new ScheduledThreadPoolExecutor(1, ShenyuThreadFactory.create("discovery-sync-retry", true));
    }

    /**
     * Synchronize these discoveries again later.
     *
     * @param discoveryIds the discovery ids
     */
    public void retryLater(final Collection<String> discoveryIds) {
        pendingDiscoveryIds.addAll(discoveryIds);
        schedule();
    }

    /**
     * Synchronize the pending discoveries, and keep those whose registry still cannot be reached.
     */
    void retry() {
        scheduled.set(false);
        for (String discoveryId : List.copyOf(pendingDiscoveryIds)) {
            pendingDiscoveryIds.remove(discoveryId);
            if (!synchronize(discoveryId)) {
                pendingDiscoveryIds.add(discoveryId);
            }
        }
        schedule();
    }

    /**
     * Stop retrying.
     */
    public void close() {
        executor.shutdownNow();
    }

    private boolean synchronize(final String discoveryId) {
        try {
            return synchronizer.test(discoveryId);
        } catch (ShenyuException | NestedRuntimeException e) {
            // the registry, or the database, is not available
            LOG.warn("shenyu discovery {} cannot be synchronized yet: {}", discoveryId, e.getMessage());
            return false;
        } catch (RuntimeException e) {
            LOG.error("shenyu discovery {} cannot be synchronized, stop retrying", discoveryId, e);
            return true;
        }
    }

    private void schedule() {
        if (!pendingDiscoveryIds.isEmpty() && !executor.isShutdown() && scheduled.compareAndSet(false, true)) {
            executor.schedule(this::retry, RETRY_DELAY_SECONDS, TimeUnit.SECONDS);
        }
    }
}

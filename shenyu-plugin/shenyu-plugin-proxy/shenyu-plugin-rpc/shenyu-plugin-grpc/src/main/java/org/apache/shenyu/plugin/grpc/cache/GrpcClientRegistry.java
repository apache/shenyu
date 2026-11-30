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

package org.apache.shenyu.plugin.grpc.cache;

import org.apache.shenyu.plugin.grpc.client.ShenyuGrpcClient;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.time.Duration;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentMap;
import java.util.function.Function;
import java.util.function.LongSupplier;

final class GrpcClientRegistry {

    private static final Logger LOG = LoggerFactory.getLogger(GrpcClientRegistry.class);

    private final ConcurrentMap<String, ShenyuGrpcClient> active;

    private final Map<String, List<RetiredClient>> retired = new HashMap<>();

    private final Set<String> pending = new HashSet<>();

    private final Function<String, ShenyuGrpcClient> clientFactory;

    private final LongSupplier nanoTime;

    private long graceNanos;

    private int maxRetired;

    private volatile boolean enabled = true;

    GrpcClientRegistry(final ConcurrentMap<String, ShenyuGrpcClient> active, final Function<String, ShenyuGrpcClient> clientFactory,
                       final LongSupplier nanoTime, final Duration grace, final int maxRetired) {
        this.active = active;
        this.clientFactory = clientFactory;
        this.nanoTime = nanoTime;
        this.graceNanos = grace.toNanos();
        this.maxRetired = maxRetired;
    }

    synchronized void configure(final long graceNanos, final int maxRetired) {
        this.graceNanos = graceNanos;
        this.maxRetired = maxRetired;
    }

    ShenyuGrpcClient get(final String selectorId) {
        return enabled ? active.get(selectorId) : null;
    }

    synchronized void init(final String selectorId) {
        if (active.containsKey(selectorId)) {
            return;
        }
        removeTerminated(selectorId);
        if (!enabled || retired.getOrDefault(selectorId, List.of()).size() >= maxRetired) {
            if (pending.add(selectorId) && enabled) {
                LOG.warn("Deferring gRPC client creation: retiring generations are at capacity");
            }
            return;
        }
        pending.remove(selectorId);
        active.put(selectorId, clientFactory.apply(selectorId));
    }

    void remove(final String selectorId) {
        ShenyuGrpcClient client;
        synchronized (this) {
            pending.remove(selectorId);
            client = retire(selectorId);
        }
        closeGracefully(client);
    }

    void setEnabled(final boolean enabled) {
        setEnabled(enabled, true);
    }

    private void setEnabled(final boolean enabled, final boolean retainSelectors) {
        List<ShenyuGrpcClient> clients = new ArrayList<>();
        synchronized (this) {
            this.enabled = enabled;
            if (!enabled) {
                if (retainSelectors) {
                    pending.addAll(active.keySet());
                } else {
                    pending.clear();
                }
                for (String selectorId : new ArrayList<>(active.keySet())) {
                    clients.add(retire(selectorId));
                }
            }
        }
        clients.forEach(this::closeGracefully);
    }

    void removePlugin() {
        setEnabled(false, false);
    }

    void reap() {
        List<ShenyuGrpcClient> expired = new ArrayList<>();
        Set<String> retry;
        synchronized (this) {
            long now = nanoTime.getAsLong();
            for (String selectorId : new ArrayList<>(retired.keySet())) {
                removeTerminated(selectorId);
                for (RetiredClient entry : retired.getOrDefault(selectorId, List.of())) {
                    if (!entry.forced && now - entry.started >= entry.graceNanos) {
                        entry.forced = true;
                        expired.add(entry.client);
                    }
                }
            }
            retry = enabled ? new HashSet<>(pending) : Set.of();
        }
        expired.forEach(this::forceExpired);
        retry.forEach(this::resume);
    }

    private synchronized void resume(final String selectorId) {
        if (enabled && pending.contains(selectorId)) {
            try {
                init(selectorId);
            } catch (RuntimeException ex) {
                LOG.warn("Could not initialize a deferred gRPC client", ex);
            }
        }
    }

    private ShenyuGrpcClient retire(final String selectorId) {
        ShenyuGrpcClient client = active.get(selectorId);
        if (Objects.nonNull(client)) {
            client.stopAdmission();
            active.remove(selectorId);
            retired.computeIfAbsent(selectorId, key -> new ArrayList<>())
                    .add(new RetiredClient(client, nanoTime.getAsLong(), graceNanos));
        }
        return client;
    }

    private void removeTerminated(final String selectorId) {
        List<RetiredClient> generations = retired.get(selectorId);
        if (Objects.nonNull(generations) && generations.removeIf(entry -> entry.client.isTerminated()) && generations.isEmpty()) {
            retired.remove(selectorId);
        }
    }

    private void closeGracefully(final ShenyuGrpcClient client) {
        if (Objects.nonNull(client)) {
            try {
                client.close();
            } catch (RuntimeException ex) {
                LOG.warn("Graceful gRPC client shutdown failed", ex);
            }
        }
    }

    private void forceExpired(final ShenyuGrpcClient client) {
        if (!client.isTerminated()) {
            LOG.warn("gRPC client retirement grace expired with {} outstanding calls", client.activeCalls());
            try {
                client.forceShutdown();
            } catch (RuntimeException ex) {
                LOG.warn("Forced gRPC client shutdown failed", ex);
            }
        }
    }

    private static final class RetiredClient {

        private final ShenyuGrpcClient client;

        private final long started;

        private final long graceNanos;

        private boolean forced;

        private RetiredClient(final ShenyuGrpcClient client, final long started, final long graceNanos) {
            this.client = client;
            this.started = started;
            this.graceNanos = graceNanos;
        }
    }
}

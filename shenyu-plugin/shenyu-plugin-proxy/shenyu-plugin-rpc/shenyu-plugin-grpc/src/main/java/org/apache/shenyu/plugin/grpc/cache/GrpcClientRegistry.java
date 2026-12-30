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
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.WeakHashMap;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.function.Function;
import java.util.function.LongSupplier;

final class GrpcClientRegistry {

    private static final Logger LOG = LoggerFactory.getLogger(GrpcClientRegistry.class);

    private static final int MAX_FORCE_ATTEMPTS = 3;

    private static final int MAX_BINDINGS = 128;

    private final ConcurrentMap<String, ShenyuGrpcClient> active;

    private final Map<String, List<RetiredClient>> retired = new HashMap<>();

    private final Map<String, GrpcRetirement.Binding> bindings = new HashMap<>();

    private final ConcurrentMap<ShenyuGrpcClient, GrpcGeneration> observations = new ConcurrentHashMap<>();

    private final Set<GrpcRetirement> histories = Collections.synchronizedSet(Collections.newSetFromMap(new WeakHashMap<>()));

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
        return get(selectorId, null, null);
    }

    ShenyuGrpcClient get(final String selectorId, final GrpcRetirement source, final String namespace) {
        ShenyuGrpcClient client = enabled ? active.get(selectorId) : null;
        if (Objects.nonNull(client)) {
            checkScope(client, source, namespace);
        }
        return client;
    }

    private void checkScope(final ShenyuGrpcClient client, final GrpcRetirement source, final String namespace) {
        GrpcGeneration generation = observations.isEmpty() ? null : observations.get(client);
        if (Objects.nonNull(generation)) {
            generation.checkScope(source, namespace);
        } else if (Objects.nonNull(source)) {
            source.unavailable();
        }
    }

    void init(final String selectorId) {
        init(selectorId, null);
    }

    synchronized void init(final String selectorId, final GrpcRetirement.Binding binding) {
        ShenyuGrpcClient existing = active.get(selectorId);
        if (Objects.nonNull(existing)) {
            checkScope(existing, Objects.isNull(binding) ? null : binding.owner().get(), Objects.isNull(binding) ? null : binding.namespace());
            return;
        }
        removeTerminated(selectorId);
        List<RetiredClient> generations = retired.getOrDefault(selectorId, List.of());
        if (!enabled || atCapacity(generations)) {
            boolean added = pending.add(selectorId);
            remember(selectorId, binding, added);
            if (added && enabled) {
                LOG.warn("Deferring gRPC client creation for selector {} with {} retired clients", selectorId, generations.size());
            }
            return;
        }
        ShenyuGrpcClient client = clientFactory.apply(selectorId);
        GrpcGeneration generation = prepareObservation(binding, client);
        active.put(selectorId, client);
        if (Objects.nonNull(generation)) {
            generation.published();
        }
        pending.remove(selectorId);
        bindings.remove(selectorId);
    }

    private GrpcGeneration prepareObservation(final GrpcRetirement.Binding binding, final ShenyuGrpcClient client) {
        if (Objects.isNull(binding) || Objects.isNull(client)) {
            return null;
        }
        GrpcRetirement source = binding.owner().get();
        if (Objects.isNull(source)) {
            return null;
        }
        try {
            GrpcGeneration generation = source.publish(binding, client);
            if (Objects.nonNull(generation)) {
                observations.put(client, generation);
            }
            return generation;
        } catch (RuntimeException ignored) {
            source.dropped();
            return null;
        }
    }

    private void remember(final String id, final GrpcRetirement.Binding binding, final boolean added) {
        if (added && Objects.nonNull(binding) && bindings.size() < MAX_BINDINGS) {
            bindings.put(id, binding);
            return;
        }
        GrpcRetirement.Binding previous = bindings.get(id);
        if (Objects.nonNull(previous) && previous.sameOrigin(binding)) {
            return;
        }
        bindings.remove(id);
        drop(previous);
        drop(binding);
    }

    private void drop(final GrpcRetirement.Binding binding) {
        if (Objects.nonNull(binding)) {
            GrpcRetirement source = binding.owner().get();
            if (Objects.nonNull(source)) {
                source.dropped();
            }
        }
    }

    private boolean atCapacity(final List<RetiredClient> generations) {
        if (generations.size() < maxRetired) {
            return false;
        }
        // Reserve one recovery slot for an exhausted shutdown while still tracking the channel.
        return generations.size() > maxRetired || generations.stream().noneMatch(RetiredClient::shutdownExhausted);
    }

    void remove(final String selectorId) {
        RetiredClient client;
        synchronized (this) {
            pending.remove(selectorId);
            drop(bindings.remove(selectorId));
            client = retire(selectorId);
        }
        closeGracefully(client);
    }

    void setEnabled(final boolean enabled) {
        setEnabled(enabled, true);
    }

    private void setEnabled(final boolean enabled, final boolean retainSelectors) {
        List<RetiredClient> clients = new ArrayList<>();
        Set<String> restore;
        synchronized (this) {
            this.enabled = enabled;
            if (!enabled) {
                if (retainSelectors) {
                    active.forEach(this::retainOwner);
                } else {
                    pending.clear();
                    bindings.values().forEach(this::drop);
                    bindings.clear();
                }
                for (String selectorId : new ArrayList<>(active.keySet())) {
                    clients.add(retire(selectorId));
                }
            }
            restore = enabled ? new HashSet<>(pending) : Set.of();
        }
        clients.forEach(this::closeGracefully);
        restore.forEach(this::resume);
    }

    private void retainOwner(final String id, final ShenyuGrpcClient client) {
        boolean added = pending.add(id);
        GrpcGeneration generation = observations.get(client);
        if (Objects.nonNull(generation)) {
            remember(id, generation.restore(), added);
        }
    }

    void removePlugin() {
        setEnabled(false, false);
    }

    void reap() {
        List<RetiredClient> expired = new ArrayList<>();
        Set<String> retry;
        synchronized (this) {
            long now = nanoTime.getAsLong();
            for (String selectorId : new ArrayList<>(retired.keySet())) {
                removeTerminated(selectorId);
                for (RetiredClient entry : retired.getOrDefault(selectorId, List.of())) {
                    if (!entry.shutdownExhausted() && now - entry.started >= entry.graceNanos) {
                        expired.add(entry);
                    }
                }
            }
            retry = enabled ? new HashSet<>(pending) : Set.of();
        }
        expired.forEach(this::forceExpired);
        retry.forEach(this::resume);
        expireHistories();
    }

    private void expireHistories() {
        // Copy the owners so history expiration runs outside both the registry and weak set locks.
        List<GrpcRetirement> owners;
        synchronized (histories) {
            if (histories.isEmpty()) {
                return;
            }
            owners = new ArrayList<>(histories);
        }
        for (GrpcRetirement owner : owners) {
            try {
                owner.expireHistory();
            } catch (RuntimeException ignored) {
                LOG.warn("Could not expire gRPC diagnostic history");
            }
        }
    }

    private synchronized void resume(final String selectorId) {
        if (enabled && pending.contains(selectorId)) {
            try {
                init(selectorId, bindings.get(selectorId));
            } catch (RuntimeException ex) {
                LOG.warn("Could not initialize a deferred gRPC client", ex);
            }
        }
    }

    private RetiredClient retire(final String selectorId) {
        ShenyuGrpcClient client = active.get(selectorId);
        if (Objects.nonNull(client)) {
            client.stopAdmission();
            active.remove(selectorId);
            RetiredClient entry = new RetiredClient(client, nanoTime.getAsLong(), graceNanos, observations.get(client));
            retired.computeIfAbsent(selectorId, key -> new ArrayList<>()).add(entry);
            if (Objects.nonNull(entry.generation)) {
                entry.generation.retire(entry.started, graceNanos);
            }
            return entry;
        }
        return null;
    }

    private void removeTerminated(final String selectorId) {
        List<RetiredClient> generations = retired.get(selectorId);
        if (Objects.nonNull(generations) && generations.removeIf(this::terminated) && generations.isEmpty()) {
            retired.remove(selectorId);
        }
    }

    private boolean terminated(final RetiredClient entry) {
        if (!entry.client.isTerminated()) {
            return false;
        }
        if (Objects.nonNull(entry.generation)) {
            observations.remove(entry.client);
            entry.generation.terminate(nanoTime.getAsLong(), histories);
        }
        return true;
    }

    private void closeGracefully(final RetiredClient entry) {
        if (Objects.isNull(entry)) {
            return;
        }
        boolean failed = false;
        try {
            entry.client.close();
        } catch (RuntimeException ex) {
            failed = true;
            LOG.warn("Graceful gRPC client shutdown failed", ex);
        } finally {
            entry.completed(false, failed);
        }
    }

    private void forceExpired(final RetiredClient entry) {
        ShenyuGrpcClient client = entry.client;
        if (!client.isTerminated()) {
            boolean failed = false;
            if (Objects.nonNull(entry.generation)) {
                entry.generation.forcing();
            }
            try {
                client.forceShutdown();
            } catch (RuntimeException ex) {
                failed = true;
                LOG.warn("Forced gRPC client shutdown failed", ex);
            } finally {
                synchronized (this) {
                    entry.forceAttempts++;
                    entry.completed(true, failed);
                }
            }
            if (entry.shutdownExhausted() && !client.isTerminated()) {
                LOG.warn("Exhausted gRPC client shutdown attempts with {} outstanding calls", client.activeCalls());
            }
        }
    }

    private static final class RetiredClient {

        private final ShenyuGrpcClient client;

        private final long started;

        private final long graceNanos;

        private final GrpcGeneration generation;

        private int forceAttempts;

        private RetiredClient(final ShenyuGrpcClient client, final long started, final long graceNanos, final GrpcGeneration generation) {
            this.generation = generation;
            this.client = client;
            this.started = started;
            this.graceNanos = graceNanos;
        }

        private void completed(final boolean forced, final boolean failed) {
            if (Objects.nonNull(generation)) {
                generation.completed(forced, failed, forced && shutdownExhausted());
            }
        }

        private boolean shutdownExhausted() {
            return forceAttempts >= MAX_FORCE_ATTEMPTS;
        }
    }
}

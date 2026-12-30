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

import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.base.lifecycle.ResourceRetirementSource;
import org.apache.shenyu.plugin.grpc.client.ShenyuGrpcClient;

import java.lang.ref.WeakReference;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.BooleanSupplier;
import java.util.function.LongSupplier;

/** Per-context index. Registry transitions publish rows, readers never take the registry lock. */
public final class GrpcRetirement implements ResourceRetirementSource, AutoCloseable {

    private static final int MAX_LIVE = 128;

    private static final int MAX_HISTORY = 32;

    private static final long HISTORY_NANOS = TimeUnit.MINUTES.toNanos(5);

    private final String instance = UUID.randomUUID().toString();

    private final References references;

    private final LongSupplier clock;

    private final List<GrpcGeneration> live = new ArrayList<>();

    private final List<GrpcGeneration> history = new ArrayList<>();

    // Readers must see the evicted count and the remaining generations from the same publication.
    private volatile PublishedIndex published = new PublishedIndex(List.of(), 0);

    private final AtomicLong lost = new AtomicLong();

    private final AtomicLong invalidations = new AtomicLong();

    private long expired;

    private Set<GrpcRetirement> histories;

    private volatile ShenyuPlugin plugin;

    private volatile boolean missing;

    private volatile boolean closed;

    public GrpcRetirement(final References references) {
        this(references, System::nanoTime);
    }

    GrpcRetirement(final References references, final LongSupplier clock) {
        this.references = references;
        this.clock = clock;
    }

    /**
     * Bind the exact installed plugin.
     *
     * @param plugin context-owned plugin
     */
    public void bind(final ShenyuPlugin plugin) {
        this.plugin = plugin;
    }

    @Override
    public boolean ownedBy(final References identity) {
        return !closed && references == identity;
    }

    @Override
    public long invalidationVersion() {
        return invalidations.get();
    }

    @Override
    public String pluginRef(final ShenyuPlugin candidate) {
        return Objects.nonNull(candidate) && plugin == candidate ? instance : null;
    }

    @Override
    public SelectorLink selectorLink(final SelectorData selector) {
        if (!PluginEnum.GRPC.getName().equals(selector.getPluginName())) {
            return null;
        }
        for (GrpcGeneration generation : published.generations()) {
            if (generation.matches(selector)) {
                String ref = references.selectorRef(selector.getNamespaceId(), selector.getPluginName(), selector.getId());
                return generation.verify(ref);
            }
        }
        return null;
    }

    /**
     * Initialize from a selector callback.
     *
     * @param selector observed selector
     */
    public void initialize(final SelectorData selector) {
        String id = selector.getId();
        Binding binding = capture(id, selector.getNamespaceId(), selector);
        GrpcClientCache.publish(id, binding);
    }

    /**
     * Initialize from a discovery callback.
     *
     * @param id selector identifier
     * @param namespace callback namespace
     */
    public void initialize(final String id, final String namespace) {
        GrpcClientCache.publish(id, capture(id, namespace, null));
    }

    Binding capture(final String id, final String namespace, final SelectorData selector) {
        if (closed) {
            return null;
        }
        try {
            String ref = references.selectorRef(namespace, PluginEnum.GRPC.getName(), id);
            if (Objects.nonNull(ref)) {
                String digest = Objects.isNull(selector) ? "" : references.handleDigest(selector.getHandle());
                Origin origin = Objects.isNull(selector) ? Origin.DISCOVERY : Origin.SELECTOR;
                return new Binding(new WeakReference<>(this), namespace, ref, digest, new WeakReference<>(selector), origin);
            }
        } catch (RuntimeException ignored) {
            // Observation failure cannot prevent publication.
        }
        lost.incrementAndGet();
        return null;
    }

    void conflict() {
        invalidations.incrementAndGet();
    }

    void unavailable() {
        missing = true;
    }

    void dropped() {
        lost.incrementAndGet();
    }

    synchronized GrpcGeneration publish(final Binding binding, final ShenyuGrpcClient client) {
        if (closed || live.size() >= MAX_LIVE) {
            dropped();
            return null;
        }
        GrpcGeneration generation = new GrpcGeneration(binding, client, instance);
        live.add(generation);
        refreshIndex();
        return generation;
    }

    synchronized void terminated(final GrpcGeneration generation, final Set<GrpcRetirement> owners, final long now) {
        if (live.remove(generation) && !closed) {
            if (Objects.isNull(histories)) {
                histories = owners;
                histories.add(this);
            }
            evictExpired(now);
            if (history.size() >= MAX_HISTORY) {
                history.remove(0);
                dropped();
            }
            history.add(generation);
            refreshIndex();
        }
    }

    synchronized void expireHistory() {
        if (!closed && evictExpired(clock.getAsLong())) {
            refreshIndex();
            if (history.isEmpty()) {
                unregister();
            }
        }
    }

    private void unregister() {
        if (Objects.nonNull(histories)) {
            histories.remove(this);
            histories = null;
        }
    }

    private boolean evictExpired(final long now) {
        int previous = history.size();
        history.removeIf(generation -> generation.expired(now, HISTORY_NANOS));
        expired += previous - history.size();
        return previous != history.size();
    }

    private void refreshIndex() {
        List<GrpcGeneration> current = new ArrayList<>(live);
        current.addAll(history);
        published = new PublishedIndex(List.copyOf(current), expired);
    }

    @Override
    public Map<String, Object> snapshot(final BooleanSupplier cancelled) {
        long version = invalidations.get();
        List<GrpcGeneration.Sample> samples = new ArrayList<>();
        PublishedIndex index = published;
        long now = clock.getAsLong();
        long expiredCount = index.expired();
        boolean incomplete = false;
        for (GrpcGeneration generation : index.generations()) {
            if (cancelled.getAsBoolean()) {
                break;
            }
            if (generation.expired(now, HISTORY_NANOS)) {
                expiredCount++;
            } else if (!generation.conflicted()) {
                GrpcGeneration.Sample sample = generation.sample(now);
                if (Objects.isNull(sample)) {
                    incomplete = true;
                } else {
                    samples.add(sample);
                }
            }
        }
        samples.sort(Comparator.comparing(GrpcGeneration.Sample::priority));
        List<Map<String, Object>> rows = samples.stream().map(GrpcGeneration.Sample::row).toList();
        if (closed || version != invalidations.get()) {
            return Map.of("coverage", closed ? "UNKNOWN" : "CONTEXT_MISMATCH", "generations", List.of());
        }
        Map<String, Object> result = new LinkedHashMap<>();
        result.put("generations", rows);
        result.put("dropped", lost.get());
        result.put("expired", expiredCount);
        result.put("coverage", coverage(incomplete));
        return result;
    }

    private String coverage(final boolean incomplete) {
        if (closed || Objects.isNull(plugin)) {
            return "UNKNOWN";
        }
        if (invalidations.get() > 0) {
            return "CONTEXT_MISMATCH";
        }
        return incomplete || missing || lost.get() > 0 ? "PARTIAL" : "AVAILABLE";
    }

    @Override
    public synchronized void close() {
        closed = true;
        invalidations.incrementAndGet();
        unregister();
        plugin = null;
        history.clear();
        live.clear();
        published = new PublishedIndex(List.of(), expired);
    }

    private record PublishedIndex(List<GrpcGeneration> generations, long expired) {
    }

    enum Origin {
        SELECTOR, DISCOVERY, RESTORE
    }

    record Binding(WeakReference<GrpcRetirement> owner, String namespace, String selectorRef, String digest,
                   WeakReference<SelectorData> selector, Origin origin) {

        boolean sameOrigin(final Binding other) {
            if (Objects.isNull(other) || owner.get() != other.owner.get() || origin != other.origin) {
                return false;
            }
            return selectorRef.equals(other.selectorRef) && digest.equals(other.digest);
        }
    }
}

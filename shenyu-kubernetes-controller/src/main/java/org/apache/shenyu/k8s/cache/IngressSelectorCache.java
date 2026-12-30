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

package org.apache.shenyu.k8s.cache;

import com.google.common.collect.Maps;
import org.apache.shenyu.k8s.common.BackendTarget;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayList;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicLong;

/**
 * Maps each Ingress and its routing plugin to selector IDs, owning plugins, and optional backend bindings.
 */
public final class IngressSelectorCache implements SelectorCache {

    private static final Logger LOG = LoggerFactory.getLogger(IngressSelectorCache.class);

    private static final IngressSelectorCache INSTANCE = new IngressSelectorCache();

    private static final Map<String, Map<String, SelectorBinding>> SELECTOR_MAP = Maps.newConcurrentMap();

    private static final Object LOCK = new Object();

    private static final String KEY_SEPARATOR = "/";

    private static final AtomicLong GROWING_ID = new AtomicLong(10);

    private IngressSelectorCache() {
    }

    /**
     * Get singleton of IngressSelectorCache.
     *
     * @return IngressSelectorCache
     */
    public static IngressSelectorCache getInstance() {
        return INSTANCE;
    }

    /**
     * Replace the IDs for a single-owner Ingress. The routing plugin owns every ID in this list.
     * Existing backend bindings are preserved for retained IDs. For mixed owners, register each
     * selector with its actual plugin using {@link #put(String, String, String, String, String)}
     * or {@link #putBinding(String, String, String, String, SelectorBinding)}.
     *
     * @param namespace ingress namespace
     * @param name ingress name
     * @param pluginName plugin name
     * @param selectorIdList selector id list
     * @return the previous selector id list
     */
    @Override
    public List<String> put(final String namespace,
                            final String name,
                            final String pluginName,
                            final List<String> selectorIdList) {
        Objects.requireNonNull(selectorIdList, "selectorIdList must not be null");
        String key = getKey(namespace, name, pluginName);
        synchronized (LOCK) {
            Map<String, SelectorBinding> existing = SELECTOR_MAP.get(key);
            Map<String, SelectorBinding> next = new LinkedHashMap<>(selectorIdList.size());
            for (String selectorId : selectorIdList) {
                SelectorBinding prior = Objects.nonNull(existing) ? existing.get(selectorId) : null;
                SelectorBinding retained = Objects.nonNull(prior) && prior.hasBackend()
                        ? new SelectorBinding(pluginName, prior.primary(), prior.fallback())
                        : new SelectorBinding(pluginName, null, null);
                next.put(selectorId, retained);
            }
            Map<String, SelectorBinding> previous = SELECTOR_MAP.put(key, next);
            return Objects.isNull(previous) ? null : new ArrayList<>(previous.keySet());
        }
    }

    /**
     * Put selector id by ingress.
     *
     * @param namespace namespace
     * @param name name
     * @param pluginName plugin name
     * @param selectorId selector id
     * @return a copy of the selector id list after insertion
     */
    public List<String> put(final String namespace,
                            final String name,
                            final String pluginName,
                            final String selectorId) {
        return putBinding(namespace, name, pluginName, selectorId, new SelectorBinding(pluginName, null, null));
    }

    /**
     * Keep the routing plugin as the lookup key even for selectors owned by another plugin.
     *
     * @param namespace ingress namespace
     * @param name ingress name
     * @param pluginName ingress routing plugin
     * @param selectorId selector id
     * @param selectorPlugin plugin owning the selector
     */
    public void put(final String namespace, final String name, final String pluginName, final String selectorId, final String selectorPlugin) {
        putBinding(namespace, name, pluginName, selectorId, new SelectorBinding(selectorPlugin, null, null));
    }

    /**
     * Put selector id by ingress together with its owning plugin and optional Kubernetes Service
     * backend binding. A binding without a primary target stores the owner plugin without a
     * backend binding so unrelated Service updates ignore it while cleanup still deletes it under
     * the owning plugin.
     *
     * @param namespace ingress namespace
     * @param name ingress name
     * @param pluginName ingress routing plugin
     * @param selectorId selector id
     * @param binding optional ownership and backend binding, may be null
     * @return a copy of the selector id list after insertion
     */
    public List<String> putBinding(final String namespace,
                                   final String name,
                                   final String pluginName,
                                   final String selectorId,
                                   final SelectorBinding binding) {
        String key = getKey(namespace, name, pluginName);
        SelectorBinding normalized = normalizeBinding(namespace, name, pluginName, selectorId, binding);
        synchronized (LOCK) {
            Map<String, SelectorBinding> selectors = SELECTOR_MAP.computeIfAbsent(key, k -> new LinkedHashMap<>());
            if (Objects.nonNull(selectorId)) {
                selectors.put(selectorId, normalized);
            }
            return new ArrayList<>(selectors.keySet());
        }
    }

    /**
     * Get a snapshot for cleanup, including selectors that no longer have rules.
     *
     * @param namespace ingress namespace
     * @param name ingress name
     * @param pluginName ingress routing plugin
     * @return selector ids mapped to their owning plugins
     */
    public Map<String, String> getSelectorPlugins(final String namespace, final String name, final String pluginName) {
        synchronized (LOCK) {
            Map<String, SelectorBinding> selectors = SELECTOR_MAP.get(getKey(namespace, name, pluginName));
            if (Objects.isNull(selectors) || selectors.isEmpty()) {
                return Collections.emptyMap();
            }
            Map<String, String> result = new LinkedHashMap<>(selectors.size());
            selectors.forEach((selectorId, binding) -> result.put(selectorId, binding.ownerPlugin()));
            return result;
        }
    }

    /**
     * Get a defensive copy of the Selector id list by ingress.
     *
     * @param namespace ingress namespace
     * @param name ingress name
     * @param pluginName plugin name
     * @return Selector id list copy, or null when absent
     */
    @Override
    public List<String> get(final String namespace, final String name, final String pluginName) {
        synchronized (LOCK) {
            Map<String, SelectorBinding> selectors = SELECTOR_MAP.get(getKey(namespace, name, pluginName));
            return Objects.isNull(selectors) ? null : new ArrayList<>(selectors.keySet());
        }
    }

    /**
     * Get an unmodifiable snapshot of selectors with non-null backend bindings for an ingress and
     * routing plugin. Selectors without a binding (such as {@code contextPath} or 4-arg entries)
     * are excluded.
     *
     * @param namespace ingress namespace
     * @param name ingress name
     * @param routingPlugin routing plugin name
     * @return unmodifiable snapshot of bound selectors, never null
     */
    public Map<String, SelectorBinding> getBindings(final String namespace,
                                                    final String name,
                                                    final String routingPlugin) {
        synchronized (LOCK) {
            Map<String, SelectorBinding> selectors = SELECTOR_MAP.get(getKey(namespace, name, routingPlugin));
            if (Objects.isNull(selectors) || selectors.isEmpty()) {
                return Collections.emptyMap();
            }
            Map<String, SelectorBinding> bindings = new LinkedHashMap<>(selectors.size());
            selectors.forEach((selectorId, binding) -> {
                if (Objects.nonNull(binding) && binding.hasBackend()) {
                    bindings.put(selectorId, binding);
                }
            });
            return bindings.isEmpty() ? Collections.emptyMap() : Collections.unmodifiableMap(bindings);
        }
    }

    /**
     * Remove Selector id list and bindings by ingress.
     *
     * @param namespace ingress namespace
     * @param name ingress name
     * @param pluginName plugin name
     * @return removed selector id list, or null when absent
     */
    @Override
    public List<String> remove(final String namespace, final String name, final String pluginName) {
        synchronized (LOCK) {
            Map<String, SelectorBinding> removed = SELECTOR_MAP.remove(getKey(namespace, name, pluginName));
            return Objects.isNull(removed) ? null : new ArrayList<>(removed.keySet());
        }
    }

    /**
     * Forget only the ID and owner pairs that were successfully cleaned up. Registrations
     * made during repository calls must survive for the next reconciliation.
     *
     * @param namespace ingress namespace
     * @param name ingress name
     * @param pluginName ingress routing plugin
     * @param cleaned selector ownership snapshot used for cleanup
     */
    public void removeCleanedSelectors(final String namespace, final String name, final String pluginName, final Map<String, String> cleaned) {
        synchronized (LOCK) {
            SELECTOR_MAP.computeIfPresent(getKey(namespace, name, pluginName), (key, current) -> {
                current.entrySet().removeIf(entry -> cleaned.containsKey(entry.getKey())
                        && Objects.equals(cleaned.get(entry.getKey()), entry.getValue().ownerPlugin()));
                return current.isEmpty() ? null : current;
            });
        }
    }

    private static SelectorBinding normalizeBinding(final String namespace,
                                                    final String name,
                                                    final String pluginName,
                                                    final String selectorId,
                                                    final SelectorBinding binding) {
        String rawOwner = Objects.isNull(binding) ? null : binding.ownerPlugin();
        if (Objects.nonNull(selectorId) && Objects.isNull(rawOwner)) {
            LOG.warn("Missing owner for selector {} on Ingress {}/{}. Falling back to routing plugin {}", selectorId, namespace, name, pluginName);
        }
        String ownerPlugin = Objects.requireNonNullElse(rawOwner, pluginName);
        BackendTarget primary = Objects.isNull(binding) ? null : binding.primary();
        BackendTarget fallback = Objects.nonNull(primary) ? binding.fallback() : null;
        return new SelectorBinding(ownerPlugin, primary, fallback);
    }

    /**
     * Get auto-incremented selector id.
     *
     * @return selector id
     */
    public String generateSelectorId() {
        return String.valueOf(GROWING_ID.getAndIncrement());
    }

    /**
     * Get auto-incremented rule id.
     *
     * @return rule id
     */
    public String generateRuleId() {
        return String.valueOf(GROWING_ID.getAndIncrement());
    }

    /**
     * Get auto-incremented metadata id.
     *
     * @return metadata id
     */
    public String generateMetaDataId() {
        return String.valueOf(GROWING_ID.getAndIncrement());
    }

    private String getKey(final String namespace, final String name, final String pluginName) {
        return namespace + KEY_SEPARATOR + name + KEY_SEPARATOR + pluginName;
    }

    /**
     * Plugin ownership and optional backend binding for an Ingress selector.
     *
     * @param ownerPlugin plugin owning the selector (used for deletion cleanup)
     * @param primary primary backend target declared by the Ingress path (or rule-less defaultBackend)
     * @param fallback optional fallback backend target declared by {@code spec.defaultBackend}
     */
    public record SelectorBinding(String ownerPlugin, BackendTarget primary, BackendTarget fallback) {

        /**
         * Create a binding with no fallback target and deferred owner plugin normalization.
         *
         * @param primary primary backend target
         */
        public SelectorBinding(final BackendTarget primary) {
            this(null, primary, null);
        }

        /**
         * Create a binding with deferred owner plugin normalization.
         *
         * @param primary primary backend target
         * @param fallback optional fallback backend target
         */
        public SelectorBinding(final BackendTarget primary, final BackendTarget fallback) {
            this(null, primary, fallback);
        }

        /**
         * Check whether this binding tracks a Kubernetes backend Service.
         *
         * @return true when a primary backend target is present
         */
        public boolean hasBackend() {
            return Objects.nonNull(primary);
        }

        /**
         * Check whether the given Service name is referenced as either primary or fallback backend.
         *
         * @param serviceName Kubernetes Service name
         * @return true when matched
         */
        public boolean references(final String serviceName) {
            if (Objects.isNull(serviceName)) {
                return false;
            }
            return (Objects.nonNull(primary) && serviceName.equals(primary.serviceName()))
                    || (Objects.nonNull(fallback) && serviceName.equals(fallback.serviceName()));
        }
    }
}

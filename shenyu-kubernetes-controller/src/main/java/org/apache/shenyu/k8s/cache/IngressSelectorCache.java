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
import org.apache.shenyu.k8s.common.IngressBackendPort;

import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.atomic.AtomicLong;

/**
 * The cache mapping Ingress to Selector id list.
 */
public final class IngressSelectorCache implements SelectorCache {

    private static final IngressSelectorCache INSTANCE = new IngressSelectorCache();

    private static final Map<String, List<String>> SELECTOR_MAP = Maps.newConcurrentMap();

    private static final Map<String, Map<String, SelectorBackend>> SELECTOR_BACKEND_MAP = Maps.newConcurrentMap();

    private static final Object LOCK = new Object();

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
     * Put selector id list by ingress.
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
        String key = getKey(namespace, name, pluginName);
        synchronized (LOCK) {
            List<String> stored = Objects.isNull(selectorIdList) ? null : new ArrayList<>(selectorIdList);
            List<String> previous = Objects.isNull(stored)
                    ? SELECTOR_MAP.remove(key)
                    : SELECTOR_MAP.put(key, stored);
            removeStaleBackends(key, previous, stored);
            return Objects.isNull(previous) ? null : new ArrayList<>(previous);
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
        String key = getKey(namespace, name, pluginName);
        synchronized (LOCK) {
            List<String> selectorIdList = SELECTOR_MAP.computeIfAbsent(key, k -> new ArrayList<>());
            selectorIdList.add(selectorId);
            return new ArrayList<>(selectorIdList);
        }
    }

    /**
     * Put selector id by ingress together with its owning Kubernetes Service backend binding.
     * Passing a null backend (or a backend with a null serviceName) clears any prior binding
     * recorded for this selector under the same ingress and plugin.
     *
     * @param namespace ingress namespace
     * @param name ingress name
     * @param pluginName plugin name
     * @param selectorId selector id
     * @param backend owning service backend binding, may be null
     * @return a copy of the selector id list after insertion
     */
    public List<String> put(final String namespace,
                            final String name,
                            final String pluginName,
                            final String selectorId,
                            final SelectorBackend backend) {
        String key = getKey(namespace, name, pluginName);
        synchronized (LOCK) {
            if (Objects.nonNull(selectorId)) {
                updateBackendLocked(key, selectorId, backend);
            }
            List<String> selectorIdList = SELECTOR_MAP.computeIfAbsent(key, k -> new ArrayList<>());
            selectorIdList.add(selectorId);
            return new ArrayList<>(selectorIdList);
        }
    }

    /**
     * Get the owning Kubernetes Service backend binding recorded for a selector under an ingress and plugin.
     *
     * @param namespace ingress namespace
     * @param name ingress name
     * @param pluginName plugin name
     * @param selectorId selector id
     * @return backend binding, or null when absent
     */
    public SelectorBackend getBackend(final String namespace,
                                      final String name,
                                      final String pluginName,
                                      final String selectorId) {
        if (Objects.isNull(selectorId)) {
            return null;
        }
        String key = getKey(namespace, name, pluginName);
        synchronized (LOCK) {
            Map<String, SelectorBackend> bindings = SELECTOR_BACKEND_MAP.get(key);
            return Objects.isNull(bindings) ? null : bindings.get(selectorId);
        }
    }

    /**
     * Get a copy of the Selector id list by ingress.
     *
     * @param namespace ingress namespace
     * @param name ingress name
     * @param pluginName plugin name
     * @return a defensive copy of the selector id list, or null when absent
     */
    @Override
    public List<String> get(final String namespace, final String name, final String pluginName) {
        synchronized (LOCK) {
            List<String> selectorIds = SELECTOR_MAP.get(getKey(namespace, name, pluginName));
            return Objects.isNull(selectorIds) ? null : new ArrayList<>(selectorIds);
        }
    }

    /**
     * Get selector ids for an ingress whose backend binding matches the given Service name
     * (either as the primary path Service or as the {@code defaultBackend} fallback Service).
     * Selectors without a recorded backend binding are ignored so unrelated Service updates
     * cannot overwrite them.
     *
     * @param namespace ingress namespace
     * @param name ingress name
     * @param pluginName plugin name
     * @param serviceName Kubernetes Service name
     * @return matching selector ids, never null
     */
    public List<String> getByService(final String namespace,
                                     final String name,
                                     final String pluginName,
                                     final String serviceName) {
        if (Objects.isNull(serviceName)) {
            return Collections.emptyList();
        }
        String key = getKey(namespace, name, pluginName);
        synchronized (LOCK) {
            List<String> selectorIds = SELECTOR_MAP.get(key);
            if (Objects.isNull(selectorIds) || selectorIds.isEmpty()) {
                return Collections.emptyList();
            }
            Map<String, SelectorBackend> bindings = SELECTOR_BACKEND_MAP.get(key);
            if (Objects.isNull(bindings) || bindings.isEmpty()) {
                return Collections.emptyList();
            }
            List<String> matched = new ArrayList<>(selectorIds.size());
            for (String selectorId : selectorIds) {
                SelectorBackend backend = bindings.get(selectorId);
                if (Objects.nonNull(backend) && backend.matchesService(serviceName)) {
                    matched.add(selectorId);
                }
            }
            return matched;
        }
    }

    /**
     * Remove Selector id list by ingress.
     *
     * @param namespace ingress namespace
     * @param name ingress name
     * @param pluginName plugin name
     * @return selector id list
     */
    @Override
    public List<String> remove(final String namespace, final String name, final String pluginName) {
        String key = getKey(namespace, name, pluginName);
        synchronized (LOCK) {
            SELECTOR_BACKEND_MAP.remove(key);
            return SELECTOR_MAP.remove(key);
        }
    }

    private void updateBackendLocked(final String key, final String selectorId, final SelectorBackend backend) {
        if (Objects.nonNull(backend) && Objects.nonNull(backend.serviceName())) {
            SELECTOR_BACKEND_MAP.computeIfAbsent(key, k -> Maps.newConcurrentMap()).put(selectorId, backend);
            return;
        }
        Map<String, SelectorBackend> bindings = SELECTOR_BACKEND_MAP.get(key);
        if (Objects.nonNull(bindings)) {
            bindings.remove(selectorId);
            if (bindings.isEmpty()) {
                SELECTOR_BACKEND_MAP.remove(key);
            }
        }
    }

    private void removeStaleBackends(final String key, final List<String> previous, final List<String> current) {
        if (Objects.isNull(current) || current.isEmpty()) {
            SELECTOR_BACKEND_MAP.remove(key);
            return;
        }
        Map<String, SelectorBackend> bindings = SELECTOR_BACKEND_MAP.get(key);
        if (Objects.isNull(previous) || Objects.isNull(bindings)) {
            return;
        }
        Set<String> retained = new HashSet<>(current);
        for (String selectorId : previous) {
            if (Objects.nonNull(selectorId) && !retained.contains(selectorId)) {
                bindings.remove(selectorId);
            }
        }
        if (bindings.isEmpty()) {
            SELECTOR_BACKEND_MAP.remove(key);
        }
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
        return String.format("%s-%s-%s", namespace, name, pluginName);
    }

    /**
     * Owning Kubernetes Service backend binding for an Ingress selector, optionally retaining
     * a {@code defaultBackend} fallback Service so empty primary endpoints can fall back and
     * later self-heal once the primary Service gains endpoints.
     *
     * @param serviceName primary Kubernetes Service name
     * @param port primary backend Service port, may be null
     * @param fallbackServiceName optional fallback Kubernetes Service name, may be null
     * @param fallbackPort optional fallback backend Service port, may be null
     */
    public record SelectorBackend(String serviceName,
                                  IngressBackendPort port,
                                  String fallbackServiceName,
                                  IngressBackendPort fallbackPort) {

        /**
         * Create a binding with no fallback Service.
         *
         * @param serviceName primary Kubernetes Service name
         * @param port primary backend Service port, may be null
         */
        public SelectorBackend(final String serviceName, final IngressBackendPort port) {
            this(serviceName, port, null, null);
        }

        /**
         * Check whether the given Service name is this selector's primary Service.
         *
         * @param candidateServiceName Kubernetes Service name
         * @return true when it matches {@link #serviceName()}
         */
        public boolean isPrimaryService(final String candidateServiceName) {
            return Objects.nonNull(candidateServiceName) && candidateServiceName.equals(serviceName);
        }

        /**
         * Check whether the given Service name matches either the primary or fallback Service.
         *
         * @param candidateServiceName Kubernetes Service name
         * @return true when it matches {@link #serviceName()} or {@link #fallbackServiceName()}
         */
        public boolean matchesService(final String candidateServiceName) {
            return Objects.nonNull(candidateServiceName)
                    && (candidateServiceName.equals(serviceName) || candidateServiceName.equals(fallbackServiceName));
        }
    }
}

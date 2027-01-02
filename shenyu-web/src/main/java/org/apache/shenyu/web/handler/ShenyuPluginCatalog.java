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

package org.apache.shenyu.web.handler;

import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.PluginOrderResolver;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.utils.ResponseCachePolicy;
import org.apache.shenyu.web.loader.ShenyuPluginClassLoader;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.BiConsumer;
import java.util.stream.Collectors;

/**
 * Authoritative catalog and lifecycle boundary shared across gateway request executors.
 *
 * <p>This catalog owns the installed plugin set, the legacy-ordered enabled plugin list,
 * lifecycle change notifications, and execution resource leases for dynamically loaded
 * extension class loaders. It intentionally tracks plugin instances and enablement only;
 * selector, rule, and plugin business data remain live in {@link BaseDataCache} and
 * {@code PluginDataHandler} instances.</p>
 */
public final class ShenyuPluginCatalog {

    private static final Logger LOG = LoggerFactory.getLogger(ShenyuPluginCatalog.class);

    private final List<ShenyuPlugin> sourcePlugins;

    private final BiConsumer<String, String> cacheBypassWarning;

    private final CopyOnWriteArrayList<PluginLifecycleListener> listeners = new CopyOnWriteArrayList<>();

    private final AtomicLong version = new AtomicLong();

    private volatile List<ShenyuPlugin> enabledPlugins;

    private volatile Map<String, ShenyuPlugin> installedPluginMap;

    private volatile Set<String> enabledPluginNames;

    private final Map<String, AnchorKey> deferredAnchors = new HashMap<>();

    private final Map<String, Integer> declaredOrders = new HashMap<>();

    /**
     * Instantiates a new shared plugin catalog.
     *
     * @param initialPlugins     initial installed plugins
     * @param cacheBypassWarning callback reporting response-cache bypass warnings once per key
     */
    public ShenyuPluginCatalog(final List<ShenyuPlugin> initialPlugins,
                               final BiConsumer<String, String> cacheBypassWarning) {
        List<ShenyuPlugin> initial = Objects.isNull(initialPlugins)
                ? Collections.emptyList()
                : new ArrayList<>(initialPlugins);
        this.sourcePlugins = new ArrayList<>(initial);
        this.cacheBypassWarning = Objects.requireNonNull(cacheBypassWarning, "cacheBypassWarning must not be null");
        List<ShenyuPlugin> ordered = sortPlugins(new ArrayList<>(initial));
        publishState(ordered);
    }

    /**
     * Gets an immutable snapshot of all installed plugins regardless of enablement.
     *
     * @return unmodifiable list of installed plugins
     */
    public List<ShenyuPlugin> getInstalledPlugins() {
        return List.copyOf(installedPluginMap.values());
    }

    /**
     * Gets an immutable map of installed plugins keyed by plugin name.
     *
     * @return unmodifiable installed plugin map
     */
    public Map<String, ShenyuPlugin> getInstalledPluginMap() {
        return installedPluginMap;
    }

    /**
     * Look up an installed plugin by name.
     *
     * @param pluginName plugin name
     * @return matching installed plugin when present
     */
    public Optional<ShenyuPlugin> findInstalledPlugin(final String pluginName) {
        if (Objects.isNull(pluginName)) {
            return Optional.empty();
        }
        return Optional.ofNullable(installedPluginMap.get(pluginName));
    }

    /**
     * Gets the current sorted snapshot of enabled plugins for legacy chain execution.
     *
     * @return unmodifiable list of enabled plugins
     */
    public List<ShenyuPlugin> getEnabledPlugins() {
        return enabledPlugins;
    }

    /**
     * Whether a plugin is currently both installed and enabled in the catalog.
     *
     * @param pluginName plugin name
     * @return true when installed and enabled
     */
    public boolean isPluginEnabled(final String pluginName) {
        return Objects.nonNull(pluginName) && enabledPluginNames.contains(pluginName);
    }

    /**
     * Check whether every required plugin dependency is installed and enabled.
     *
     * <p>Graph executors can use this fail-closed check when revalidating or admitting new
     * requests without affecting legacy execution.</p>
     *
     * @param requiredPluginNames required plugin names
     * @return true when all required plugins are installed and enabled
     */
    public boolean areRequiredPluginsAvailable(final Collection<String> requiredPluginNames) {
        if (CollectionUtils.isEmpty(requiredPluginNames)) {
            return true;
        }
        Set<String> enabled = enabledPluginNames;
        for (String name : requiredPluginNames) {
            if (Objects.isNull(name) || !enabled.contains(name)) {
                return false;
            }
        }
        return true;
    }

    /**
     * Gets the current monotonic catalog version.
     *
     * @return catalog version
     */
    public long getVersion() {
        return version.get();
    }

    /**
     * Register a lifecycle listener to observe catalog transitions.
     *
     * @param listener lifecycle observer
     * @return handle that unregisters the listener on close
     */
    public PluginExecutionLease registerListener(final PluginLifecycleListener listener) {
        Objects.requireNonNull(listener, "listener must not be null");
        listeners.addIfAbsent(listener);
        return () -> listeners.remove(listener);
    }

    /**
     * Acquire execution resource leases for any dynamically loaded extension plugins in the snapshot.
     *
     * <p>Returns {@link PluginExecutionLease#NOOP} without allocating when all plugins come from
     * non-extension class loaders.</p>
     *
     * <p>Acquisition is all-or-nothing: when any extension class loader rejects the lease (for
     * example because it was retired concurrently), every lease already acquired for earlier
     * loaders is released before the failure is rethrown.</p>
     *
     * @param plugins plugins participating in an execution snapshot
     * @return idempotent lease handle to close when the execution terminates
     */
    public PluginExecutionLease acquireExecutionLease(final Collection<ShenyuPlugin> plugins) {
        if (CollectionUtils.isEmpty(plugins)) {
            return PluginExecutionLease.NOOP;
        }
        Set<ShenyuPluginClassLoader> loaders = null;
        for (ShenyuPlugin plugin : plugins) {
            if (Objects.isNull(plugin)) {
                continue;
            }
            ClassLoader classLoader = plugin.getClass().getClassLoader();
            if (classLoader instanceof ShenyuPluginClassLoader) {
                if (Objects.isNull(loaders)) {
                    loaders = new LinkedHashSet<>();
                }
                loaders.add((ShenyuPluginClassLoader) classLoader);
            }
        }
        if (Objects.isNull(loaders)) {
            return PluginExecutionLease.NOOP;
        }
        List<AutoCloseable> leases = new ArrayList<>(loaders.size());
        try {
            for (ShenyuPluginClassLoader loader : loaders) {
                leases.add(loader.acquireLease());
            }
        } catch (RuntimeException ex) {
            releaseLeases(leases, ex);
            throw ex;
        }
        return new CompositeExecutionLease(leases);
    }

    private static void releaseLeases(final List<AutoCloseable> leases, final RuntimeException failure) {
        for (AutoCloseable lease : leases) {
            try {
                lease.close();
            } catch (Exception releaseFailure) {
                LOG.warn("Failed to release partially acquired plugin execution lease", releaseFailure);
                failure.addSuppressed(releaseFailure);
            }
        }
    }

    /**
     * Add or replace extension plugins atomically in the catalog.
     *
     * @param extPlugins extension plugins to install or replace
     * @return updated enabled plugin snapshot
     */
    public List<ShenyuPlugin> putExtPlugins(final List<ShenyuPlugin> extPlugins) {
        if (CollectionUtils.isEmpty(extPlugins)) {
            return enabledPlugins;
        }
        PluginLifecycleEvent event;
        synchronized (this) {
            List<ShenyuPlugin> currentEnabled = enabledPlugins;
            List<ShenyuPlugin> added = extPlugins.stream()
                    .filter(e -> currentEnabled.stream().noneMatch(plugin -> Objects.equals(plugin.named(), e.named())))
                    .collect(Collectors.toList());
            List<ShenyuPlugin> updated = extPlugins.stream()
                    .filter(e -> currentEnabled.stream().anyMatch(plugin -> Objects.equals(plugin.named(), e.named())))
                    .collect(Collectors.toList());
            if (CollectionUtils.isEmpty(added) && CollectionUtils.isEmpty(updated)) {
                return currentEnabled;
            }
            List<ShenyuPlugin> nextEnabled = new ArrayList<>(currentEnabled);
            List<ShenyuPlugin> nextSource = new ArrayList<>(sourcePlugins);
            applyAdditions(added, nextEnabled, nextSource);
            applyUpdates(updated, nextEnabled, nextSource);
            // Sort before mutating sourcePlugins so a failing plugin leaves catalog state unchanged.
            List<ShenyuPlugin> sorted = sortPlugins(nextEnabled);
            replaceSourcePlugins(nextSource);
            Set<String> affected = extPlugins.stream()
                    .map(ShenyuPlugin::named)
                    .filter(Objects::nonNull)
                    .collect(Collectors.toSet());
            event = publishAndBuildEvent(PluginLifecycleEvent.Type.EXTENSION_UPDATED, affected, sorted);
        }
        notifyListeners(event);
        return event.getEnabledPlugins();
    }

    /**
     * Remove plugin instances owned by a displaced extension class loader.
     *
     * @param classLoader displaced extension loader
     * @return updated enabled plugin snapshot
     */
    public List<ShenyuPlugin> removeExtPluginsByClassLoader(final ClassLoader classLoader) {
        PluginLifecycleEvent event;
        synchronized (this) {
            Set<String> affected = sourcePlugins.stream()
                    .filter(plugin -> plugin.getClass().getClassLoader() == classLoader)
                    .map(ShenyuPlugin::named)
                    .filter(Objects::nonNull)
                    .collect(Collectors.toSet());
            sourcePlugins.removeIf(plugin -> plugin.getClass().getClassLoader() == classLoader);
            declaredOrders.keySet().removeAll(affected);
            List<ShenyuPlugin> remaining = enabledPlugins.stream()
                    .filter(plugin -> plugin.getClass().getClassLoader() != classLoader)
                    .collect(Collectors.toList());
            List<ShenyuPlugin> sorted = sortPlugins(remaining);
            event = publishAndBuildEvent(PluginLifecycleEvent.Type.EXTENSION_REMOVED, affected, sorted);
        }
        notifyListeners(event);
        return event.getEnabledPlugins();
    }

    /**
     * Remove extension plugins by name.
     *
     * @param pluginNames plugin names to remove
     * @return updated enabled plugin snapshot
     */
    public List<ShenyuPlugin> removeExtPlugins(final Set<String> pluginNames) {
        if (CollectionUtils.isEmpty(pluginNames)) {
            return enabledPlugins;
        }
        PluginLifecycleEvent event;
        synchronized (this) {
            pluginNames.forEach(pluginName -> LOG.info("shenyu auto remove extends plugin:{}", pluginName));
            sourcePlugins.removeIf(plugin -> pluginNames.contains(plugin.named()));
            declaredOrders.keySet().removeAll(pluginNames);
            List<ShenyuPlugin> remaining = enabledPlugins.stream()
                    .filter(plugin -> !pluginNames.contains(plugin.named()))
                    .collect(Collectors.toList());
            List<ShenyuPlugin> sorted = sortPlugins(remaining);
            event = publishAndBuildEvent(PluginLifecycleEvent.Type.EXTENSION_REMOVED, pluginNames, sorted);
        }
        notifyListeners(event);
        return event.getEnabledPlugins();
    }

    /**
     * Enable an installed plugin in response to a plugin configuration event.
     *
     * @param pluginData plugin metadata
     * @return updated enabled plugin snapshot
     */
    public List<ShenyuPlugin> enablePlugin(final PluginData pluginData) {
        PluginLifecycleEvent event;
        synchronized (this) {
            List<ShenyuPlugin> toEnable = sourcePlugins.stream()
                    .filter(plugin -> plugin.named().equals(pluginData.getName()) && Boolean.TRUE.equals(pluginData.getEnabled()))
                    .collect(Collectors.toList());
            toEnable.removeAll(enabledPlugins);
            List<ShenyuPlugin> nextEnabled = new ArrayList<>(enabledPlugins);
            nextEnabled.addAll(toEnable);
            List<ShenyuPlugin> sorted = sortPlugins(nextEnabled);
            event = publishAndBuildEvent(PluginLifecycleEvent.Type.ENABLED, Set.of(pluginData.getName()), sorted);
        }
        notifyListeners(event);
        return event.getEnabledPlugins();
    }

    /**
     * Disable or delete a plugin from the active enabled list while retaining installed catalog state.
     *
     * @param pluginData plugin metadata
     * @param deleted    true when the plugin was deleted rather than disabled
     * @return updated enabled plugin snapshot
     */
    public List<ShenyuPlugin> disableOrDeletePlugin(final PluginData pluginData, final boolean deleted) {
        PluginLifecycleEvent event;
        synchronized (this) {
            List<ShenyuPlugin> nextEnabled = new ArrayList<>(enabledPlugins);
            nextEnabled.removeIf(plugin -> plugin.named().equals(pluginData.getName()));
            List<ShenyuPlugin> sorted = sortPlugins(nextEnabled);
            PluginLifecycleEvent.Type type = deleted
                    ? PluginLifecycleEvent.Type.DELETED
                    : PluginLifecycleEvent.Type.DISABLED;
            event = publishAndBuildEvent(type, Set.of(pluginData.getName()), sorted);
        }
        notifyListeners(event);
        return event.getEnabledPlugins();
    }

    /**
     * Re-sort the enabled legacy plugin list after a sort change event.
     *
     * @param affectedPlugin optional plugin name that triggered sorting
     * @return updated enabled plugin snapshot
     */
    public List<ShenyuPlugin> sortEnabledPlugins(final String affectedPlugin) {
        PluginLifecycleEvent event;
        synchronized (this) {
            List<ShenyuPlugin> sorted = sortPlugins(new ArrayList<>(enabledPlugins));
            Set<String> affected = Objects.isNull(affectedPlugin) ? Collections.emptySet() : Set.of(affectedPlugin);
            event = publishAndBuildEvent(PluginLifecycleEvent.Type.SORTED, affected, sorted);
        }
        notifyListeners(event);
        return event.getEnabledPlugins();
    }

    /**
     * Notify listeners that extension {@code PluginDataHandler} updates finished reconciling.
     *
     * @param affectedPlugins plugin names whose handlers were updated or removed
     */
    public void notifyHandlersReconciled(final Set<String> affectedPlugins) {
        if (CollectionUtils.isEmpty(affectedPlugins)) {
            return;
        }
        PluginLifecycleEvent event;
        synchronized (this) {
            long currentVersion = version.incrementAndGet();
            event = new PluginLifecycleEvent(PluginLifecycleEvent.Type.HANDLERS_RECONCILED,
                    affectedPlugins, installedPluginMap, enabledPlugins, currentVersion);
        }
        notifyListeners(event);
    }

    private void applyAdditions(final List<ShenyuPlugin> added,
                                final List<ShenyuPlugin> nextEnabled,
                                final List<ShenyuPlugin> nextSource) {
        if (CollectionUtils.isEmpty(added)) {
            return;
        }
        for (ShenyuPlugin plugin : added) {
            LOG.info("shenyu auto add extends plugins:{}", plugin.named());
            upsertByName(nextSource, plugin);
            nextEnabled.add(plugin);
        }
    }

    private void applyUpdates(final List<ShenyuPlugin> updated,
                              final List<ShenyuPlugin> nextEnabled,
                              final List<ShenyuPlugin> nextSource) {
        if (CollectionUtils.isEmpty(updated)) {
            return;
        }
        for (ShenyuPlugin plugin : updated) {
            LOG.info("shenyu auto update extends plugins:{}", plugin.named());
            declaredOrders.remove(plugin.named());
            replaceByName(nextEnabled, plugin);
            upsertByName(nextSource, plugin);
        }
    }

    private void replaceByName(final List<ShenyuPlugin> target, final ShenyuPlugin replacement) {
        for (int i = 0; i < target.size(); i++) {
            if (target.get(i).named().equals(replacement.named())) {
                target.set(i, replacement);
            }
        }
    }

    private void upsertByName(final List<ShenyuPlugin> target, final ShenyuPlugin plugin) {
        boolean replaced = false;
        for (int i = 0; i < target.size(); i++) {
            if (target.get(i).named().equals(plugin.named())) {
                target.set(i, plugin);
                replaced = true;
            }
        }
        if (!replaced) {
            target.add(plugin);
        }
    }

    private void replaceSourcePlugins(final List<ShenyuPlugin> nextSource) {
        sourcePlugins.clear();
        sourcePlugins.addAll(nextSource);
    }

    private PluginLifecycleEvent publishAndBuildEvent(final PluginLifecycleEvent.Type type,
                                                      final Set<String> affected,
                                                      final List<ShenyuPlugin> sortedEnabled) {
        publishState(sortedEnabled);
        long nextVersion = version.incrementAndGet();
        return new PluginLifecycleEvent(type, affected, installedPluginMap, enabledPlugins, nextVersion);
    }

    private void publishState(final List<ShenyuPlugin> orderedEnabled) {
        Map<String, ShenyuPlugin> installed = new LinkedHashMap<>(sourcePlugins.size());
        for (ShenyuPlugin plugin : sourcePlugins) {
            if (Objects.nonNull(plugin) && Objects.nonNull(plugin.named())) {
                installed.put(plugin.named(), plugin);
            }
        }
        List<ShenyuPlugin> enabledCopy = Collections.unmodifiableList(new ArrayList<>(orderedEnabled));
        Set<String> enabledNames = enabledCopy.stream()
                .filter(Objects::nonNull)
                .map(ShenyuPlugin::named)
                .filter(Objects::nonNull)
                .collect(Collectors.toUnmodifiableSet());
        this.installedPluginMap = Collections.unmodifiableMap(installed);
        this.enabledPlugins = enabledCopy;
        this.enabledPluginNames = enabledNames;
    }

    private void notifyListeners(final PluginLifecycleEvent event) {
        for (PluginLifecycleListener listener : listeners) {
            try {
                listener.onPluginLifecycleChange(event);
            } catch (RuntimeException ex) {
                LOG.error("Plugin lifecycle listener failed on event {} (version={}): {}",
                        event.getType(), event.getVersion(), ex.getMessage(), ex);
            }
        }
    }

    private Map<String, Integer> resolveDeferredOrders(final List<ShenyuPlugin> list) {
        Map<String, PluginData> dataByName = new HashMap<>();
        Map<String, AnchorKey> anchors = new HashMap<>();
        Map<String, AnchorKey> deferred = new HashMap<>();
        boolean hasAnchors = false;
        for (ShenyuPlugin plugin : list) {
            String name = plugin.named();
            PluginData data = BaseDataCache.getInstance().obtainPluginData(name);
            if (Objects.nonNull(data)) {
                dataByName.put(name, data);
            }
            AnchorKey key = anchorKey(plugin, data);
            anchors.put(name, key);
            if (!key.isEmpty()) {
                hasAnchors = true;
            }
            if (isDeferred(name, key, data)) {
                deferred.put(name, key);
            }
        }
        if (!hasAnchors) {
            deferredAnchors.clear();
            return Collections.emptyMap();
        }
        return commitDeferredOrders(list, dataByName, anchors, deferred);
    }

    private boolean isDeferred(final String name, final AnchorKey key, final PluginData data) {
        if (key.isEmpty()) {
            return false;
        }
        boolean marked = Objects.isNull(data)
                || Integer.valueOf(PluginOrderResolver.DEFERRED_ORDER).equals(data.getSort());
        return marked || Objects.equals(deferredAnchors.get(name), key);
    }

    private Map<String, Integer> commitDeferredOrders(final List<ShenyuPlugin> list,
                                                       final Map<String, PluginData> dataByName,
                                                       final Map<String, AnchorKey> anchors,
                                                       final Map<String, AnchorKey> deferred) {
        List<PluginOrderResolver.Node> nodes = new ArrayList<>(list.size());
        for (ShenyuPlugin plugin : list) {
            String name = plugin.named();
            if (deferred.containsKey(name)) {
                rememberDeclaredOrder(plugin);
            }
            Integer fixed = deferred.containsKey(name) ? null : effectiveSort(plugin, dataByName.get(name));
            AnchorKey key = anchors.get(name);
            nodes.add(PluginOrderResolver.node(name, fixed, declaredOrder(plugin), key.after(), key.before()));
        }
        PluginOrderResolver.Result result = PluginOrderResolver.resolve(nodes, false);
        if (!result.isSolved()) {
            LOG.error("Unsatisfiable plugin sortAfter/sortBefore constraints for plugins: {}", result.getCyclePlugins());
            throw new IllegalStateException("Unsatisfiable plugin sortAfter/sortBefore constraints for plugins: " + result.getCyclePlugins());
        }
        deferredAnchors.clear();
        deferredAnchors.putAll(deferred);
        for (ShenyuPlugin plugin : list) {
            String name = plugin.named();
            if (deferred.containsKey(name)) {
                commitDeferredOrder(plugin, dataByName.get(name), result.getEffectiveOrders().get(name));
            }
        }
        Map<String, Integer> ranks = new HashMap<>();
        List<String> ordered = result.getOrderedPlugins();
        for (int i = 0; i < ordered.size(); i++) {
            ranks.put(ordered.get(i), i);
        }
        return ranks;
    }

    private AnchorKey anchorKey(final ShenyuPlugin plugin, final PluginData data) {
        Set<String> after = Objects.nonNull(data) ? data.getSortAfter() : plugin.sortAfter();
        Set<String> before = Objects.nonNull(data) ? data.getSortBefore() : plugin.sortBefore();
        return new AnchorKey(normalizeAnchors(after), normalizeAnchors(before));
    }

    private Set<String> normalizeAnchors(final Set<String> anchors) {
        return Objects.isNull(anchors) ? Collections.emptySet() : anchors;
    }

    private Integer effectiveSort(final ShenyuPlugin plugin, final PluginData data) {
        return Objects.nonNull(data) && Objects.nonNull(data.getSort()) ? data.getSort() : plugin.getOrder();
    }

    private void commitDeferredOrder(final ShenyuPlugin plugin, final PluginData data, final Integer newOrder) {
        if (Objects.isNull(newOrder)) {
            throw new IllegalStateException("Unable to resolve order for anchored plugin: " + plugin.named());
        }
        plugin.setOrder(newOrder);
        if (Objects.isNull(data)) {
            return;
        }
        PluginData updated = PluginData.builder()
                .id(data.getId()).name(data.getName()).config(data.getConfig()).role(data.getRole())
                .enabled(data.getEnabled()).sort(newOrder).pluginJar(data.getPluginJar())
                .namespaceId(data.getNamespaceId()).sortAfter(data.getSortAfter()).sortBefore(data.getSortBefore())
                .build();
        BaseDataCache.getInstance().cachePluginData(updated);
    }

    private List<ShenyuPlugin> sortPlugins(final List<ShenyuPlugin> list) {
        Map<String, Integer> ranks = resolveDeferredOrders(list);
        Map<ShenyuPlugin, Integer> pluginSortMap = new IdentityHashMap<>(list.size());
        for (ShenyuPlugin plugin : list) {
            PluginData pluginData = BaseDataCache.getInstance().obtainPluginData(plugin.named());
            pluginSortMap.put(plugin, Optional.ofNullable(pluginData).map(PluginData::getSort).orElse(plugin.getOrder()));
        }
        if (!ranks.isEmpty()) {
            list.sort(Comparator.comparingInt((ShenyuPlugin plugin) -> ranks.getOrDefault(plugin.named(), Integer.MAX_VALUE))
                    .thenComparingLong(plugin -> pluginSortMap.get(plugin))
                    .thenComparingInt(ShenyuPlugin::getOrder));
        } else {
            list.sort(Comparator.comparingLong((ShenyuPlugin plugin) -> pluginSortMap.get(plugin))
                    .thenComparingInt(ShenyuPlugin::getOrder));
        }
        return orderResponseCache(list);
    }

    private void rememberDeclaredOrder(final ShenyuPlugin plugin) {
        if (Objects.isNull(plugin)) {
            return;
        }
        String name = plugin.named();
        if (Objects.nonNull(name) && !name.isEmpty()) {
            declaredOrders.putIfAbsent(name, plugin.getOrder());
        }
    }

    private int declaredOrder(final ShenyuPlugin plugin) {
        String name = plugin.named();
        if (Objects.nonNull(name)) {
            Integer declared = declaredOrders.get(name);
            if (Objects.nonNull(declared)) {
                return declared;
            }
        }
        return plugin.getOrder();
    }

    private List<ShenyuPlugin> orderResponseCache(final List<ShenyuPlugin> list) {
        int cacheIndex = findCachePluginIndex(list);
        if (cacheIndex < 0) {
            return list;
        }
        int lastSecurityIndex = findLastSecurityPluginIndex(list, cacheIndex);
        if (hasUncrossableBetween(list, cacheIndex, lastSecurityIndex)) {
            return list;
        }
        if (lastSecurityIndex > cacheIndex) {
            // A cache hit must not short-circuit security, including with persisted legacy sort values.
            ShenyuPlugin cache = list.remove(cacheIndex);
            list.add(lastSecurityIndex, cache);
        }
        return list;
    }

    private int findCachePluginIndex(final List<ShenyuPlugin> list) {
        for (int i = 0; i < list.size(); i++) {
            ShenyuPlugin plugin = list.get(i);
            if (Objects.nonNull(plugin) && PluginEnum.CACHE.getName().equals(plugin.named())) {
                return i;
            }
        }
        return -1;
    }

    private int findLastSecurityPluginIndex(final List<ShenyuPlugin> list, final int cacheIndex) {
        int lastSecurityIndex = cacheIndex;
        for (int i = cacheIndex + 1; i < list.size(); i++) {
            String name = list.get(i).named();
            if (ResponseCachePolicy.isUnknownPlugin(name)) {
                cacheBypassWarning.accept(name, "plugin " + name + " runs after cache and is not a recognized plugin");
            }
            if (ResponseCachePolicy.isRecognizedSecurityPlugin(name)) {
                lastSecurityIndex = i;
            }
        }
        return lastSecurityIndex;
    }

    private boolean hasUncrossableBetween(final List<ShenyuPlugin> list, final int cacheIndex, final int lastSecurityIndex) {
        for (int i = cacheIndex + 1; i < lastSecurityIndex; i++) {
            String name = list.get(i).named();
            if (ResponseCachePolicy.isUncrossablePlugin(name)) {
                cacheBypassWarning.accept("cross:" + name, "cache cannot move past plugin " + name
                        + " to run after security plugin " + list.get(lastSecurityIndex).named());
                return true;
            }
        }
        return false;
    }

    private static final class CompositeExecutionLease implements PluginExecutionLease {

        private final List<AutoCloseable> leases;

        private final AtomicBoolean closed = new AtomicBoolean();

        private CompositeExecutionLease(final List<AutoCloseable> leases) {
            this.leases = leases;
        }

        @Override
        public void close() {
            if (!closed.compareAndSet(false, true)) {
                return;
            }
            for (AutoCloseable lease : leases) {
                try {
                    lease.close();
                } catch (Exception ex) {
                    LOG.warn("Failed to release plugin execution lease", ex);
                }
            }
        }
    }

    private record AnchorKey(Set<String> after, Set<String> before) {

        private boolean isEmpty() {
            return after.isEmpty() && before.isEmpty();
        }
    }
}

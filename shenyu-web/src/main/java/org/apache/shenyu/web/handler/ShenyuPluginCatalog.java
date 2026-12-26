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
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.PluginEnum;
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
import java.util.Iterator;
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
        List<ShenyuPlugin> ordered = orderResponseCache(new ArrayList<>(initial));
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
        for (ShenyuPluginClassLoader loader : loaders) {
            leases.add(loader.acquireLease());
        }
        return new CompositeExecutionLease(leases);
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

    /**
     * Sort the enabled plugins, the plugins with an enabled anchor target are inserted next to
     * their targets, the others keep their configured sort order.
     *
     * @param list the enabled plugins
     * @return the sorted plugins
     */
    private List<ShenyuPlugin> sortPlugins(final List<ShenyuPlugin> list) {
        Set<String> enabledNames = list.stream()
                .map(ShenyuPlugin::named)
                .filter(Objects::nonNull)
                .collect(Collectors.toSet());
        List<ShenyuPlugin> sorted = new ArrayList<>(list.size());
        List<ShenyuPlugin> anchored = new ArrayList<>();
        for (ShenyuPlugin plugin : list) {
            if (isAnchored(plugin, enabledNames)) {
                anchored.add(plugin);
            } else {
                sorted.add(plugin);
            }
        }
        sorted.sort(Comparator.comparingLong((ShenyuPlugin plugin) -> {
            PluginData pluginData = BaseDataCache.getInstance().obtainPluginData(plugin.named());
            return Optional.ofNullable(pluginData).map(PluginData::getSort).orElse(plugin.getOrder());
        }).thenComparingInt(ShenyuPlugin::getOrder));
        anchored.sort(Comparator.comparingInt(ShenyuPlugin::getOrder));
        List<ShenyuPlugin> pending = new ArrayList<>(anchored);
        boolean inserted = true;
        // insert the anchored plugins whose targets are already sorted, and repeat for the targets
        // that are anchored themselves
        while (!pending.isEmpty() && inserted) {
            inserted = insertAnchored(sorted, pending, enabledNames);
        }
        // an anchor that cannot be resolved, for example a cycle, falls back to the end of the order
        sorted.addAll(pending);
        List<ShenyuPlugin> ordered = orderResponseCache(sorted);
        verifyAnchors(ordered, enabledNames);
        return ordered;
    }

    private boolean isAnchored(final ShenyuPlugin plugin, final Set<String> enabledNames) {
        return !enabledTargets(plugin.sortAfter(), enabledNames).isEmpty()
                || !enabledTargets(plugin.sortBefore(), enabledNames).isEmpty();
    }

    private boolean insertAnchored(final List<ShenyuPlugin> sorted, final List<ShenyuPlugin> pending,
                                   final Set<String> enabledNames) {
        boolean inserted = false;
        Iterator<ShenyuPlugin> iterator = pending.iterator();
        while (iterator.hasNext()) {
            ShenyuPlugin plugin = iterator.next();
            if (!canInsert(sorted, plugin, enabledNames)) {
                continue;
            }
            insertAnchoredPlugin(sorted, plugin, enabledNames);
            iterator.remove();
            inserted = true;
        }
        return inserted;
    }

    private boolean canInsert(final List<ShenyuPlugin> sorted, final ShenyuPlugin plugin,
                              final Set<String> enabledNames) {
        return allTargetsPresent(sorted, enabledTargets(plugin.sortAfter(), enabledNames))
                && allTargetsPresent(sorted, enabledTargets(plugin.sortBefore(), enabledNames));
    }

    private boolean allTargetsPresent(final List<ShenyuPlugin> sorted, final Set<String> targets) {
        for (String target : targets) {
            if (indexOfPlugin(sorted, target) < 0) {
                return false;
            }
        }
        return true;
    }

    private void insertAnchoredPlugin(final List<ShenyuPlugin> sorted, final ShenyuPlugin plugin,
                                      final Set<String> enabledNames) {
        Set<String> afterTargets = enabledTargets(plugin.sortAfter(), enabledNames);
        Set<String> beforeTargets = enabledTargets(plugin.sortBefore(), enabledNames);
        if (!afterTargets.isEmpty()) {
            insertAfterAnchors(sorted, plugin, afterTargets, beforeTargets);
            return;
        }
        sorted.add(minTargetIndex(sorted, beforeTargets), plugin);
    }

    private void insertAfterAnchors(final List<ShenyuPlugin> sorted, final ShenyuPlugin plugin,
                                    final Set<String> afterTargets, final Set<String> beforeTargets) {
        int insertIndex = maxTargetIndex(sorted, afterTargets) + 1;
        // keep the plugins anchored to the same target in their getOrder() order
        while (insertIndex < sorted.size()) {
            ShenyuPlugin candidate = sorted.get(insertIndex);
            if (beforeTargets.contains(candidate.named())
                    || !hasCommonTarget(afterTargets, candidate.sortAfter())
                    || candidate.getOrder() > plugin.getOrder()) {
                break;
            }
            insertIndex++;
        }
        sorted.add(insertIndex, plugin);
    }

    private boolean hasCommonTarget(final Set<String> targets, final Set<String> candidateTargets) {
        for (String target : anchorTargets(candidateTargets)) {
            if (targets.contains(target)) {
                return true;
            }
        }
        return false;
    }

    private int minTargetIndex(final List<ShenyuPlugin> sorted, final Set<String> targets) {
        for (int i = 0; i < sorted.size(); i++) {
            if (targets.contains(sorted.get(i).named())) {
                return i;
            }
        }
        return sorted.size();
    }

    private int maxTargetIndex(final List<ShenyuPlugin> sorted, final Set<String> targets) {
        for (int i = sorted.size() - 1; i >= 0; i--) {
            if (targets.contains(sorted.get(i).named())) {
                return i;
            }
        }
        return -1;
    }

    private Set<String> anchorTargets(final Set<String> targets) {
        if (CollectionUtils.isEmpty(targets)) {
            return Collections.emptySet();
        }
        return targets.stream()
                .filter(StringUtils::isNotBlank)
                .collect(Collectors.toSet());
    }

    private Set<String> enabledTargets(final Set<String> targets, final Set<String> enabledNames) {
        return anchorTargets(targets).stream()
                .filter(enabledNames::contains)
                .collect(Collectors.toSet());
    }

    /**
     * A plugin that declares both anchors must satisfy all of them, otherwise the sort fails.
     *
     * @param sorted the sorted plugins
     * @param enabledNames the enabled plugin names
     */
    private void verifyAnchors(final List<ShenyuPlugin> sorted, final Set<String> enabledNames) {
        for (ShenyuPlugin plugin : sorted) {
            Set<String> afterTargets = enabledTargets(plugin.sortAfter(), enabledNames);
            Set<String> beforeTargets = enabledTargets(plugin.sortBefore(), enabledNames);
            if (afterTargets.isEmpty() || beforeTargets.isEmpty()) {
                continue;
            }
            int pluginIndex = indexOfPlugin(sorted, plugin.named());
            if (!satisfiesAfter(sorted, pluginIndex, afterTargets)
                    || !satisfiesBefore(sorted, pluginIndex, beforeTargets)) {
                throw new IllegalStateException("Plugin " + plugin.named()
                        + " declares sortAfter=" + afterTargets
                        + " and sortBefore=" + beforeTargets
                        + " but cannot satisfy all constraints");
            }
        }
    }

    private boolean satisfiesAfter(final List<ShenyuPlugin> sorted, final int pluginIndex,
                                   final Set<String> targets) {
        for (String target : targets) {
            int targetIndex = indexOfPlugin(sorted, target);
            if (targetIndex < 0 || pluginIndex <= targetIndex) {
                return false;
            }
        }
        return true;
    }

    private boolean satisfiesBefore(final List<ShenyuPlugin> sorted, final int pluginIndex,
                                    final Set<String> targets) {
        for (String target : targets) {
            int targetIndex = indexOfPlugin(sorted, target);
            if (targetIndex < 0 || pluginIndex >= targetIndex) {
                return false;
            }
        }
        return true;
    }

    private int indexOfPlugin(final List<ShenyuPlugin> plugins, final String pluginName) {
        for (int i = 0; i < plugins.size(); i++) {
            if (pluginName.equals(plugins.get(i).named())) {
                return i;
            }
        }
        return -1;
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
}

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

package org.apache.shenyu.plugin.base.cache;

import com.google.common.util.concurrent.Striped;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.config.ShenyuConfig.RuleMatchCache;
import org.apache.shenyu.common.config.ShenyuConfig.SelectorMatchCache;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.BaseData;
import org.apache.shenyu.common.dto.NamespaceConfigRevision;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.PluginHandlerEventEnum;
import org.apache.shenyu.common.utils.InitialSyncApplication;
import org.apache.shenyu.common.utils.PluginOrderResolver;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.base.lifecycle.SharedResourcePool.LifecycleException;
import org.apache.shenyu.plugin.base.lifecycle.SharedResourcePool.Reason;
import org.apache.shenyu.plugin.base.revision.NamespaceRevisionRegistry;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Mutation;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Outcome;
import org.apache.shenyu.sync.data.api.NamespaceRevisionSubscriber;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.DisposableBean;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.lang.NonNull;

import java.util.AbstractMap;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.locks.Lock;
import java.util.function.BooleanSupplier;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import java.util.stream.StreamSupport;

/**
 * The type Common plugin data subscriber.
 */
public class CommonPluginDataSubscriber implements PluginDataSubscriber, NamespaceRevisionSubscriber, ConfigLifecycleRecorder.Provider, DisposableBean {
    
    private static final Logger LOG = LoggerFactory.getLogger(CommonPluginDataSubscriber.class);

    private static final int PLUGIN_UPDATE_STRIPES = 256;

    private final Striped<Lock> pluginUpdates = Striped.lazyWeakLock(PLUGIN_UPDATE_STRIPES);
    
    private volatile ConfigLifecycleRecorder recorder;

    private NamespaceRevisionRegistry revisions = new NamespaceRevisionRegistry();

    private final Map<String, PluginDataHandler> handlerMap;

    private final Set<String> builtInHandlerNames;

    private ApplicationEventPublisher eventPublisher;
    
    private final SelectorMatchCache selectorMatchConfig;
    
    private final RuleMatchCache ruleMatchCacheConfig;
    
    /**
     * Instantiates a new Common plugin data subscriber.
     *
     * @param pluginDataHandlerList the plugin data handler list
     * @param selectorMatchConfig   shenyu selector cache config
     * @param ruleMatchCacheConfig  shenyu rule cache config
     */
    public CommonPluginDataSubscriber(final List<PluginDataHandler> pluginDataHandlerList,
                                      final SelectorMatchCache selectorMatchConfig,
                                      final RuleMatchCache ruleMatchCacheConfig) {
        this(pluginDataHandlerList, null, selectorMatchConfig, ruleMatchCacheConfig);
    }
    
    /**
     * Instantiates a new Common plugin data subscriber.
     *
     * @param pluginDataHandlerList the plugin data handler list
     * @param eventPublisher        eventPublisher is used to publish sort plugin event
     * @param selectorMatchConfig   selector match cache config
     * @param ruleMatchCacheConfig  rule match cache config
     */
    public CommonPluginDataSubscriber(final List<PluginDataHandler> pluginDataHandlerList,
                                      final ApplicationEventPublisher eventPublisher,
                                      final SelectorMatchCache selectorMatchConfig,
                                      final RuleMatchCache ruleMatchCacheConfig) {
        this(pluginDataHandlerList, eventPublisher, selectorMatchConfig, ruleMatchCacheConfig, ConfigLifecycleRecorder.NONE);
    }

    public CommonPluginDataSubscriber(final List<PluginDataHandler> pluginDataHandlerList,
                                      final ApplicationEventPublisher eventPublisher,
                                      final SelectorMatchCache selectorMatchConfig,
                                      final RuleMatchCache ruleMatchCacheConfig,
                                      final ConfigLifecycleRecorder recorder) {
        this.recorder = ConfigLifecycleRecorder.isolated(recorder);
        this.handlerMap = pluginDataHandlerList.stream().collect(Collectors.toConcurrentMap(PluginDataHandler::pluginNamed, e -> e));
        this.builtInHandlerNames = Set.copyOf(handlerMap.keySet());
        this.eventPublisher = eventPublisher;
        this.selectorMatchConfig = selectorMatchConfig;
        this.ruleMatchCacheConfig = ruleMatchCacheConfig;
    }
    
    /**
     * Attach the same registry used by the gateway request entry.
     * @param revisions registry owned by this gateway application
     */
    public void setNamespaceRevisionRegistry(final NamespaceRevisionRegistry revisions) {
        this.revisions = Objects.requireNonNull(revisions);
    }

    @Override
    public void expectNamespaceRevision(final String namespaceId) {
        if (!builtInHandlerNames.contains(PluginEnum.REWRITE.getName())) {
            throw new IllegalStateException("The Rewrite plugin starter is required for namespace revision assignments");
        }
        revisions.expectNamespaceRevision(namespaceId);
    }

    @Override
    public boolean hasActiveNamespaceRevision() {
        return revisions.hasActiveNamespaceRevision();
    }

    @Override
    public void applyNamespaceRevision(final NamespaceConfigRevision revision) {
        revisions.applyNamespaceRevision(revision);
    }

    /**
     * Add or replace extension handlers without overriding built-in handlers.
     *
     * @param handlers the handlers
     */
    public void putExtendPluginDataHandler(final List<PluginDataHandler> handlers) {
        if (CollectionUtils.isEmpty(handlers)) {
            return;
        }
        for (PluginDataHandler handler : handlers) {
            String pluginNamed = handler.pluginNamed();
            if (!builtInHandlerNames.contains(pluginNamed)) {
                handlerMap.put(pluginNamed, handler);
                LOG.info("shenyu auto add or replace extends plugin data handler name is :{}", pluginNamed);
            }
        }
    }

    /**
     * Remove handlers belonging to unloaded extension plugins.
     *
     * @param pluginNames extension plugin names
     */
    public void removeExtendPluginDataHandlers(final Set<String> pluginNames) {
        for (String pluginName : pluginNames) {
            if (!builtInHandlerNames.contains(pluginName)) {
                handlerMap.remove(pluginName);
            }
        }
    }
    
    /**
     * Remove extension handlers owned by a displaced loader without removing their replacements.
     *
     * @param classLoader owner class loader
     */
    public void removeExtendPluginDataHandlers(final ClassLoader classLoader) {
        handlerMap.entrySet().removeIf(entry -> !builtInHandlerNames.contains(entry.getKey())
                && entry.getValue().getClass().getClassLoader() == classLoader);
    }

    @Override
    public void onSubscribe(final PluginData pluginData) {
        LOG.info("subscribe plugin data for plugin: [id: {}, name: {}, enabled: {}, namespace: {}]",
                pluginData.getId(), pluginData.getName(), pluginData.getEnabled(), pluginData.getNamespaceId());
        subscribeDataHandler(pluginData, DataEventTypeEnum.UPDATE);
    }
    
    @Override
    public void unSubscribe(final PluginData pluginData) {
        LOG.info("unSubscribe plugin data for plugin: [id: {}, name: {}]", pluginData.getId(), pluginData.getName());
        subscribeDataHandler(pluginData, DataEventTypeEnum.DELETE);
    }
    
    @Override
    public void refreshPluginDataNamespace(final String namespaceId) {
        List<PluginData> stale = BaseDataCache.getInstance().getPluginMap().values().stream()
                .filter(data -> namespaceId.equals(data.getNamespaceId()))
                .collect(Collectors.toList());
        stale.forEach(this::unSubscribe);
    }

    @Override
    public void refreshSelectorDataNamespace(final String namespaceId) {
        List<SelectorData> stale = BaseDataCache.getInstance().getSelectorMap().values().stream()
                .flatMap(List::stream)
                .filter(data -> namespaceId.equals(data.getNamespaceId()))
                .collect(Collectors.toList());
        stale.forEach(this::unSelectorSubscribe);
    }

    @Override
    public void refreshRuleDataNamespace(final String namespaceId) {
        List<RuleData> stale = BaseDataCache.getInstance().getRuleMap().values().stream()
                .flatMap(List::stream)
                .filter(data -> namespaceId.equals(data.getNamespaceId()))
                .collect(Collectors.toList());
        stale.forEach(this::unRuleSubscribe);
    }

    @Override
    public void reconcilePluginResources(final String namespaceId, final List<PluginData> plugins) {
        if (!validPluginSnapshot(namespaceId, plugins)) {
            return;
        }
        Set<String> present = plugins.stream().map(PluginData::getName).collect(Collectors.toSet());
        handlerMap.keySet().forEach(name -> {
            if (!present.contains(name)) {
                removePluginResources(namespaceId, name);
            }
        });
    }

    @Override
    public void removePluginResources(final String namespaceId, final String pluginName) {
        if (StringUtils.isNotBlank(namespaceId) && StringUtils.isNotBlank(pluginName)) {
            withPluginUpdate(pluginName, () -> Optional.ofNullable(handlerMap.get(pluginName))
                    .ifPresent(handler -> handler.onPluginSnapshotAbsent(namespaceId)));
        }
    }

    @Override
    public void applyPluginDataSnapshot(final String namespaceId, final List<PluginData> dataList) {
        if (!validPluginSnapshot(namespaceId, dataList)) {
            return;
        }
        Set<String> pluginNames = dataList.stream().map(PluginData::getName).collect(Collectors.toSet());
        Set<String> candidates = new HashSet<>(BaseDataCache.getInstance().getPluginMap().keySet());
        candidates.addAll(handlerMap.keySet());
        candidates.removeAll(pluginNames);
        dataList.forEach(this::onSubscribe);
        candidates.forEach(name -> withPluginUpdate(name, () -> {
            // A handler can still be preparing the first row when the snapshot arrives.
            PluginData current = BaseDataCache.getInstance().obtainPluginData(name);
            if (Objects.nonNull(current) && namespaceId.equals(current.getNamespaceId())) {
                unSubscribe(current);
            }
            Optional.ofNullable(handlerMap.get(name)).ifPresent(handler -> handler.onPluginSnapshotAbsent(namespaceId));
        }));
    }

    private boolean validPluginSnapshot(final String namespaceId, final List<PluginData> plugins) {
        if (StringUtils.isBlank(namespaceId) || Objects.isNull(plugins)) {
            return false;
        }
        return plugins.stream().allMatch(plugin -> belongsToPluginSnapshot(namespaceId, plugin));
    }

    private boolean belongsToPluginSnapshot(final String namespaceId, final PluginData plugin) {
        return Objects.nonNull(plugin) && StringUtils.isNotBlank(plugin.getName()) && Objects.equals(namespaceId, plugin.getNamespaceId());
    }

    private void withPluginUpdate(final String name, final Runnable action) {
        // Keep handler state, base metadata and lifecycle events in one control-plane order.
        Lock lock = pluginUpdates.get(name);
        lock.lock();
        try {
            action.run();
        } finally {
            lock.unlock();
        }
    }

    @Override
    public void applySelectorDataSnapshot(final String namespaceId, final List<SelectorData> dataList) {
        applySelectorSnapshotCore(false, namespaceId, null, dataList);
    }

    @Override
    public void refreshSelectorDataScoped(final List<SelectorData> dataList) {
        if (CollectionUtils.isEmpty(dataList)) {
            refreshSelectorDataAll();
            return;
        }
        final Map<String, List<SelectorData>> dataByNamespace = new LinkedHashMap<>();
        dataList.stream().filter(data -> present(ConfigGroupEnum.SELECTOR, data)).forEach(data -> {
            final String namespaceId = StringUtils.defaultIfBlank(data.getNamespaceId(), Constants.SYS_DEFAULT_NAMESPACE_ID);
            data.setNamespaceId(namespaceId);
            dataByNamespace.computeIfAbsent(namespaceId, key -> new ArrayList<>()).add(data);
        });
        dataByNamespace.forEach((namespaceId, namespaceData) -> applySelectorSnapshotCore(true, namespaceId,
                scopeKeys(namespaceData, SelectorData::getPluginName), namespaceData));
    }

    /**
     * Shared body of {@link #applySelectorDataSnapshot} and {@link #refreshSelectorDataScoped}:
     * an authoritative replace restricted to the given scopes, where a null plugin set
     * keeps every plugin of the given namespaces. Stale rows leave the cache only after
     * their removal callbacks succeeded, and the match cache invalidates last.
     *
     * @param propagateHandlerFailures snapshots isolate a failing handler so remaining rows still converge,
     *                                 while a scoped refresh propagates it so the caller cannot treat the
     *                                 payload as applied (the websocket dedup would skip the retry)
     */
    private void applySelectorSnapshotCore(final boolean propagateHandlerFailures, final String namespaceId,
                                           final Set<String> pluginNames, final List<SelectorData> dataList) {
        final BaseDataCache cache = BaseDataCache.getInstance();
        // A row without a plugin name yields a null grouping key in refreshSelectorData, whose compute on a
        // concurrent map throws and would abort the whole snapshot (and, over a websocket, loop resyncs).
        // The previous per-row subscribe path isolated such a row; skip it up front so valid rows still converge.
        final List<SelectorData> incoming = new ArrayList<>(dataList.size());
        for (SelectorData data : dataList) {
            if (Objects.nonNull(data) && Objects.nonNull(data.getPluginName())) {
                incoming.add(data);
            } else {
                invalid(ConfigGroupEnum.SELECTOR, data);
                LOG.warn("skip malformed selector row without plugin name in snapshot for namespaces {}", namespaceId);
            }
        }
        final Set<String> selectorIds = incoming.stream().map(SelectorData::getId).collect(Collectors.toSet());
        final List<SelectorData> stale = cache.getSelectorMap().values().stream()
                .flatMap(List::stream)
                .filter(data -> namespaceId.equals(data.getNamespaceId())
                        && (Objects.isNull(pluginNames) || pluginNames.contains(data.getPluginName())))
                .filter(data -> !selectorIds.contains(data.getId()))
                .collect(Collectors.toList());
        // Merge and sort once per affected plugin bucket instead of per selector row.
        if (!incoming.isEmpty()) {
            writeBatch(ConfigGroupEnum.SELECTOR, () -> cache.refreshSelectorData(incoming));
        }
        try {
            // Removal callbacks run first so handler state keyed by row id is installed last, and each
            // stale row leaves the cache only after its own removal callback succeeded: a failed cleanup
            // keeps the row cached, so the next apply rediscovers it as stale and retries the handler state.
            final List<SelectorData> cleaned = new ArrayList<>(stale.size());
            for (SelectorData data : stale) {
                if (removeSnapshotSelector(propagateHandlerFailures, data)) {
                    cleaned.add(data);
                }
            }
            if (!cleaned.isEmpty()) {
                writeBatch(ConfigGroupEnum.SELECTOR, () -> recorder.batchRemoved(ConfigGroupEnum.SELECTOR, cache.removeSelectDataBatch(cleaned)));
            }
            incoming.forEach(data -> runCallback(propagateHandlerFailures, data, () -> {
                if (StringUtils.isNotBlank(data.getPluginName())) {
                    invoke(data, data.getPluginName(), false, Mutation.WRITTEN, handler -> handler.handlerSelector(data));
                } else {
                    record(data, false, Mutation.WRITTEN, Outcome.NO_HANDLER);
                }
            }));
        } finally {
            // Invalidate even if a handler aborted, so a retry is not left with match-cache entries
            // mirroring rows the aborted apply already replaced.
            invalidateSelectorMatchCacheByPlugins(collectAffectedPlugins(incoming, stale, SelectorData::getPluginName));
            invalidateDanglingSelectorMatchCache(incoming, stale);
        }
    }

    private boolean removeSnapshotSelector(final boolean propagateHandlerFailures, final SelectorData data) {
        final Runnable removal = () -> removeSelectorHandle(data, Mutation.UNKNOWN);
        if (propagateHandlerFailures || !InitialSyncApplication.isObserving()) {
            return runCallback(propagateHandlerFailures, data, removal);
        }
        // Track just this row so one rejected cleanup does not retain every stale selector.
        final CompletableFuture<Void> completion = InitialSyncApplication.observe(() -> {
            try {
                removal.run();
            } catch (Exception failure) {
                // Wait for work registered before the throw and report the row once at completion.
                InitialSyncApplication.reportFailure(failure);
            }
        });
        if (completion.isDone() && !completion.isCompletedExceptionally()) {
            return true;
        }
        // Keep the row discoverable for retry until both the handler and cache cleanup finish.
        InitialSyncApplication.register(completion.thenRun(() -> finishSelectorRemoval(data)).whenComplete((ignored, failure) -> {
            if (Objects.nonNull(failure)) {
                LOG.error("Snapshot removal failed for selector {} in plugin {}", data.getId(), data.getPluginName(), failure);
            }
        }));
        return false;
    }

    private void finishSelectorRemoval(final SelectorData data) {
        writeBatch(ConfigGroupEnum.SELECTOR, () -> recorder.batchRemoved(ConfigGroupEnum.SELECTOR, BaseDataCache.getInstance().removeSelectDataIfCurrent(data)));
        final String pluginName = data.getPluginName();
        if (StringUtils.isBlank(pluginName)) {
            invalidateDanglingSelectorMatchCache(List.of(), List.of(data));
        } else {
            invalidateSelectorMatchCacheByPlugins(Set.of(pluginName));
        }
    }

    @Override
    public void applyRuleDataSnapshot(final String namespaceId, final List<RuleData> dataList) {
        applyRuleSnapshotCore(false, namespaceId, null, dataList);
    }

    @Override
    public void refreshRuleDataScoped(final List<RuleData> dataList) {
        if (CollectionUtils.isEmpty(dataList)) {
            refreshRuleDataAll();
            return;
        }
        final Map<String, List<RuleData>> dataByNamespace = new LinkedHashMap<>();
        dataList.stream().filter(data -> present(ConfigGroupEnum.RULE, data)).forEach(data -> {
            final String namespaceId = StringUtils.defaultIfBlank(data.getNamespaceId(), Constants.SYS_DEFAULT_NAMESPACE_ID);
            data.setNamespaceId(namespaceId);
            dataByNamespace.computeIfAbsent(namespaceId, key -> new ArrayList<>()).add(data);
        });
        dataByNamespace.forEach((namespaceId, namespaceData) -> applyRuleSnapshotCore(true, namespaceId,
                scopeKeys(namespaceData, RuleData::getPluginName), namespaceData));
    }

    /**
     * Rule counterpart of {@link #applySelectorSnapshotCore} for
     * {@link #applyRuleDataSnapshot} and {@link #refreshRuleDataScoped}.
     *
     * @param propagateHandlerFailures snapshots isolate a failing handler so remaining rows still converge,
     *                                 while a scoped refresh propagates it so the caller cannot treat the
     *                                 payload as applied (the websocket dedup would skip the retry)
     */
    private void applyRuleSnapshotCore(final boolean propagateHandlerFailures, final String namespaceId, final Set<String> pluginNames,
                                       final List<RuleData> dataList) {
        final BaseDataCache cache = BaseDataCache.getInstance();
        // A row without a selector id yields a null grouping key in refreshRuleData, whose compute on a
        // concurrent map throws and would abort the whole snapshot; skip it up front so valid rows still converge.
        final List<RuleData> incoming = new ArrayList<>(dataList.size());
        for (RuleData data : dataList) {
            if (Objects.nonNull(data) && Objects.nonNull(data.getSelectorId())) {
                incoming.add(data);
            } else {
                invalid(ConfigGroupEnum.RULE, data);
                LOG.warn("skip malformed rule row without selector id in snapshot for namespaces {}", namespaceId);
            }
        }
        // Stale detection must reconcile (selectorId, ruleId) memberships: the rule map is keyed
        // by selector, so a rule moved to another selector keeps its old bucket entry unless the
        // pair, not just the id, is matched. SimpleImmutableEntry tolerates null ids.
        final Set<Map.Entry<String, String>> incomingMemberships = incoming.stream()
                .map(data -> new AbstractMap.SimpleImmutableEntry<>(data.getSelectorId(), data.getId()))
                .collect(Collectors.toSet());
        final List<RuleData> stale = cache.getRuleMap().values().stream()
                .flatMap(List::stream)
                .filter(data -> namespaceId.equals(data.getNamespaceId())
                        && (Objects.isNull(pluginNames) || pluginNames.contains(data.getPluginName())))
                .filter(data -> !incomingMemberships.contains(
                        new AbstractMap.SimpleImmutableEntry<>(data.getSelectorId(), data.getId())))
                .collect(Collectors.toList());
        // Merge and sort once per affected selector bucket instead of per rule row.
        if (!incoming.isEmpty()) {
            writeBatch(ConfigGroupEnum.RULE, () -> cache.refreshRuleData(incoming));
        }
        try {
            // A moved rule is stale under its old membership and incoming under the new one, and handlers
            // may key rule state by rule id alone, so removals must run first: running them after would
            // delete the replacement state the incoming callbacks just installed. Each stale row leaves
            // the cache only after its own removal callback succeeded, keeping a failed cleanup retryable.
            final List<RuleData> cleaned = new ArrayList<>(stale.size());
            for (RuleData data : stale) {
                if (removeSnapshotRule(propagateHandlerFailures, data)) {
                    cleaned.add(data);
                }
            }
            if (!cleaned.isEmpty()) {
                writeBatch(ConfigGroupEnum.RULE, () -> recorder.batchRemoved(ConfigGroupEnum.RULE, cache.removeRuleDataBatch(cleaned)));
            }
            incoming.forEach(data -> runCallback(propagateHandlerFailures, data, () -> {
                if (StringUtils.isNotBlank(data.getPluginName())) {
                    invoke(data, data.getPluginName(), false, Mutation.WRITTEN, handler -> handler.handlerRule(data));
                } else {
                    record(data, false, Mutation.WRITTEN, Outcome.NO_HANDLER);
                }
            }));
        } finally {
            // Invalidate even if a handler aborted, so a retry is not left with match-cache entries
            // mirroring rows the aborted apply already replaced.
            invalidateRuleMatchCacheByPlugins(collectAffectedPlugins(incoming, stale, RuleData::getPluginName));
            invalidateDanglingRuleMatchCache(incoming, stale);
        }
    }

    private boolean removeSnapshotRule(final boolean propagateHandlerFailures, final RuleData data) {
        final Runnable removal = () -> removeRuleHandle(data, Mutation.UNKNOWN);
        if (propagateHandlerFailures || !InitialSyncApplication.isObserving()) {
            return runCallback(propagateHandlerFailures, data, removal);
        }
        // Track just this row so one rejected cleanup does not retain every stale rule.
        final CompletableFuture<Void> completion = InitialSyncApplication.observe(() -> {
            try {
                removal.run();
            } catch (Exception failure) {
                // Wait for work registered before the throw and report the row once at completion.
                InitialSyncApplication.reportFailure(failure);
            }
        });
        if (completion.isDone() && !completion.isCompletedExceptionally()) {
            return true;
        }
        // Keep the row discoverable for retry until both the handler and cache cleanup finish.
        InitialSyncApplication.register(completion.thenRun(() -> finishRuleRemoval(data)).whenComplete((ignored, failure) -> {
            if (Objects.nonNull(failure)) {
                LOG.error("Snapshot removal failed for rule {} in selector {}", data.getId(), data.getSelectorId(), failure);
            }
        }));
        return false;
    }

    private void finishRuleRemoval(final RuleData data) {
        writeBatch(ConfigGroupEnum.RULE, () -> recorder.batchRemoved(ConfigGroupEnum.RULE, BaseDataCache.getInstance().removeRuleDataIfCurrent(data)));
        final String pluginName = data.getPluginName();
        if (StringUtils.isBlank(pluginName)) {
            invalidateDanglingRuleMatchCache(List.of(), List.of(data));
        } else {
            invalidateRuleMatchCacheByPlugins(Set.of(pluginName));
        }
    }

    private <T> Set<String> scopeKeys(final List<T> dataList, final Function<T, String> keyOf) {
        return dataList.stream().filter(Objects::nonNull).map(keyOf).collect(Collectors.toSet());
    }

    @Override
    public void preparePluginRefresh(final String namespaceId, final List<PluginData> plugins) {
        reconcilePluginResources(namespaceId, plugins);
        BaseDataCache cache = BaseDataCache.getInstance();
        Map<String, PluginData> incoming = new LinkedHashMap<>();
        boolean complete = Objects.nonNull(plugins) && StringUtils.isNotBlank(namespaceId);
        if (Objects.nonNull(plugins)) {
            for (PluginData row : plugins) {
                if (belongsToPluginSnapshot(namespaceId, row)) {
                    incoming.put(row.getName(), row);
                } else {
                    complete = false;
                }
            }
        }
        List<PluginData> discard = new ArrayList<>();
        for (PluginData old : cache.getPluginMap().values()) {
            PluginData next = incoming.get(old.getName());
            PluginDataHandler handler = handlerMap.get(old.getName());
            if (!outsideResourceNamespace(old, namespaceId) && (Objects.isNull(handler) || !retainPluginRow(handler, old, next, complete))) {
                discard.add(old);
            }
        }
        writeBatch(ConfigGroupEnum.PLUGIN, () -> cache.cleanPluginDataSelf(discard));
        if (!discard.isEmpty()) {
            recorder.cleared(ConfigGroupEnum.PLUGIN);
        }
    }

    private boolean retainPluginRow(final PluginDataHandler handler, final PluginData old, final PluginData next, final boolean complete) {
        if (Objects.isNull(next)) {
            return !complete && handler.retainsPluginDuringRefresh(old);
        }
        return handler.retainsPluginDuringRefresh(next) || handler.retainsPluginDuringRefresh(old);
    }

    private boolean outsideResourceNamespace(final PluginData current, final String incomingNamespace) {
        if (Objects.isNull(current) || StringUtils.isBlank(current.getNamespaceId()) || Objects.equals(current.getNamespaceId(), incomingNamespace)) {
            return false;
        }
        PluginDataHandler handler = handlerMap.get(current.getName());
        return Objects.nonNull(handler) && handler.retainsPluginDuringRefresh(current);
    }

    @Override
    public boolean trySubscribePlugin(final PluginData pluginData) {
        return subscribeDataHandler(pluginData, DataEventTypeEnum.UPDATE);
    }

    @Override
    public void refreshPluginDataAll() {
        writeBatch(ConfigGroupEnum.PLUGIN, () -> BaseDataCache.getInstance().cleanPluginData());
        recorder.cleared(ConfigGroupEnum.PLUGIN);
    }
    
    @Override
    public void refreshPluginDataSelf(final List<PluginData> pluginDataList) {
        LOG.info("start refresh plugin data self");
        if (CollectionUtils.isEmpty(pluginDataList)) {
            return;
        }
        writeBatch(ConfigGroupEnum.PLUGIN, () -> BaseDataCache.getInstance().cleanPluginDataSelf(pluginDataList));
        recorder.cleared(ConfigGroupEnum.PLUGIN);
    }
    
    @Override
    public void onSelectorSubscribe(final SelectorData selectorData) {
        LOG.debug("subscribe select data for selector: [id: {}, pluginName: {}, name: {}]", selectorData.getId(), selectorData.getPluginName(), selectorData.getName());
        subscribeDataHandler(selectorData, DataEventTypeEnum.UPDATE);
    }
    
    @Override
    public void unSelectorSubscribe(final SelectorData selectorData) {
        LOG.debug("unSubscribe select data for selector: [id: {}, pluginName: {}, name: {}]", selectorData.getId(), selectorData.getPluginName(), selectorData.getName());
        subscribeDataHandler(selectorData, DataEventTypeEnum.DELETE);
    }
    
    @Override
    public void refreshSelectorDataAll() {
        LOG.debug("start refresh all selector data");
        writeBatch(ConfigGroupEnum.SELECTOR, () -> BaseDataCache.getInstance().cleanSelectorData());
        recorder.cleared(ConfigGroupEnum.SELECTOR);
        MatchDataCache.getInstance().cleanSelectorData();
    }
    
    @Override
    public void refreshSelectorDataSelf(final List<SelectorData> selectorDataList) {
        if (CollectionUtils.isEmpty(selectorDataList)) {
            return;
        }
        writeBatch(ConfigGroupEnum.SELECTOR, () -> BaseDataCache.getInstance().cleanSelectorDataSelf(selectorDataList));
        recorder.cleared(ConfigGroupEnum.SELECTOR);
    }
    
    @Override
    public void onRuleSubscribe(final RuleData ruleData) {
        LOG.debug("subscribe rule data for rule[id: {}, selectorId: {}, name: {}]", ruleData.getId(), ruleData.getSelectorId(), ruleData.getName());
        subscribeDataHandler(ruleData, DataEventTypeEnum.UPDATE);
    }
    
    @Override
    public void unRuleSubscribe(final RuleData ruleData) {
        LOG.debug("unSubscribe rule data for rule[id: {}, selectorId: {}, name: {}]", ruleData.getId(), ruleData.getSelectorId(), ruleData.getName());
        subscribeDataHandler(ruleData, DataEventTypeEnum.DELETE);
    }
    
    @Override
    public void refreshRuleDataAll() {
        LOG.debug("start refresh all rule data");
        BaseDataCache cache = BaseDataCache.getInstance();
        // Legacy REFRESH clears before replay. Rules absent from the replacement need their handler cleanup too.
        cache.getRuleMap().values().forEach(rules -> rules.forEach(rule -> runGuarded(rule, () -> removeRuleHandle(rule, Mutation.UNKNOWN))));
        writeBatch(ConfigGroupEnum.RULE, cache::cleanRuleData);
        recorder.cleared(ConfigGroupEnum.RULE);
        MatchDataCache.getInstance().cleanRuleDataData();
    }
    
    @Override
    public void refreshRuleDataSelf(final List<RuleData> ruleDataList) {
        if (CollectionUtils.isEmpty(ruleDataList)) {
            return;
        }
        writeBatch(ConfigGroupEnum.RULE, () -> BaseDataCache.getInstance().cleanRuleDataSelf(ruleDataList));
        recorder.cleared(ConfigGroupEnum.RULE);
    }
    
    private <T> boolean subscribeDataHandler(final T classData, final DataEventTypeEnum dataType) {
        try {
            if (dataType == DataEventTypeEnum.UPDATE) {
                Optional.ofNullable(classData)
                        .ifPresent(data -> updateCacheData(classData));
            } else if (dataType == DataEventTypeEnum.DELETE) {
                Optional.ofNullable(classData)
                        .ifPresent(data -> removeCacheData(classData));
            }
        } catch (Exception e) {
            if (InitialSyncApplication.isActive()) {
                throw new IllegalStateException("Initial configuration application failed", e);
            }
            InitialSyncApplication.reportFailure(e);
            LOG.error("subscribe data handler error, dataClass: {}, dataType: {}",
                    Objects.isNull(classData) ? null : classData.getClass().getSimpleName(), dataType, e);
            return !(e instanceof LifecycleException failure)
                    || !Set.of(Reason.CAPACITY, Reason.BUSY, Reason.PREPARATION_FAILED).contains(failure.reason());
        }
        return true;
    }
    
    /**
     * update cache data.
     *
     * @param data data is plugin mate data, data is not null
     * @param <T>  data type, support is [{@link PluginData},{@link SelectorData},{@link RuleData}]
     */
    private <T> void updateCacheData(@NonNull final T data) {
        if (data instanceof PluginData) {
            PluginData pluginData = (PluginData) data;
            withPluginUpdate(pluginData.getName(), () -> {
                final PluginData oldPluginData = previousPlugin(pluginData);
                if (outsideResourceNamespace(oldPluginData, pluginData.getNamespaceId())) {
                    return;
                }
                publishPlugin(pluginData);
                notifyPluginData(oldPluginData, pluginData);
            });
        } else if (data instanceof SelectorData) {
            SelectorData selectorData = (SelectorData) data;
            writeRow(selectorData, () -> BaseDataCache.getInstance().cacheSelectData(selectorData));
            handleSelectorData(selectorData);
        } else if (data instanceof RuleData) {
            RuleData ruleData = (RuleData) data;
            writeRow(ruleData, () -> BaseDataCache.getInstance().cacheRuleData(ruleData));
            handleRuleData(ruleData);
        }
    }

    /**
     * judge need update plugin order.
     *
     * @param oldPluginData old pluginData
     * @param pluginData    current pluginData
     */
    private void sortPluginIfOrderChange(final PluginData oldPluginData, final PluginData pluginData) {
        if (Objects.isNull(eventPublisher) || Objects.isNull(pluginData.getSort())) {
            return;
        }
        boolean anchorsChanged = !Objects.equals(sortAfter(oldPluginData), sortAfter(pluginData))
                || !Objects.equals(sortBefore(oldPluginData), sortBefore(pluginData));
        if (pluginData.getSort() == PluginOrderResolver.DEFERRED_ORDER) {
            if (anchorsChanged) {
                eventPublisher.publishEvent(new PluginHandlerEvent(PluginHandlerEventEnum.SORTED, pluginData));
            }
            return;
        }
        if (Objects.isNull(oldPluginData) || Objects.isNull(oldPluginData.getSort())
                || !Objects.equals(oldPluginData.getSort(), pluginData.getSort()) || anchorsChanged) {
            eventPublisher.publishEvent(new PluginHandlerEvent(PluginHandlerEventEnum.SORTED, pluginData));
        }
    }

    private Set<String> sortAfter(final PluginData pluginData) {
        return Objects.isNull(pluginData) || Objects.isNull(pluginData.getSortAfter())
                ? Collections.emptySet() : pluginData.getSortAfter();
    }

    private Set<String> sortBefore(final PluginData pluginData) {
        return Objects.isNull(pluginData) || Objects.isNull(pluginData.getSortBefore())
                ? Collections.emptySet() : pluginData.getSortBefore();
    }

    /**
     * remove cache data.
     *
     * @param data data is plugin mate data, data is not null
     * @param <T>  data type, support is [{@link PluginData},{@link SelectorData},{@link RuleData}]
     */
    private <T> void removeCacheData(@NonNull final T data) {
        if (data instanceof PluginData) {
            PluginData pluginData = (PluginData) data;
            withPluginUpdate(pluginData.getName(), () -> {
                if (outsideResourceNamespace(BaseDataCache.getInstance().obtainPluginData(pluginData.getName()), pluginData.getNamespaceId())) {
                    return;
                }
                Mutation mutation = remove(pluginData, () -> BaseDataCache.getInstance().removePluginIfPresent(pluginData));
                invoke(pluginData, pluginData.getName(), true, mutation, handler -> handler.removePlugin(pluginData));
                eventPublisher.publishEvent(new PluginHandlerEvent(PluginHandlerEventEnum.DELETE, pluginData));
            });
        } else if (data instanceof SelectorData) {
            SelectorData selectorData = (SelectorData) data;
            Mutation mutation = remove(selectorData, () -> BaseDataCache.getInstance().removeSelectorIfPresent(selectorData));
            removeSelectorHandle(selectorData, mutation);
            // remove match cache
            if (selectorMatchConfig.getCache().getEnabled()) {
                MatchDataCache.getInstance().removeSelectorData(selectorData.getPluginName(), selectorData.getId());
                MatchDataCache.getInstance().removeEmptySelectorData(selectorData.getPluginName());
            }
            if (ruleMatchCacheConfig.getCache().getEnabled()) {
                MatchDataCache.getInstance().removeRuleDataBySelector(selectorData.getPluginName(), selectorData.getId());
                MatchDataCache.getInstance().removeEmptyRuleData(selectorData.getPluginName());
            }
        } else if (data instanceof RuleData) {
            RuleData ruleData = (RuleData) data;
            Mutation mutation = remove(ruleData, () -> BaseDataCache.getInstance().removeRuleIfPresent(ruleData));
            try {
                removeRuleHandle(ruleData, mutation);
            } finally {
                invalidateRuleMatchCache(ruleData);
            }
        }
    }

    private void notifyPluginData(final PluginData oldPluginData, final PluginData pluginData) {
        // update enabled plugins
        PluginHandlerEventEnum state = Boolean.TRUE.equals(pluginData.getEnabled())
                ? PluginHandlerEventEnum.ENABLED : PluginHandlerEventEnum.DISABLED;
        eventPublisher.publishEvent(new PluginHandlerEvent(state, pluginData));
        // sorted plugin
        sortPluginIfOrderChange(oldPluginData, pluginData);

        final String pluginName = pluginData.getName();
        // if update plugin, remove selector and rule match cache
        if (selectorMatchConfig.getCache().getEnabled()) {
            MatchDataCache.getInstance().removeSelectorData(pluginName);
        }
        if (ruleMatchCacheConfig.getCache().getEnabled()) {
            MatchDataCache.getInstance().removeRuleData(pluginName);
        }
    }

    private void handleSelectorData(final SelectorData selectorData) {
        invoke(selectorData, selectorData.getPluginName(), false, Mutation.WRITTEN, handler -> handler.handlerSelector(selectorData));
        invalidateSelectorMatchCache(selectorData);
    }

    private void invalidateSelectorMatchCache(final SelectorData selectorData) {
        // remove match cache
        if (selectorMatchConfig.getCache().getEnabled()) {
            MatchDataCache.getInstance().removeSelectorData(selectorData.getPluginName(), selectorData.getId());
            MatchDataCache.getInstance().removeEmptySelectorData(selectorData.getPluginName());
        }
        if (ruleMatchCacheConfig.getCache().getEnabled()) {
            MatchDataCache.getInstance().removeRuleDataBySelector(selectorData.getPluginName(), selectorData.getId());
            MatchDataCache.getInstance().removeEmptyRuleData(selectorData.getPluginName());
        }
    }

    private void removeSelectorHandle(final SelectorData selector, final Mutation mutation) {
        // the concurrent handler map rejects null keys, and a dangling selector carries no plugin name
        if (StringUtils.isNotBlank(selector.getPluginName())) {
            invoke(selector, selector.getPluginName(), true, mutation, handler -> handler.removeSelector(selector));
        } else {
            record(selector, true, mutation, Outcome.NO_HANDLER);
        }
    }

    private void removeRuleHandle(final RuleData rule, final Mutation mutation) {
        if (StringUtils.isNotBlank(rule.getPluginName())) {
            invoke(rule, rule.getPluginName(), true, mutation, handler -> handler.removeRule(rule));
        } else {
            record(rule, true, mutation, Outcome.NO_HANDLER);
        }
    }

    private void handleRuleData(final RuleData ruleData) {
        try {
            invoke(ruleData, ruleData.getPluginName(), false, Mutation.WRITTEN, handler -> handler.handlerRule(ruleData));
        } finally {
            invalidateRuleMatchCache(ruleData);
        }
    }

    private void invalidateRuleMatchCache(final RuleData ruleData) {
        if (ruleMatchCacheConfig.getCache().getEnabled()) {
            MatchDataCache.getInstance().removeRuleData(ruleData.getPluginName(), ruleData.getId());
            MatchDataCache.getInstance().removeEmptyRuleData(ruleData.getPluginName());
        }
    }

    /**
     * Run a per-row callback for an authoritative apply: unguarded when the caller must see the
     * failure, otherwise guarded as described in {@link #runGuarded}.
     *
     * @return whether the callback completed without failure
     */
    private <T> boolean runCallback(final boolean propagateHandlerFailures, final T data, final Runnable action) {
        if (propagateHandlerFailures) {
            action.run();
            return true;
        }
        return runGuarded(data, action);
    }

    /**
     * Run a per-row callback for a snapshot apply, preserving the exception semantics of
     * {@link #subscribeDataHandler}: during initial sync failures abort the snapshot, otherwise
     * they are logged so subsequent rows still converge.
     *
     * @return whether the callback completed without failure
     */
    private <T> boolean runGuarded(final T data, final Runnable action) {
        try {
            action.run();
            return true;
        } catch (Exception e) {
            if (InitialSyncApplication.isActive()) {
                throw new IllegalStateException("Initial configuration application failed", e);
            }
            InitialSyncApplication.reportFailure(e);
            if (data instanceof RuleData rule) {
                LOG.error("Snapshot handler failed for rule {} in selector {}", rule.getId(), rule.getSelectorId(), e);
            } else if (data instanceof SelectorData selector) {
                LOG.error("Snapshot handler failed for selector {} in plugin {}", selector.getId(), selector.getPluginName(), e);
            } else {
                LOG.error("Snapshot handler failed for {}", data.getClass().getSimpleName(), e);
            }
            return false;
        }
    }

    private <T> Set<String> collectAffectedPlugins(final List<T> incoming, final List<T> stale,
                                                   final Function<T, String> pluginNameOf) {
        final Set<String> plugins = new HashSet<>();
        incoming.forEach(data -> {
            if (Objects.isNull(data)) {
                return;
            }
            final String name = pluginNameOf.apply(data);
            if (StringUtils.isNotBlank(name)) {
                plugins.add(name);
            }
        });
        stale.forEach(data -> {
            if (Objects.isNull(data)) {
                return;
            }
            final String name = pluginNameOf.apply(data);
            if (StringUtils.isNotBlank(name)) {
                plugins.add(name);
            }
        });
        return plugins;
    }

    /**
     * Mirror master's id-based cross-bucket sweep for dangling selectors that carry no plugin name:
     * {@link #collectAffectedPlugins} drops blank names, so without this a deleted dangling selector would
     * leave its cached matches (which may live under any plugin bucket) behind. Delegates to the blank-name
     * branch of {@link MatchDataCache#removeSelectorData(String, String)} and
     * {@link MatchDataCache#removeRuleDataBySelector(String, String)}.
     */
    private void invalidateDanglingSelectorMatchCache(final List<SelectorData> incoming, final List<SelectorData> stale) {
        if (!selectorMatchConfig.getCache().getEnabled() && !ruleMatchCacheConfig.getCache().getEnabled()) {
            return;
        }
        final MatchDataCache matchDataCache = MatchDataCache.getInstance();
        Stream.concat(incoming.stream(), stale.stream())
                .filter(Objects::nonNull)
                .filter(data -> StringUtils.isBlank(data.getPluginName()))
                .map(SelectorData::getId)
                .filter(Objects::nonNull)
                .forEach(id -> {
                    if (selectorMatchConfig.getCache().getEnabled()) {
                        matchDataCache.removeSelectorData(null, id);
                    }
                    if (ruleMatchCacheConfig.getCache().getEnabled()) {
                        matchDataCache.removeRuleDataBySelector(null, id);
                    }
                });
    }

    /**
     * Rule counterpart of {@link #invalidateDanglingSelectorMatchCache}: a stale rule keyed by selectorId can
     * carry a blank plugin name, so its cached matches are swept across every bucket by rule id via the
     * blank-name branch of {@link MatchDataCache#removeRuleData(String, String)}.
     */
    private void invalidateDanglingRuleMatchCache(final List<RuleData> incoming, final List<RuleData> stale) {
        if (!ruleMatchCacheConfig.getCache().getEnabled()) {
            return;
        }
        final MatchDataCache matchDataCache = MatchDataCache.getInstance();
        Stream.concat(incoming.stream(), stale.stream())
                .filter(Objects::nonNull)
                .filter(data -> StringUtils.isBlank(data.getPluginName()))
                .map(RuleData::getId)
                .filter(Objects::nonNull)
                .forEach(id -> matchDataCache.removeRuleData(null, id));
    }

    private void invalidateSelectorMatchCacheByPlugins(final Set<String> pluginNames) {
        if (pluginNames.isEmpty()) {
            return;
        }
        final MatchDataCache matchDataCache = MatchDataCache.getInstance();
        for (String pluginName : pluginNames) {
            if (selectorMatchConfig.getCache().getEnabled()) {
                matchDataCache.removeSelectorData(pluginName);
            }
            if (ruleMatchCacheConfig.getCache().getEnabled()) {
                // selector membership changed, so any cached rule match under this plugin may be stale
                matchDataCache.removeRuleData(pluginName);
            }
        }
    }

    private void invalidateRuleMatchCacheByPlugins(final Set<String> pluginNames) {
        if (pluginNames.isEmpty() || !ruleMatchCacheConfig.getCache().getEnabled()) {
            return;
        }
        final MatchDataCache matchDataCache = MatchDataCache.getInstance();
        pluginNames.forEach(matchDataCache::removeRuleData);
    }

    @Override
    public void onPluginRefresh(final List<PluginData> dataList) {
        if (CollectionUtils.isEmpty(dataList)) {
            return;
        }
        List<String> names = dataList.stream().map(PluginData::getName).collect(Collectors.toList());
        // bulkGet orders distinct stripes consistently even when two batches list the plugins in reverse.
        List<Lock> locks = StreamSupport.stream(pluginUpdates.bulkGet(names).spliterator(), false).distinct().collect(Collectors.toList());
        locks.forEach(Lock::lock);
        try {
            refreshPluginRows(dataList);
        } finally {
            for (int index = locks.size() - 1; index >= 0; index--) {
                locks.get(index).unlock();
            }
        }
    }

    private void refreshPluginRows(final List<PluginData> dataList) {
        BaseDataCache cache = BaseDataCache.getInstance();
        List<PluginData> accepted = new ArrayList<>(dataList.size());
        Map<String, PluginData> prepared = new LinkedHashMap<>();
        for (PluginData data : dataList) {
            String name = data.getName();
            PluginData current = prepared.getOrDefault(name, cache.obtainPluginData(name));
            if (!outsideResourceNamespace(current, data.getNamespaceId())) {
                invoke(data, name, false, Mutation.UNKNOWN, handler -> handler.handlerPlugin(data));
                prepared.put(name, data);
                accepted.add(data);
            }
        }
        writeBatch(ConfigGroupEnum.PLUGIN, () -> cache.refreshPluginData(accepted));
        // Legacy refresh removed the old entries before subscription, so it always notified sorting.
        accepted.forEach(data -> notifyPluginData(null, data));
    }

    @Override
    public void onSelectorRefresh(final List<SelectorData> dataList) {
        if (CollectionUtils.isEmpty(dataList)) {
            return;
        }
        writeBatch(ConfigGroupEnum.SELECTOR, () -> BaseDataCache.getInstance().refreshSelectorData(dataList));
        dataList.forEach(this::handleSelectorData);
    }

    @Override
    public void onRuleRefresh(final List<RuleData> dataList) {
        if (CollectionUtils.isEmpty(dataList)) {
            return;
        }
        writeBatch(ConfigGroupEnum.RULE, () -> BaseDataCache.getInstance().refreshRuleData(dataList));
        dataList.forEach(this::handleRuleData);
    }

    @Override
    public ConfigLifecycleRecorder recorder() {
        return recorder;
    }

    @Override
    public void destroy() {
        // The shared HTTP refreshers may outlive this application context.
        recorder = ConfigLifecycleRecorder.NONE;
    }

    private boolean present(final ConfigGroupEnum kind, final BaseData data) {
        if (Objects.isNull(data)) {
            recorder.invalid(kind);
            return false;
        }
        return true;
    }

    private void invalid(final ConfigGroupEnum kind, final BaseData data) {
        if (present(kind, data)) {
            record(data, false, Mutation.UNKNOWN, Outcome.INVALID);
        }
    }

    private PluginData previousPlugin(final PluginData data) {
        try {
            return BaseDataCache.getInstance().obtainPluginData(data.getName());
        } catch (RuntimeException error) {
            record(data, false, Mutation.UNKNOWN, Outcome.CACHE_ERROR);
            throw error;
        }
    }

    private void publishPlugin(final PluginData data) {
        Outcome outcome = callHandler(data, data.getName(), false, Mutation.UNKNOWN, handler -> handler.handlerPlugin(data));
        writeRow(data, () -> BaseDataCache.getInstance().cachePluginData(data));
        record(data, false, Mutation.WRITTEN, outcome);
    }

    private void writeBatch(final ConfigGroupEnum kind, final Runnable action) {
        try {
            mutate(action);
        } catch (RuntimeException error) {
            recorder.batchCacheFailed(kind);
            throw error;
        }
    }

    private void writeRow(final BaseData data, final Runnable action) {
        try {
            mutate(action);
        } catch (RuntimeException error) {
            record(data, false, Mutation.UNKNOWN, Outcome.CACHE_ERROR);
            throw error;
        }
    }

    private Mutation remove(final BaseData data, final BooleanSupplier action) {
        ConfigLifecycleRecorder observer = recorder;
        observer.writing(true);
        try {
            return action.getAsBoolean() ? Mutation.REMOVED : Mutation.UNCHANGED;
        } catch (RuntimeException error) {
            record(data, true, Mutation.UNKNOWN, Outcome.CACHE_ERROR);
            throw error;
        } finally {
            observer.writing(false);
        }
    }

    private void mutate(final Runnable action) {
        ConfigLifecycleRecorder observer = recorder;
        observer.writing(true);
        try {
            action.run();
        } finally {
            observer.writing(false);
        }
    }

    private void invoke(final BaseData data, final String plugin, final boolean delete, final Mutation mutation,
                        final Consumer<PluginDataHandler> callback) {
        record(data, delete, mutation, callHandler(data, plugin, delete, mutation, callback));
    }

    private Outcome callHandler(final BaseData data, final String plugin, final boolean delete, final Mutation mutation,
                                final Consumer<PluginDataHandler> callback) {
        try {
            PluginDataHandler handler = handlerMap.get(plugin);
            if (Objects.isNull(handler)) {
                return Outcome.NO_HANDLER;
            }
            callback.accept(handler);
        } catch (RuntimeException error) {
            record(data, delete, mutation, Objects.isNull(plugin) ? Outcome.INVALID : Outcome.FAILED);
            throw error;
        }
        return Outcome.RETURNED;
    }

    private void record(final BaseData data, final boolean delete, final Mutation mutation, final Outcome outcome) {
        if (Objects.nonNull(data)) {
            recorder.row(data, delete, mutation, outcome);
        }
    }
}

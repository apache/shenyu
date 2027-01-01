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

import com.google.common.collect.Maps;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.DtoSnapshots;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;

import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.Function;
import java.util.function.Predicate;
import java.util.stream.Collectors;

/**
 * The type Base data cache.
 */
public final class BaseDataCache {

    private static final BaseDataCache INSTANCE = new BaseDataCache(false);

    private static final BaseDataCache PUBLISHED = new BaseDataCache(true);

    private static final ReadOnly READ_ONLY = new ReadOnly();

    /**
     * The configuration generation, used to isolate the derived match results.
     *
     * <p>A match result is computed against a configuration that existed at a particular
     * moment. The match cache stores that result under a key built from the request
     * path alone, so without the generation a result computed against a configuration
     * that has since been replaced stays reachable for the whole TTL of the cache
     * entry, and a client can be served a rule that no longer exists.</p>
     *
     * <p>The counter is atomic, because the configuration writes are not serialized
     * against each other. A read-modify-write on a plain counter can lose an
     * increment, and a lost increment means two different configuration states share
     * one generation, which breaks the isolation this counter exists for.</p>
     */
    private static final AtomicLong VERSION = new AtomicLong();

    private final boolean published;

    /**
     * pluginName -> PluginData.
     */
    private volatile ConcurrentMap<String, PluginData> pluginMap = Maps.newConcurrentMap();

    /**
     * pluginName -> SelectorData.
     */
    private volatile SelectorCacheState selectorState = SelectorCacheState.empty();

    /**
     * selectorId -> RuleData.
     */
    private volatile ConcurrentMap<String, List<RuleData>> ruleMap = Maps.newConcurrentMap();

    private volatile Map<String, PluginData> pluginView = Collections.unmodifiableMap(pluginMap);

    private volatile Map<String, List<SelectorData>> selectorView = Collections.unmodifiableMap(selectorState.getSelectors());

    private volatile Map<String, List<RuleData>> ruleView = Collections.unmodifiableMap(ruleMap);

    private BaseDataCache(final boolean published) {
        this.published = published;
    }

    /**
     * Explicit publication-only read contract. Legacy map writes do not reach this view.
     * @return shared read-only access, without copying on reads
     */
    public ReadOnly readOnly() {
        return READ_ONLY;
    }
    
    /**
     * Gets instance.
     *
     * @return the instance
     */
    public static BaseDataCache getInstance() {
        return INSTANCE;
    }

    /**
     * Obtain the current configuration generation.
     *
     * @return the configuration generation
     */
    public long getVersion() {
        return VERSION.get();
    }

    private void bumpVersion() {
        // Legacy matches use generation keys. Published matches instead retire their
        // holder after configuration writes, keeping retired in-flight stores unreachable.
        if (published) {
            MatchDataCache.invalidatePublished();
        } else {
            VERSION.incrementAndGet();
        }
    }
    
    /**
     * Cache plugin data.
     *
     * @param pluginData the plugin data
     */
    public synchronized void cachePluginData(final PluginData pluginData) {
        if (!published && isStandard(pluginData, PluginData.class)) {
            PUBLISHED.cachePluginData(pluginData);
        }
        Optional.ofNullable(pluginData).ifPresent(data -> pluginMap.put(data.getName(), published ? DtoSnapshots.freeze(data) : data));
        if (!published && Objects.nonNull(pluginData) && !isStandard(pluginData, PluginData.class)) {
            PUBLISHED.removePluginData(pluginData);
        }
        bumpVersion();
    }

    /**
     * Remove plugin data.
     *
     * @param pluginData the plugin data
     */
    public synchronized void removePluginData(final PluginData pluginData) {
        removePluginIfPresent(pluginData);
    }

    synchronized boolean removePluginIfPresent(final PluginData data) {
        // The generation moves here, and not only in the public wrapper, because a caller
        // outside this class removes a plugin through this helper directly.
        if (!published) {
            bumpVersion();
        }
        final boolean removed = Objects.nonNull(data) && Objects.nonNull(pluginMap.remove(data.getName()));
        if (published) {
            bumpVersion();
        } else if (Objects.nonNull(data)) {
            PUBLISHED.removePluginData(data);
        }
        return removed;
    }
    
    /**
     * Remove plugin data by plugin name.
     *
     * @param pluginName the plugin name
     */
    public synchronized void removePluginDataByPluginName(final String pluginName) {
        pluginMap.remove(pluginName);
        bumpVersion();
        if (!published) {
            PUBLISHED.removePluginDataByPluginName(pluginName);
        }
    }
    
    /**
     * Clean plugin data.
     */
    public synchronized void cleanPluginData() {
        pluginMap.clear();
        bumpVersion();
        if (!published) {
            PUBLISHED.cleanPluginData();
        }
    }
    
    /**
     * Clean plugin data self.
     *
     * @param pluginDataList the plugin data list
     */
    public synchronized void cleanPluginDataSelf(final List<PluginData> pluginDataList) {
        pluginDataList.forEach(this::removePluginData);
    }
    
    /**
     * Obtain plugin data plugin data.
     *
     * @param pluginName the plugin name
     * @return the plugin data
     */
    public PluginData obtainPluginData(final String pluginName) {
        return pluginMap.get(pluginName);
    }
    
    /**
     * Cache select data.
     *
     * @param selectorData the selector data
     */
    public synchronized void cacheSelectData(final SelectorData selectorData) {
        if (!published && isStandard(selectorData, SelectorData.class)) {
            PUBLISHED.cacheSelectData(selectorData);
        }
        Optional.ofNullable(selectorData).ifPresent(data -> selectorAccept(published ? DtoSnapshots.freeze(data) : data));
        if (!published && Objects.nonNull(selectorData) && !isStandard(selectorData, SelectorData.class)) {
            PUBLISHED.removeSelectData(selectorData);
        }
        bumpVersion();
    }
    
    /**
     * Remove select data.
     *
     * @param selectorData the selector data
     */
    public synchronized void removeSelectData(final SelectorData selectorData) {
        removeSelectorIfPresent(selectorData);
    }

    synchronized boolean removeSelectorIfPresent(final SelectorData data) {
        if (Objects.isNull(data)) {
            return false;
        }
        final Set<String> ids = Collections.singleton(data.getId());
        final boolean removed = StringUtils.isBlank(data.getPluginName()) ? removeDanglingSelectors(ids) > 0
                : removeSelectDataByIds(data.getPluginName(), ids) > 0;
        if (!published) {
            PUBLISHED.removeSelectData(data);
        }
        return removed;
    }

    private int removeDanglingSelectors(final Set<String> ids) {
        // A dangling selector may be present in any plugin bucket.
        int removed = 0;
        for (String pluginName : selectorState.getSelectors().keySet()) {
            removed += removeSelectDataByIds(pluginName, ids);
        }
        return removed;
    }

    /**
     * Remove select data by plugin name.
     *
     * @param pluginName the plugin name
     */
    public synchronized void removeSelectDataByPluginName(final String pluginName) {
        final SelectorCacheState current = selectorState;
        final List<SelectorData> removed = current.getSelectors().remove(pluginName);
        publishSelectorState(current.withSnapshot(pluginName, null));
        // The child rules of the removed selectors go with them, for the same reason
        // the single-selector path removes them.
        if (Objects.nonNull(removed)) {
            removed.forEach(selector -> ruleMap.remove(selector.getId()));
        }
        bumpVersion();
        if (!published) {
            PUBLISHED.removeSelectDataByPluginName(pluginName);
        }
    }

    /**
     * Clean selector data.
     */
    public synchronized void cleanSelectorData() {
        selectorState.getSelectors().clear();
        publishSelectorState(SelectorCacheState.of(selectorState.getSelectors(), Map.of()));
        // The rules go with the selectors they belong to. A selector that is added
        // again later with the same id would otherwise match the rules of the
        // selector it replaced, because the rules are read from the rule map and
        // not from the match cache.
        ruleMap.clear();
        bumpVersion();
        if (!published) {
            PUBLISHED.cleanSelectorData();
        }
    }
    
    /**
     * Clean selector data self.
     *
     * @param selectorDataList the selector data list
     */
    public synchronized void cleanSelectorDataSelf(final List<SelectorData> selectorDataList) {
        selectorDataList.forEach(this::removeSelectData);
    }

    /**
     * Remove a batch of selectors with a single merge per affected plugin bucket.
     * Selectors without a plugin name are matched against every bucket, mirroring
     * {@link #removeSelectData(SelectorData)}.
     *
     * @param selectorDataList the selectors to remove
     * @return the number of cached rows actually removed
     */
    synchronized int removeSelectDataBatch(final List<SelectorData> selectorDataList) {
        // The generation moves even when the batch carries no usable row, because the
        // caller asked for a removal. A match cache entry is indexed by the request
        // path and not by the selector id, so an entry that holds a selector which is
        // already gone from the selector cache is still reachable until the generation
        // moves.
        if (!published) {
            bumpVersion();
        }
        if (selectorDataList.isEmpty()) {
            return 0;
        }
        final Map<String, Set<String>> idsByPlugin = new HashMap<>();
        final Set<String> danglingIds = new HashSet<>();
        groupSelectorRemovals(selectorDataList, idsByPlugin, danglingIds);
        int removed = danglingIds.isEmpty() ? 0 : removeDanglingSelectors(danglingIds);
        for (Map.Entry<String, Set<String>> entry : idsByPlugin.entrySet()) {
            removed += removeSelectDataByIds(entry.getKey(), entry.getValue());
        }
        if (published) {
            bumpVersion();
        } else {
            PUBLISHED.removeSelectDataBatch(selectorDataList);
        }
        return removed;
    }

    private static void groupSelectorRemovals(final List<SelectorData> selectorDataList,
                                              final Map<String, Set<String>> idsByPlugin, final Set<String> danglingIds) {
        for (SelectorData data : selectorDataList) {
            if (Objects.isNull(data) || Objects.isNull(data.getId())) {
                continue;
            }
            if (StringUtils.isBlank(data.getPluginName())) {
                danglingIds.add(data.getId());
            } else {
                idsByPlugin.computeIfAbsent(data.getPluginName(), key -> new HashSet<>()).add(data.getId());
            }
        }
    }

    private int removeSelectDataByIds(final String pluginName, final Set<String> selectorIds) {
        final SelectorCacheState current = selectorState;
        final List<SelectorData> existing = current.getSelectors().get(pluginName);
        final List<SelectorData> remaining = Objects.isNull(existing)
                ? null
                : existing.stream()
                        .filter(selector -> !selectorIds.contains(selector.getId()))
                        .collect(Collectors.toList());
        final List<SelectorData> publishedList = Objects.isNull(remaining) || remaining.isEmpty() ? null : List.copyOf(remaining);
        // The snapshot is built before the shared list is touched, so a failure here
        // cannot leave a changed list paired with a snapshot of the old one.
        final SelectorSnapshot snapshot = Objects.isNull(publishedList) ? null : SelectorSnapshot.of(publishedList, published);
        current.getSelectors().compute(pluginName, (key, value) -> publishedList);
        publishSelectorState(current.withSnapshot(pluginName, snapshot));
        // The child rules of a removed selector go with it. A rule left behind would
        // still be matched for the selector id, even though the selector itself no
        // longer exists, so the removal would not have taken effect. The rules are
        // read from the rule map and not from the match cache, so the cascade has to
        // happen here.
        selectorIds.stream().filter(Objects::nonNull).forEach(ruleMap::remove);
        bumpVersion();
        return Objects.isNull(existing) ? 0 : existing.size() - remaining.size();
    }

    /**
     * Obtain selector data list list.
     *
     * @param pluginName the plugin name
     * @return the immutable snapshot, or {@code null} if no selector data exists
     */
    public List<SelectorData> obtainSelectorData(final String pluginName) {
        return selectorState.getSelectors().get(pluginName);
    }

    /**
     * Obtain the selector snapshot of a plugin, carrying its selector list and the
     * index built from it.
     *
     * @param pluginName the plugin name
     * @return the snapshot, or {@code null} when no selector data exists
     */
    public SelectorSnapshot obtainSelectorSnapshot(final String pluginName) {
        return selectorState.getSnapshot(pluginName);
    }
    
    /**
     * Cache rule data.
     *
     * @param ruleData the rule data
     */
    public synchronized void cacheRuleData(final RuleData ruleData) {
        if (!published && isStandard(ruleData, RuleData.class)) {
            PUBLISHED.cacheRuleData(ruleData);
        }
        Optional.ofNullable(ruleData).ifPresent(data -> ruleAccept(published ? DtoSnapshots.freeze(data) : data));
        if (!published && Objects.nonNull(ruleData) && !isStandard(ruleData, RuleData.class)) {
            PUBLISHED.removeRuleData(ruleData);
        }
        bumpVersion();
    }
    
    /**
     * Remove rule data.
     *
     * @param ruleData the rule data
     */
    public synchronized void removeRuleData(final RuleData ruleData) {
        removeRuleIfPresent(ruleData);
    }

    synchronized boolean removeRuleIfPresent(final RuleData data) {
        if (Objects.isNull(data)) {
            return false;
        }
        // A rule without a selector id may be present in any selector bucket, because
        // the rule id is what identifies it and the selector id is what it was cached
        // under. The removal therefore sweeps every bucket, the same way the removal
        // of a selector without a plugin name does.
        final boolean removed = StringUtils.isBlank(data.getSelectorId())
                ? removeDanglingRules(data.getId()) > 0
                : removeRules(data.getSelectorId(), row -> Objects.equals(row.getId(), data.getId())) > 0;
        if (!published) {
            PUBLISHED.removeRuleData(data);
        }
        return removed;
    }

    private int removeDanglingRules(final String ruleId) {
        int removed = 0;
        for (String selectorId : ruleMap.keySet()) {
            removed += removeRules(selectorId, row -> Objects.equals(row.getId(), ruleId));
        }
        return removed;
    }

    /**
     * A deferred removal owns only the original row, even if a replacement has the same id.
     *
     * @param removed the row whose cleanup completed
     * @return the number of original rows actually removed
     */
    synchronized int removeRuleDataIfCurrent(final RuleData removed) {
        final int count = removeRules(removed.getSelectorId(), row -> row == removed);
        if (!published && count > 0) {
            PUBLISHED.removeRuleData(removed);
        }
        return count;
    }

    private int removeRules(final String selectorId, final Predicate<RuleData> matches) {
        // Every rule removal ends here, so the generation moves here and not in each
        // caller, and a caller outside this class cannot bypass it.
        if (!published) {
            bumpVersion();
        }
        // Count in the same update so a concurrent removal cannot be attributed to this operation.
        int[] removed = {0};
        ruleMap.computeIfPresent(selectorId, (key, value) -> {
            final List<RuleData> remaining = value.stream().filter(matches.negate()).toList();
            removed[0] = value.size() - remaining.size();
            return remaining.isEmpty() ? null : remaining;
        });
        if (published) {
            bumpVersion();
        }
        return removed[0];
    }

    /**
     * Remove rule data by selector id.
     *
     * @param selectorId the selector id
     */
    public synchronized void removeRuleDataBySelectorId(final String selectorId) {
        ruleMap.remove(selectorId);
        bumpVersion();
        if (!published) {
            PUBLISHED.removeRuleDataBySelectorId(selectorId);
        }
    }
    
    /**
     * Clean rule data.
     */
    public synchronized void cleanRuleData() {
        ruleMap.clear();
        bumpVersion();
        if (!published) {
            PUBLISHED.cleanRuleData();
        }
    }
    
    /**
     * Clean rule data self.
     *
     * @param ruleDataList the rule data list
     */
    public synchronized void cleanRuleDataSelf(final List<RuleData> ruleDataList) {
        ruleDataList.forEach(this::removeRuleData);
    }

    /**
     * Remove a batch of rules with a single merge per affected selector bucket.
     *
     * @param ruleDataList the rules to remove
     * @return the number of cached rows actually removed
     */
    synchronized int removeRuleDataBatch(final List<RuleData> ruleDataList) {
        // The generation moves even when the batch carries no usable row, because the
        // caller asked for a removal.
        if (!published) {
            bumpVersion();
        }
        if (ruleDataList.isEmpty()) {
            return 0;
        }
        final Map<String, Set<String>> idsBySelector = new HashMap<>();
        for (RuleData data : ruleDataList) {
            if (Objects.isNull(data) || Objects.isNull(data.getId()) || Objects.isNull(data.getSelectorId())) {
                continue;
            }
            idsBySelector.computeIfAbsent(data.getSelectorId(), key -> new HashSet<>()).add(data.getId());
        }
        int removed = 0;
        for (Map.Entry<String, Set<String>> entry : idsBySelector.entrySet()) {
            removed += removeRules(entry.getKey(), row -> entry.getValue().contains(row.getId()));
        }
        if (published) {
            bumpVersion();
        } else {
            PUBLISHED.removeRuleDataBatch(ruleDataList);
        }
        return removed;
    }

    /**
     * Obtain rule data list list.
     *
     * @param selectorId the selector id
     * @return the immutable snapshot, or {@code null} if no rule data exists
     */
    public List<RuleData> obtainRuleData(final String selectorId) {
        return ruleMap.get(selectorId);
    }
    
    /**
     * Gets plugin map.
     *
     * @return the plugin map
     */
    public ConcurrentMap<String, PluginData> getPluginMap() {
        return pluginMap;
    }
    
    /**
     * Gets selector map.
     *
     * @return the selector map
     */
    public ConcurrentMap<String, List<SelectorData>> getSelectorMap() {
        return selectorState.getSelectors();
    }
    
    /**
     * Gets rule map.
     *
     * @return the rule map
     */
    public ConcurrentMap<String, List<RuleData>> getRuleMap() {
        return ruleMap;
    }
    

    /**
     *  cache rule data.
     *
     * @param data the rule data
     */
    private void ruleAccept(final RuleData data) {
        ruleMap.compute(data.getSelectorId(), (key, value) ->
                upsertSorted(value, List.of(data), RuleData::getId, RuleData::getSort));
    }

    /**
     * cache selector data.
     *
     * @param data the selector data
     */
    private void selectorAccept(final SelectorData data) {
        final SelectorCacheState current = selectorState;
        final List<SelectorData> publishedList = upsertSorted(current.getSelectors().get(data.getPluginName()),
                List.of(data), SelectorData::getId, SelectorData::getSort);
        final SelectorSnapshot snapshot = SelectorSnapshot.of(publishedList, published);
        current.getSelectors().compute(data.getPluginName(), (key, value) -> publishedList);
        publishSelectorState(current.withSnapshot(data.getPluginName(), snapshot));
    }

    /**
     * Publish a new selector state carrying its lists and snapshots.
     *
     * @param next the new state
     */
    private void publishSelectorState(final SelectorCacheState next) {
        selectorView = Collections.unmodifiableMap(next.getSelectors());
        selectorState = next;
    }

    private static boolean isStandard(final Object data, final Class<?> expectedClass) {
        return Objects.nonNull(data) && data.getClass() == expectedClass;
    }

    private <T> List<T> publicationRows(final List<T> dataList, final Class<T> expectedClass) {
        if (!published) {
            return dataList;
        }
        return dataList.stream()
                .filter(data -> isStandard(data, expectedClass))
                .toList();
    }

    /**
     * Merge the batch into the current list as an upsert (same-id entries are replaced)
     * and return a new immutable snapshot sorted by the sort key. The list is sorted once
     * per merge, so a batch refresh of arbitrary size costs a single sort per key instead
     * of one sort per element.
     *
     * @param current the currently cached list, may be {@code null}
     * @param batch the incoming entries, must not contain {@code null} elements
     * @param idOf the id extractor used to replace entries
     * @param sortOf the sort key extractor
     * @param <T> the entry type
     * @return a new immutable list sorted by the sort key
     */
    private <T> List<T> upsertSorted(final List<T> current, final List<T> batch,
                                     final Function<T, String> idOf, final Function<T, Integer> sortOf) {
        final List<T> result = Objects.isNull(current) ? new ArrayList<>() : new ArrayList<>(current);
        final Set<String> replacedIds = batch.stream().map(idOf).collect(Collectors.toSet());
        result.removeIf(item -> replacedIds.contains(idOf.apply(item)));
        result.addAll(batch);
        result.sort(Comparator.comparing(sortOf));
        return List.copyOf(result);
    }

    /**
     * Merge a batch without exposing partially refreshed data to readers.
     * Missing entries are retained because refresh messages may cover only one plugin.
     *
     * @param dataList the received data
     */
    synchronized void refreshPluginData(final List<PluginData> dataList) {
        if (dataList.isEmpty()) {
            return;
        }
        ConcurrentMap<String, PluginData> next = Maps.newConcurrentMap();
        next.putAll(pluginMap);
        dataList.forEach(data -> {
            if (published && !isStandard(data, PluginData.class)) {
                next.remove(data.getName());
            } else {
                next.put(data.getName(), published ? DtoSnapshots.freeze(data) : data);
            }
        });
        if (!published) {
            PUBLISHED.refreshPluginData(dataList);
        }
        pluginMap = next;
        pluginView = Collections.unmodifiableMap(next);
        bumpVersion();
    }

    /**
     * Merge a batch without exposing partially refreshed data to readers.
     * Missing entries are retained because refresh messages may cover only one plugin.
     * The batch is grouped per plugin, so each plugin's list is merged and sorted once.
     *
     * @param dataList the received data
     */
    synchronized void refreshSelectorData(final List<SelectorData> dataList) {
        if (dataList.isEmpty()) {
            return;
        }
        final SelectorCacheState current = selectorState;
        ConcurrentMap<String, List<SelectorData>> next = Maps.newConcurrentMap();
        next.putAll(current.getSelectors());
        Map<String, SelectorSnapshot> replacements = new HashMap<>();
        Map<String, List<SelectorData>> grouped = dataList.stream()
                .filter(Objects::nonNull)
                .map(data -> published && isStandard(data, SelectorData.class) ? DtoSnapshots.freeze(data) : data)
                .collect(Collectors.groupingBy(SelectorData::getPluginName));
        grouped.forEach((pluginName, batch) -> {
            final List<SelectorData> merged = publicationRows(upsertSorted(current.getSelectors().get(pluginName), batch,
                    SelectorData::getId, SelectorData::getSort), SelectorData.class);
            if (!merged.isEmpty()) {
                replacements.put(pluginName, SelectorSnapshot.of(merged, published));
            }
            next.compute(pluginName, (key, value) -> merged.isEmpty() ? null : merged);
        });
        if (!published) {
            PUBLISHED.refreshSelectorData(dataList);
        }
        publishSelectorState(current.withAll(replacements, next));
        if (published) {
            dataList.stream().filter(data -> Objects.nonNull(data) && !isStandard(data, SelectorData.class))
                    .map(SelectorData::getId).filter(Objects::nonNull).forEach(ruleMap::remove);
        }
        bumpVersion();
    }

    /**
     * Merge a batch without exposing partially refreshed data to readers.
     * Missing entries are retained because refresh messages may cover only one selector.
     * The batch is grouped per selector, so each selector's list is merged and sorted once.
     *
     * @param dataList the received data
     */
    synchronized void refreshRuleData(final List<RuleData> dataList) {
        if (dataList.isEmpty()) {
            return;
        }
        ConcurrentMap<String, List<RuleData>> next = Maps.newConcurrentMap();
        next.putAll(ruleMap);
        Map<String, List<RuleData>> grouped = dataList.stream()
                .filter(Objects::nonNull)
                .map(data -> published && isStandard(data, RuleData.class) ? DtoSnapshots.freeze(data) : data)
                .collect(Collectors.groupingBy(RuleData::getSelectorId));
        grouped.forEach((selectorId, batch) -> next.compute(selectorId, (key, value) -> {
            final List<RuleData> merged = publicationRows(upsertSorted(value, batch, RuleData::getId, RuleData::getSort), RuleData.class);
            return merged.isEmpty() ? null : merged;
        }));
        if (!published) {
            PUBLISHED.refreshRuleData(dataList);
        }
        ruleMap = next;
        ruleView = Collections.unmodifiableMap(next);
        bumpVersion();
    }

    /**
     * Frozen configuration access. Updates must use the owning cache's publication methods.
     * Individual buckets are immutable snapshots; this is not a multi-object transaction.
     */
    public static final class ReadOnly {

        private ReadOnly() {
        }

        /**
         * Get published plugin data.
         * @param pluginName plugin name
         * @return frozen data or null
         */
        public PluginData obtainPluginData(final String pluginName) {
            return PUBLISHED.obtainPluginData(pluginName);
        }

        /**
         * Get a published selector bucket.
         * @param pluginName plugin name
         * @return frozen list and elements, or null
         */
        public List<SelectorData> obtainSelectorData(final String pluginName) {
            return PUBLISHED.obtainSelectorData(pluginName);
        }

        /**
         * Get a published selector snapshot carrying its selector list and index.
         * @param pluginName plugin name
         * @return frozen snapshot or null
         */
        public SelectorSnapshot obtainSelectorSnapshot(final String pluginName) {
            return PUBLISHED.obtainSelectorSnapshot(pluginName);
        }

        /**
         * Get a published rule bucket.
         * @param selectorId selector id
         * @return frozen list and elements, or null
         */
        public List<RuleData> obtainRuleData(final String selectorId) {
            return PUBLISHED.obtainRuleData(selectorId);
        }

        /**
         * Read published plugins without exposing a writable backing map.
         * @return unmodifiable live view of the current map generation
         */
        public Map<String, PluginData> getPluginMap() {
            return PUBLISHED.pluginView;
        }

        /**
         * Read published selector buckets.
         * @return unmodifiable live view of the current map generation
         */
        public Map<String, List<SelectorData>> getSelectorMap() {
            return PUBLISHED.selectorView;
        }

        /**
         * Read published rule buckets.
         * @return unmodifiable live view of the current map generation
         */
        public Map<String, List<RuleData>> getRuleMap() {
            return PUBLISHED.ruleView;
        }
    }
}

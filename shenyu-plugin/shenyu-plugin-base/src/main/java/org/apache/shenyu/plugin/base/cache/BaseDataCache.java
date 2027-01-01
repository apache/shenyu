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

    private static final BaseDataCache INSTANCE = new BaseDataCache();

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

    /**
     * pluginName -> PluginData.
     */
    private static volatile ConcurrentMap<String, PluginData> pluginMap = Maps.newConcurrentMap();

    /**
     * The selector lists and the index built from them, published together.
     *
     * <p>This is the single publication point of the selector configuration. The index
     * is a derived view of the selector lists, so publishing the two separately would
     * let a request see a new index paired with the old lists, or the old index paired
     * with the new lists, and either pairing is a wrong answer. The state holds both
     * and is replaced in a single write, so a request that takes the snapshot reads a
     * list and an index that belong together.
     */
    private static volatile SelectorCacheState selectorState = SelectorCacheState.empty();

    /**
     * Serializes the selector configuration writes.
     *
     * <p>A write reads the state, updates the shared selector map and publishes a new
     * state derived from the state it read. Two writers doing that concurrently can
     * lose each other's work: the later publisher carries a state that no longer
     * describes the map it just updated, so the published snapshot falls behind the
     * selector list, and another writer's snapshot is dropped entirely.</p>
     *
     * <p>Configuration changes are rare, and this lock is never taken on the request
     * path, which only reads the published state. Holding it across the whole
     * read-update-publish sequence is what makes the published snapshot always
     * describe the published list.</p>
     */
    private static final Object SELECTOR_WRITE_LOCK = new Object();

    /**
     * selectorId -> RuleData.
     */
    private static volatile ConcurrentMap<String, List<RuleData>> ruleMap = Maps.newConcurrentMap();

    private BaseDataCache() {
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

    private static void bumpVersion() {
        VERSION.incrementAndGet();
    }
    
    /**
     * Cache plugin data.
     *
     * @param pluginData the plugin data
     */
    public void cachePluginData(final PluginData pluginData) {
        Optional.ofNullable(pluginData).ifPresent(data -> pluginMap.put(data.getName(), data));
        bumpVersion();
    }
    
    /**
     * Remove plugin data.
     *
     * @param pluginData the plugin data
     */
    public void removePluginData(final PluginData pluginData) {
        removePluginIfPresent(pluginData);
    }

    boolean removePluginIfPresent(final PluginData data) {
        // The generation moves here, and not only in the public wrapper, because a caller
        // outside this class removes a plugin through this helper directly.
        bumpVersion();
        return Objects.nonNull(data) && Objects.nonNull(pluginMap.remove(data.getName()));
    }
    
    /**
     * Remove plugin data by plugin name.
     *
     * @param pluginName the plugin name
     */
    public void removePluginDataByPluginName(final String pluginName) {
        pluginMap.remove(pluginName);
        bumpVersion();
    }
    
    /**
     * Clean plugin data.
     */
    public void cleanPluginData() {
        pluginMap.clear();
        bumpVersion();
    }
    
    /**
     * Clean plugin data self.
     *
     * @param pluginDataList the plugin data list
     */
    public void cleanPluginDataSelf(final List<PluginData> pluginDataList) {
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
    public void cacheSelectData(final SelectorData selectorData) {
        Optional.ofNullable(selectorData).ifPresent(this::selectorAccept);
        bumpVersion();
    }
    
    /**
     * Remove select data.
     *
     * @param selectorData the selector data
     */
    public void removeSelectData(final SelectorData selectorData) {
        removeSelectorIfPresent(selectorData);
    }

    boolean removeSelectorIfPresent(final SelectorData data) {
        if (Objects.isNull(data)) {
            return false;
        }
        Set<String> ids = Collections.singleton(data.getId());
        return StringUtils.isBlank(data.getPluginName()) ? removeDanglingSelectors(ids) > 0
                : removeSelectDataByIds(data.getPluginName(), ids) > 0;
    }

    private int removeDanglingSelectors(final Set<String> ids) {
        // A dangling selector may be present in any plugin bucket.
        synchronized (SELECTOR_WRITE_LOCK) {
            int removed = 0;
            for (String pluginName : selectorState.getSelectors().keySet()) {
                removed += removeSelectDataByIds(pluginName, ids);
            }
            return removed;
        }
    }

    /**
     * Remove select data by plugin name.
     *
     * @param pluginName the plugin name
     */
    public void removeSelectDataByPluginName(final String pluginName) {
        synchronized (SELECTOR_WRITE_LOCK) {
            final SelectorCacheState current = selectorState;
            final List<SelectorData> removed = current.getSelectors().remove(pluginName);
            publish(current.withSnapshot(pluginName, null));
            // The child rules of the removed selectors go with them, for the same reason
            // the single-selector path removes them.
            if (Objects.nonNull(removed)) {
                removed.forEach(selector -> ruleMap.remove(selector.getId()));
            }
            bumpVersion();
        }
    }

    /**
     * Clean selector data.
     */
    public void cleanSelectorData() {
        synchronized (SELECTOR_WRITE_LOCK) {
            // The list map is cleared in place, because a caller that captured it before the
            // clean must see the clean.
            selectorState.getSelectors().clear();
            publish(SelectorCacheState.of(selectorState.getSelectors(), Map.of()));
            // The rules go with the selectors they belong to. A selector that is added
            // again later with the same id would otherwise match the rules of the
            // selector it replaced, because the rules are read from the rule map and
            // not from the match cache.
            ruleMap.clear();
            bumpVersion();
        }
    }
    
    /**
     * Clean selector data self.
     *
     * @param selectorDataList the selector data list
     */
    public void cleanSelectorDataSelf(final List<SelectorData> selectorDataList) {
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
    int removeSelectDataBatch(final List<SelectorData> selectorDataList) {
        // The generation moves even when the batch carries no usable row, because the
        // caller asked for a removal. A match cache entry is indexed by the request
        // path and not by the selector id, so an entry that holds a selector which is
        // already gone from the selector cache is still reachable until the generation
        // moves.
        bumpVersion();
        if (selectorDataList.isEmpty()) {
            return 0;
        }
        final Map<String, Set<String>> idsByPlugin = new HashMap<>();
        final Set<String> danglingIds = new HashSet<>();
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
        int removed = danglingIds.isEmpty() ? 0 : removeDanglingSelectors(danglingIds);
        for (Map.Entry<String, Set<String>> entry : idsByPlugin.entrySet()) {
            removed += removeSelectDataByIds(entry.getKey(), entry.getValue());
        }
        return removed;
    }

    private int removeSelectDataByIds(final String pluginName, final Set<String> selectorIds) {
        synchronized (SELECTOR_WRITE_LOCK) {
            final int removed = removeSelectDataMatching(pluginName, selector -> selectorIds.contains(selector.getId()));
            // The child rules of a removed selector go with it, even if the selector row was already absent.
            // A rule left behind would still be matched for the selector id, even though the selector itself
            // no longer exists, so the removal would not have taken effect. The rules are read from the rule
            // map and not from the match cache, so the cascade has to happen here.
            selectorIds.forEach(ruleMap::remove);
            bumpVersion();
            return removed;
        }
    }

    /**
     * A deferred removal owns only the original row, even if a replacement has the same id.
     *
     * @param removed the row whose cleanup completed
     * @return the number of original rows actually removed
     */
    int removeSelectDataIfCurrent(final SelectorData removed) {
        if (Objects.isNull(removed)) {
            return 0;
        }
        synchronized (SELECTOR_WRITE_LOCK) {
            final int count;
            if (StringUtils.isBlank(removed.getPluginName())) {
                int total = 0;
                for (String pluginName : selectorState.getSelectors().keySet()) {
                    total += removeSelectDataMatching(pluginName, row -> row == removed);
                }
                count = total;
            } else {
                count = removeSelectDataMatching(removed.getPluginName(), row -> row == removed);
            }
            bumpVersion();
            return count;
        }
    }

    private int removeSelectDataMatching(final String pluginName, final Predicate<SelectorData> matches) {
        final SelectorCacheState current = selectorState;
        final List<SelectorData> existing = current.getSelectors().get(pluginName);
        if (Objects.isNull(existing)) {
            return 0;
        }
        final List<SelectorData> removedRows = existing.stream().filter(matches).collect(Collectors.toList());
        if (removedRows.isEmpty()) {
            return 0;
        }
        final List<SelectorData> remaining = existing.stream().filter(matches.negate()).collect(Collectors.toList());
        final List<SelectorData> published = remaining.isEmpty() ? null : List.copyOf(remaining);
        // The snapshot is built before the shared list is touched, so a failure here
        // cannot leave a changed list paired with a snapshot of the old one.
        final SelectorSnapshot snapshot = Objects.isNull(published) ? null : SelectorSnapshot.of(published);
        current.getSelectors().compute(pluginName, (key, value) -> published);
        publish(current.withSnapshot(pluginName, snapshot));
        removedRows.stream()
                .map(SelectorData::getId)
                .filter(Objects::nonNull)
                .forEach(ruleMap::remove);
        return removedRows.size();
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
     * <p>A caller that takes the snapshot once reads a list and an index that belong
     * to the same configuration, even when the configuration is replaced while the
     * caller is matching.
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
    public void cacheRuleData(final RuleData ruleData) {
        Optional.ofNullable(ruleData).ifPresent(this::ruleAccept);
        bumpVersion();
    }
    
    /**
     * Remove rule data.
     *
     * @param ruleData the rule data
     */
    public void removeRuleData(final RuleData ruleData) {
        removeRuleIfPresent(ruleData);
    }

    boolean removeRuleIfPresent(final RuleData data) {
        if (Objects.isNull(data)) {
            return false;
        }
        // A rule without a selector id may be present in any selector bucket, because
        // the rule id is what identifies it and the selector id is what it was cached
        // under. The removal therefore sweeps every bucket, the same way the removal
        // of a selector without a plugin name does.
        if (StringUtils.isBlank(data.getSelectorId())) {
            return removeDanglingRules(data.getId()) > 0;
        }
        return removeRules(data.getSelectorId(), row -> Objects.equals(row.getId(), data.getId())) > 0;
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
    int removeRuleDataIfCurrent(final RuleData removed) {
        return removeRules(removed.getSelectorId(), row -> row == removed);
    }

    private int removeRules(final String selectorId, final Predicate<RuleData> matches) {
        // Every rule removal ends here, so the generation moves here and not in each
        // caller, and a caller outside this class cannot bypass it.
        bumpVersion();
        // Count in the same update so a concurrent removal cannot be attributed to this operation.
        int[] removed = {0};
        ruleMap.computeIfPresent(selectorId, (key, value) -> {
            final List<RuleData> remaining = value.stream().filter(matches.negate()).toList();
            removed[0] = value.size() - remaining.size();
            return remaining.isEmpty() ? null : remaining;
        });
        return removed[0];
    }

    /**
     * Remove rule data by selector id.
     *
     * @param selectorId the selector id
     */
    public void removeRuleDataBySelectorId(final String selectorId) {
        ruleMap.remove(selectorId);
        bumpVersion();
    }
    
    /**
     * Clean rule data.
     */
    public void cleanRuleData() {
        ruleMap.clear();
        bumpVersion();
    }
    
    /**
     * Clean rule data self.
     *
     * @param ruleDataList the rule data list
     */
    public void cleanRuleDataSelf(final List<RuleData> ruleDataList) {
        ruleDataList.forEach(this::removeRuleData);
    }

    /**
     * Remove a batch of rules with a single merge per affected selector bucket.
     *
     * @param ruleDataList the rules to remove
     * @return the number of cached rows actually removed
     */
    int removeRuleDataBatch(final List<RuleData> ruleDataList) {
        // The generation moves even when the batch carries no usable row, because the
        // caller asked for a removal.
        bumpVersion();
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
        synchronized (SELECTOR_WRITE_LOCK) {
            final SelectorCacheState current = selectorState;
            final List<SelectorData> published = upsertSorted(current.getSelectors().get(data.getPluginName()),
                    List.of(data), SelectorData::getId, SelectorData::getSort);
            // The snapshot is built before the shared list is touched, so a failure here
            // cannot leave a changed list paired with a snapshot of the old one.
            final SelectorSnapshot snapshot = SelectorSnapshot.of(published);
            current.getSelectors().compute(data.getPluginName(), (key, value) -> published);
            publish(current.withSnapshot(data.getPluginName(), snapshot));
        }
    }

    /**
     * Publish a new selector state.
     *
     * <p>The state carries the selector lists and the index built from them, so one
     * write publishes both. The state is the only publication point, and it is
     * replaced in one write, so a reader sees either the previous list with the
     * previous index or the new list with the new index.
     *
     * @param next the new state
     */
    private static void publish(final SelectorCacheState next) {
        selectorState = next;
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
    void refreshPluginData(final List<PluginData> dataList) {
        if (dataList.isEmpty()) {
            return;
        }
        ConcurrentMap<String, PluginData> next = Maps.newConcurrentMap();
        next.putAll(pluginMap);
        dataList.forEach(data -> next.put(data.getName(), data));
        pluginMap = next;
        bumpVersion();
    }

    /**
     * Merge a batch without exposing partially refreshed data to readers.
     * Missing entries are retained because refresh messages may cover only one plugin.
     * The batch is grouped per plugin, so each plugin's list is merged and sorted once.
     *
     * @param dataList the received data
     */
    void refreshSelectorData(final List<SelectorData> dataList) {
        if (dataList.isEmpty()) {
            return;
        }
        synchronized (SELECTOR_WRITE_LOCK) {
            final SelectorCacheState current = selectorState;
            ConcurrentMap<String, List<SelectorData>> next = Maps.newConcurrentMap();
            next.putAll(current.getSelectors());
            Map<String, SelectorSnapshot> replacements = new HashMap<>();
            Map<String, List<SelectorData>> grouped = dataList.stream()
                    .filter(Objects::nonNull)
                    .collect(Collectors.groupingBy(SelectorData::getPluginName));
            grouped.forEach((pluginName, batch) -> {
                final List<SelectorData> merged = upsertSorted(current.getSelectors().get(pluginName), batch,
                        SelectorData::getId, SelectorData::getSort);
                // The snapshot is built before the new list map is assembled, so a
                // failure here cannot leave a changed list paired with a snapshot of
                // the old one.
                replacements.put(pluginName, SelectorSnapshot.of(merged));
                next.compute(pluginName, (key, value) -> merged);
            });
            publish(current.withAll(replacements, next));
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
    void refreshRuleData(final List<RuleData> dataList) {
        if (dataList.isEmpty()) {
            return;
        }
        ConcurrentMap<String, List<RuleData>> next = Maps.newConcurrentMap();
        next.putAll(ruleMap);
        Map<String, List<RuleData>> grouped = dataList.stream()
                .filter(Objects::nonNull)
                .collect(Collectors.groupingBy(RuleData::getSelectorId));
        grouped.forEach((selectorId, batch) -> next.compute(selectorId, (key, value) ->
                upsertSorted(value, batch, RuleData::getId, RuleData::getSort)));
        ruleMap = next;
        bumpVersion();
    }
}

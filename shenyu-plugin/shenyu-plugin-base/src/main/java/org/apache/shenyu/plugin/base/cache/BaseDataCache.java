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
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.ConcurrentMap;
import java.util.function.Function;
import java.util.stream.Collectors;

/**
 * The type Base data cache.
 */
public final class BaseDataCache {

    private static final BaseDataCache INSTANCE = new BaseDataCache();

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
     * pluginName -> SelectorData.
     *
     * <p>The selector lists live in {@link #selectorState}, which is where they are
     * published. This field mirrors the state's list map so that the field name and
     * the map identity the callers already rely on are kept, and it is updated in the
     * same write that publishes the state. It is not a publication point of its own.
     */
    private static ConcurrentMap<String, List<SelectorData>> selectorMap = Maps.newConcurrentMap();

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
     * Cache plugin data.
     *
     * @param pluginData the plugin data
     */
    public void cachePluginData(final PluginData pluginData) {
        Optional.ofNullable(pluginData).ifPresent(data -> pluginMap.put(data.getName(), data));
    }
    
    /**
     * Remove plugin data.
     *
     * @param pluginData the plugin data
     */
    public void removePluginData(final PluginData pluginData) {
        Optional.ofNullable(pluginData).ifPresent(data -> pluginMap.remove(data.getName()));
    }
    
    /**
     * Remove plugin data by plugin name.
     *
     * @param pluginName the plugin name
     */
    public void removePluginDataByPluginName(final String pluginName) {
        pluginMap.remove(pluginName);
    }
    
    /**
     * Clean plugin data.
     */
    public void cleanPluginData() {
        pluginMap.clear();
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
    }
    
    /**
     * Remove select data.
     *
     * @param selectorData the selector data
     */
    public void removeSelectData(final SelectorData selectorData) {
        Optional.ofNullable(selectorData).ifPresent(data -> {
            if (StringUtils.isBlank(data.getPluginName())) {
                // a dangling selector carries no plugin name, so its entry may live under any plugin bucket
                synchronized (SELECTOR_WRITE_LOCK) {
                    selectorState.getSelectors().keySet()
                            .forEach(pluginName -> removeSelectData(pluginName, data.getId()));
                }
            } else {
                removeSelectData(data.getPluginName(), data.getId());
            }
        });
    }

    private void removeSelectData(final String pluginName, final String selectorId) {
        synchronized (SELECTOR_WRITE_LOCK) {
            final SelectorCacheState current = selectorState;
            final List<SelectorData>[] published = newListHolder();
            current.getSelectors().compute(pluginName, (key, value) -> {
                if (Objects.isNull(value)) {
                    return null;
                }
                final List<SelectorData> result = value.stream()
                        .filter(selector -> !Objects.equals(selector.getId(), selectorId))
                        .collect(Collectors.toList());
                published[0] = result.isEmpty() ? null : List.copyOf(result);
                return published[0];
            });
            publish(current.withSnapshot(pluginName, Objects.isNull(published[0])
                    ? null
                    : SelectorSnapshot.of(published[0])));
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
            current.getSelectors().remove(pluginName);
            publish(current.withSnapshot(pluginName, null));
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
     */
    void removeSelectDataBatch(final List<SelectorData> selectorDataList) {
        if (selectorDataList.isEmpty()) {
            return;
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
        if (!danglingIds.isEmpty()) {
            synchronized (SELECTOR_WRITE_LOCK) {
                selectorState.getSelectors().keySet()
                        .forEach(pluginName -> removeSelectDataByIds(pluginName, danglingIds));
            }
        }
        idsByPlugin.forEach(this::removeSelectDataByIds);
    }

    private void removeSelectDataByIds(final String pluginName, final Set<String> selectorIds) {
        synchronized (SELECTOR_WRITE_LOCK) {
            final SelectorCacheState current = selectorState;
            final List<SelectorData>[] published = newListHolder();
            current.getSelectors().compute(pluginName, (key, value) -> {
                if (Objects.isNull(value)) {
                    return null;
                }
                final List<SelectorData> result = value.stream()
                        .filter(selector -> !selectorIds.contains(selector.getId()))
                        .collect(Collectors.toList());
                published[0] = result.isEmpty() ? null : List.copyOf(result);
                return published[0];
            });
            publish(current.withSnapshot(pluginName, Objects.isNull(published[0])
                    ? null
                    : SelectorSnapshot.of(published[0])));
        }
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
    }
    
    /**
     * Remove rule data.
     *
     * @param ruleData the rule data
     */
    public void removeRuleData(final RuleData ruleData) {
        Optional.ofNullable(ruleData).ifPresent(data -> {
            ruleMap.computeIfPresent(data.getSelectorId(), (key, value) -> {
                final List<RuleData> result = value.stream()
                        .filter(rule -> !Objects.equals(rule.getId(), data.getId()))
                        .collect(Collectors.toList());
                return result.isEmpty() ? null : List.copyOf(result);
            });
        });
    }
    
    /**
     * A deferred removal owns only the original row, even if a replacement has the same id.
     *
     * @param removed the row whose cleanup completed
     */
    void removeRuleDataIfCurrent(final RuleData removed) {
        ruleMap.computeIfPresent(removed.getSelectorId(), (key, value) -> {
            final List<RuleData> remaining = value.stream().filter(row -> row != removed).toList();
            return remaining.isEmpty() ? null : remaining;
        });
    }

    /**
     * Remove rule data by selector id.
     *
     * @param selectorId the selector id
     */
    public void removeRuleDataBySelectorId(final String selectorId) {
        ruleMap.remove(selectorId);
    }
    
    /**
     * Clean rule data.
     */
    public void cleanRuleData() {
        ruleMap.clear();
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
     */
    void removeRuleDataBatch(final List<RuleData> ruleDataList) {
        if (ruleDataList.isEmpty()) {
            return;
        }
        final Map<String, Set<String>> idsBySelector = new HashMap<>();
        for (RuleData data : ruleDataList) {
            if (Objects.isNull(data) || Objects.isNull(data.getId()) || Objects.isNull(data.getSelectorId())) {
                continue;
            }
            idsBySelector.computeIfAbsent(data.getSelectorId(), key -> new HashSet<>()).add(data.getId());
        }
        idsBySelector.forEach((selectorId, ruleIds) -> ruleMap.computeIfPresent(selectorId, (key, value) -> {
            final List<RuleData> result = value.stream()
                    .filter(rule -> !ruleIds.contains(rule.getId()))
                    .collect(Collectors.toList());
            return result.isEmpty() ? null : List.copyOf(result);
        }));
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
            final List<SelectorData>[] published = newListHolder();
            current.getSelectors().compute(data.getPluginName(), (key, value) -> {
                published[0] = upsertSorted(value, List.of(data), SelectorData::getId, SelectorData::getSort);
                return published[0];
            });
            publish(current.withSnapshot(data.getPluginName(), SelectorSnapshot.of(published[0])));
        }
    }

    /**
     * Publish a new selector state.
     *
     * <p>The state carries the selector lists and the index built from them, so one
     * write publishes both. The list map field is updated in the same step, so a
     * caller that reads it sees the map the state holds.
     *
     * @param next the new state
     */
    private static void publish(final SelectorCacheState next) {
        selectorState = next;
        selectorMap = next.getSelectors();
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

    /**
     * A one-element holder for the list that a {@code compute} callback publishes.
     *
     * <p>The callback of {@code ConcurrentMap.compute} cannot return the list it
     * computed and the snapshot built from that list at the same time, so the list is
     * handed over through the holder and the snapshot is published afterwards.</p>
     *
     * @param <T> the element type
     * @return an empty holder
     */
    @SuppressWarnings("unchecked")
    private static <T> List<T>[] newListHolder() {
        return new List[1];
    }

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
                next.compute(pluginName, (key, value) -> merged);
                replacements.put(pluginName, SelectorSnapshot.of(merged));
            });
            publish(current.withAll(replacements, next));
        }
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
    }
}

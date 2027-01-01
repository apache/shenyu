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
import org.apache.shenyu.common.cache.WindowTinyLFUMap;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.utils.MapUtils;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ConcurrentMap;


/**
 * The match data cache.
 */
public final class MatchDataCache {

    private static final MatchDataCache INSTANCE = new MatchDataCache();

    private static final ReadOnly READ_ONLY = new ReadOnly();

    private static volatile PublishedMatches publishedMatches = new PublishedMatches();

    /**
     * pluginName -> LRUMap.
     */
    private final ConcurrentMap<String, Map<String, SelectorData>> selectorDataMap = Maps.newConcurrentMap();
    
    /**
     * plugin name -> LRU Map.
     * LRU Map: path or selector-scoped path -> rule data.
     */
    private final ConcurrentMap<String, Map<String, RuleData>> ruleDataMap = Maps.newConcurrentMap();

    private MatchDataCache() {
    }

    /**
     * Gets instance.
     *
     * @return the instance
     */
    public static MatchDataCache getInstance() {
        return INSTANCE;
    }

    /**
     * Access isolated derived matches for the frozen configuration contract.
     * @return shared access without exposing the backing maps
     */
    public ReadOnly readOnly() {
        return READ_ONLY;
    }

    /**
     * Retire derived matches after publication or explicit invalidation. Late stores
     * into the retired holder cannot become visible through the current holder.
     */
    static void invalidatePublished() {
        publishedMatches = new PublishedMatches();
    }

    /**
     * Remove selector data.
     *
     * @param pluginName the pluginName
     */
    public void removeSelectorData(final String pluginName) {
        if (this == INSTANCE) {
            invalidatePublished();
        }
        selectorDataMap.remove(pluginName);
    }
    
    /**
     * remove selector data.
     *
     * @param pluginName plugin name
     * @param selectorId selector id
     */
    public void removeSelectorData(final String pluginName, final String selectorId) {
        if (this == INSTANCE) {
            invalidatePublished();
        }
        if (StringUtils.isBlank(pluginName)) {
            // a dangling selector carries no plugin name, so its entries may live under any plugin bucket
            selectorDataMap.values().forEach(pathSelectorCache ->
                    pathSelectorCache.entrySet().removeIf(entry -> selectorId.equals(entry.getValue().getId())));
            return;
        }
        Map<String, SelectorData> pathSelectorCache = selectorDataMap.get(pluginName);
        if (Objects.isNull(pathSelectorCache) || pathSelectorCache.isEmpty()) {
            return;
        }
        pathSelectorCache.entrySet().removeIf(entry -> selectorId.equals(entry.getValue().getId()));
    }

    /**
     * remove empty selector data.
     *
     * @param pluginName plugin name
     */
    public void removeEmptySelectorData(final String pluginName) {
        if (this == INSTANCE) {
            invalidatePublished();
        }
        if (StringUtils.isBlank(pluginName)) {
            return;
        }
        Map<String, SelectorData> pathSelectorCache = selectorDataMap.get(pluginName);
        if (Objects.isNull(pathSelectorCache) || pathSelectorCache.isEmpty()) {
            return;
        }
        pathSelectorCache.entrySet().removeIf(entry -> Objects.isNull(entry.getValue().getId()));
    }

    /**
     * Clean selector data.
     */
    public void cleanSelectorData() {
        if (this == INSTANCE) {
            invalidatePublished();
        }
        selectorDataMap.clear();
    }

    /**
     * Cache selector data.
     *
     * @param path         the path
     * @param selectorData the selector data
     * @param initialCapacity initialCapacity
     * @param maximumSize maximumSize
     */
    public void cacheSelectorData(final String path, final SelectorData selectorData, final int initialCapacity, final long maximumSize) {
        cacheSelectorData(path, selectorData, initialCapacity, maximumSize, new ShenyuConfig.MatchCacheConfig().getTtl());
    }

    /**
     * Cache selector data with a bounded lifetime.
     *
     * @param path the path
     * @param selectorData the selector data
     * @param initialCapacity initial capacity
     * @param maximumSize maximum size
     * @param ttl lifetime in milliseconds
     */
    public void cacheSelectorData(final String path, final SelectorData selectorData, final int initialCapacity, final long maximumSize, final long ttl) {
        MapUtils.computeIfAbsent(selectorDataMap, selectorData.getPluginName(), map ->
                new WindowTinyLFUMap<>(initialCapacity, ttl, maximumSize, Boolean.FALSE)).put(path, selectorData);
    }

    /**
     * Obtain selector data.
     *
     * @param pluginName the pluginName
     * @param path       the path
     * @return the selector data
     */
    public SelectorData obtainSelectorData(final String pluginName, final String path) {
        final Map<String, SelectorData> lruMap = selectorDataMap.get(pluginName);
        return Objects.isNull(lruMap) ? null : lruMap.get(path);
    }
    
    /**
     * cache rule data.
     *
     * @param path path
     * @param ruleData rule data
     * @param initialCapacity initial capacity
     * @param maximumSize maximum size
     */
    public void cacheRuleData(final String path, final RuleData ruleData, final int initialCapacity, final long maximumSize) {
        cacheRuleData(path, ruleData, initialCapacity, maximumSize, new ShenyuConfig.MatchCacheConfig().getTtl());
    }

    /**
     * Cache rule data with a bounded lifetime.
     *
     * @param path the path
     * @param ruleData the rule data
     * @param initialCapacity initial capacity
     * @param maximumSize maximum size
     * @param ttl lifetime in milliseconds
     */
    public void cacheRuleData(final String path, final RuleData ruleData, final int initialCapacity, final long maximumSize, final long ttl) {
        MapUtils.computeIfAbsent(ruleDataMap, ruleData.getPluginName(), map ->
                new WindowTinyLFUMap<>(initialCapacity, ttl, maximumSize, Boolean.FALSE)).put(path, ruleData);
    }

    /**
     * Cache a rule match within its selected selector, retaining the per-plugin size bound.
     *
     * @param selectorId selected selector id
     * @param path request path
     * @param ruleData matched rule or negative result
     * @param initialCapacity initial capacity
     * @param maximumSize maximum size per plugin
     * @param ttl lifetime in milliseconds
     */
    public void cacheRuleData(final String selectorId, final String path, final RuleData ruleData,
                              final int initialCapacity, final long maximumSize, final long ttl) {
        cacheRuleData(ruleCacheKey(selectorId, path), ruleData, initialCapacity, maximumSize, ttl);
    }
    
    /**
     * remove rule data.
     *
     * @param pluginName pluginName
     */
    public void removeRuleData(final String pluginName) {
        if (this == INSTANCE) {
            invalidatePublished();
        }
        ruleDataMap.remove(pluginName);
    }
    
    /**
     * remove rule data.
     *
     * @param pluginName pluginName
     * @param ruleId ruleId
     */
    public void removeRuleData(final String pluginName, final String ruleId) {
        if (this == INSTANCE) {
            invalidatePublished();
        }
        if (StringUtils.isBlank(pluginName)) {
            // a rule of a deleted plugin carries no plugin name, so its entries may live under any plugin bucket
            ruleDataMap.values().forEach(pathRuleDataCache ->
                    pathRuleDataCache.entrySet().removeIf(entry -> ruleId.equals(entry.getValue().getId())));
            return;
        }
        Map<String, RuleData> pathRuleDataCache = ruleDataMap.get(pluginName);
        if (Objects.isNull(pathRuleDataCache) || pathRuleDataCache.isEmpty()) {
            return;
        }
        pathRuleDataCache.entrySet().removeIf(entry -> ruleId.equals(entry.getValue().getId()));
    }

    /**
     * remove rule data by selector.
     *
     * @param pluginName pluginName
     * @param selectorId selectorId
     */
    public void removeRuleDataBySelector(final String pluginName, final String selectorId) {
        if (this == INSTANCE) {
            invalidatePublished();
        }
        if (StringUtils.isBlank(pluginName)) {
            // a dangling selector carries no plugin name, so its rule entries may live under any plugin bucket
            ruleDataMap.values().forEach(pathRuleDataCache ->
                    pathRuleDataCache.entrySet().removeIf(entry -> selectorId.equals(entry.getValue().getSelectorId())));
            return;
        }
        Map<String, RuleData> pathRuleDataCache = ruleDataMap.get(pluginName);
        if (Objects.isNull(pathRuleDataCache) || pathRuleDataCache.isEmpty()) {
            return;
        }
        pathRuleDataCache.entrySet().removeIf(entry -> selectorId.equals(entry.getValue().getSelectorId()));
    }

    /**
     * remove empty rule data.
     *
     * @param pluginName plugin name
     */
    public void removeEmptyRuleData(final String pluginName) {
        if (this == INSTANCE) {
            invalidatePublished();
        }
        if (StringUtils.isBlank(pluginName)) {
            return;
        }
        Map<String, RuleData> pathRuleDataCache = ruleDataMap.get(pluginName);
        if (Objects.isNull(pathRuleDataCache) || pathRuleDataCache.isEmpty()) {
            return;
        }
        pathRuleDataCache.entrySet().removeIf(entry -> Objects.isNull(entry.getValue().getId()));
    }
    
    /**
     * clear the cache.
     */
    public void cleanRuleDataData() {
        if (this == INSTANCE) {
            invalidatePublished();
        }
        ruleDataMap.clear();
    }
    
    /**
     * get rule data.
     *
     * @param pluginName pluginName
     * @param path path
     * @return ruleData
     */
    public RuleData obtainRuleData(final String pluginName, final String path) {
        final Map<String, RuleData> lruMap = ruleDataMap.get(pluginName);
        return Objects.isNull(lruMap) ? null : lruMap.get(path);
    }

    /**
     * Obtain a rule match for the selected selector and request path.
     *
     * @param pluginName plugin name
     * @param selectorId selected selector id
     * @param path request path
     * @return matched rule or negative result
     */
    public RuleData obtainRuleData(final String pluginName, final String selectorId, final String path) {
        return obtainRuleData(pluginName, ruleCacheKey(selectorId, path));
    }

    private static String ruleCacheKey(final String selectorId, final String path) {
        return selectorId.length() + ":" + selectorId + path;
    }
    
    /**
     * get selector match cache.
     *
     * @return selector match cache
     */
    public ConcurrentMap<String, Map<String, SelectorData>> getSelectorMatchCache() {
        return selectorDataMap;
    }
    
    /**
     * get rule match cache.
     *
     * @return rule match cache
     */
    public ConcurrentMap<String, Map<String, RuleData>> getRuleMatchCache() {
        return ruleDataMap;
    }
    
    /**
     * Capacity and lifetime for a derived-match cache entry.
     * @param initialCapacity initial capacity
     * @param maximumSize maximum size
     * @param ttl lifetime in milliseconds
     */
    public record MatchCacheSettings(int initialCapacity, long maximumSize, long ttl) {
    }

    /**
     * Candidate lists captured before rule matching.
     * @param selectorId selected selector id
     * @param selectors selector candidates captured before matching
     * @param rules rule candidates captured before matching
     */
    public record RuleMatchCandidates(String selectorId, List<SelectorData> selectors, List<RuleData> rules) {
    }

    /**
     * Isolated match cache for already-frozen values. This API never freezes on the request path.
     */
    public static final class ReadOnly {

        private ReadOnly() {
        }

        /**
         * Capture the derived-match holder before reading configuration candidates.
         * Reuse this holder for every lookup and store in the same request.
         * @return current holder, retired by publication or invalidation
         */
        public PublishedMatches capture() {
            return publishedMatches;
        }

        /**
         * Get a frozen matched selector from the current holder.
         * @param pluginName plugin name
         * @param path request path
         * @return frozen value or null
         */
        public SelectorData obtainSelectorData(final String pluginName, final String path) {
            return capture().obtainSelectorData(pluginName, path);
        }

        /**
         * Get a frozen matched rule from the current holder.
         * @param pluginName plugin name
         * @param path request path
         * @return frozen value or null
         */
        public RuleData obtainRuleData(final String pluginName, final String path) {
            return capture().obtainRuleData(pluginName, path);
        }

        /**
         * Cache a frozen selector in the current holder.
         * @param path request path
         * @param data frozen selector
         * @param initialCapacity initial capacity
         * @param maximumSize maximum size
         * @param ttl lifetime in milliseconds
         */
        public void cacheSelectorData(final String path, final SelectorData data, final int initialCapacity, final long maximumSize, final long ttl) {
            capture().cacheSelectorData(path, data, initialCapacity, maximumSize, ttl);
        }

        /**
         * Cache a frozen selector while its candidates remain published.
         * @param path request path
         * @param data frozen result, including a negative sentinel
         * @param selectors candidate list captured before matching
         * @param settings capacity and lifetime for the entry
         */
        public void cacheSelectorData(final String path, final SelectorData data, final List<SelectorData> selectors,
                                      final MatchCacheSettings settings) {
            capture().cacheSelectorData(path, data, selectors, settings);
        }

        /**
         * Cache a frozen rule in the current holder.
         * @param path request path
         * @param data frozen rule
         * @param initialCapacity initial capacity
         * @param maximumSize maximum size
         * @param ttl lifetime in milliseconds
         */
        public void cacheRuleData(final String path, final RuleData data, final int initialCapacity, final long maximumSize, final long ttl) {
            capture().cacheRuleData(path, data, initialCapacity, maximumSize, ttl);
        }

        /**
         * Cache a frozen rule while its candidates remain published.
         * @param path request path
         * @param data frozen result, including a negative sentinel
         * @param candidates candidate lists and selected selector id captured before matching
         * @param settings capacity and lifetime for the entry
         */
        public void cacheRuleData(final String path, final RuleData data, final RuleMatchCandidates candidates,
                                  final MatchCacheSettings settings) {
            capture().cacheRuleData(path, data, candidates, settings);
        }
    }

    /**
     * Bounded derived matches belonging to one publication epoch. Publication and
     * invalidation replace the holder rather than contending with request stores.
     */
    public static final class PublishedMatches {

        private final MatchDataCache cache = new MatchDataCache();

        private PublishedMatches() {
        }

        /**
         * Get a frozen matched selector.
         * @param pluginName plugin name
         * @param path request path
         * @return frozen value or null
         */
        public SelectorData obtainSelectorData(final String pluginName, final String path) {
            return this == publishedMatches ? cache.obtainSelectorData(pluginName, path) : null;
        }

        /**
         * Get a frozen matched rule.
         * @param pluginName plugin name
         * @param path request path
         * @return frozen value or null
         */
        public RuleData obtainRuleData(final String pluginName, final String path) {
            return this == publishedMatches ? cache.obtainRuleData(pluginName, path) : null;
        }

        /**
         * Cache a previously published selector without copying it.
         * @param path request path
         * @param data frozen selector
         * @param initialCapacity initial capacity
         * @param maximumSize maximum size
         * @param ttl lifetime in milliseconds
         */
        public void cacheSelectorData(final String path, final SelectorData data, final int initialCapacity, final long maximumSize, final long ttl) {
            if (!data.frozen()) {
                throw new IllegalArgumentException("Read-only matching requires a frozen selector");
            }
            if (this == publishedMatches) {
                cache.cacheSelectorData(path, data, initialCapacity, maximumSize, ttl);
            }
        }

        /**
         * Store a selector result only while its complete candidate list is still published.
         * A stale in-flight result may still execute, but cannot refill the current holder.
         * @param path request path
         * @param data frozen result, including a negative sentinel
         * @param selectors candidate list captured before matching
         * @param settings capacity and lifetime for the entry
         */
        public void cacheSelectorData(final String path, final SelectorData data, final List<SelectorData> selectors,
                                      final MatchCacheSettings settings) {
            if (BaseDataCache.getInstance().readOnly().obtainSelectorData(data.getPluginName()) == selectors) {
                cacheSelectorData(path, data, settings.initialCapacity(), settings.maximumSize(), settings.ttl());
            }
        }

        /**
         * Cache a previously published rule without copying it.
         * @param path request path
         * @param data frozen rule
         * @param initialCapacity initial capacity
         * @param maximumSize maximum size
         * @param ttl lifetime in milliseconds
         */
        public void cacheRuleData(final String path, final RuleData data, final int initialCapacity, final long maximumSize, final long ttl) {
            if (!data.frozen()) {
                throw new IllegalArgumentException("Read-only matching requires a frozen rule");
            }
            if (this == publishedMatches) {
                cache.cacheRuleData(path, data, initialCapacity, maximumSize, ttl);
            }
        }

        /**
         * Store a rule result only while both complete candidate lists are still published.
         * The selector id is required even for a negative rule sentinel.
         * @param path request path
         * @param data frozen result, including a negative sentinel
         * @param candidates candidate lists and selected selector id captured before matching
         * @param settings capacity and lifetime for the entry
         */
        public void cacheRuleData(final String path, final RuleData data, final RuleMatchCandidates candidates,
                                  final MatchCacheSettings settings) {
            BaseDataCache.ReadOnly base = BaseDataCache.getInstance().readOnly();
            if (base.obtainSelectorData(data.getPluginName()) == candidates.selectors()
                    && base.obtainRuleData(candidates.selectorId()) == candidates.rules()) {
                cacheRuleData(path, data, settings.initialCapacity(), settings.maximumSize(), settings.ttl());
            }
        }
    }
}

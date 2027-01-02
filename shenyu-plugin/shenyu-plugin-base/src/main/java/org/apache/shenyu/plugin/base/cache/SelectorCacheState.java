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
import org.apache.shenyu.common.dto.SelectorData;

import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ConcurrentMap;

/**
 * The selector configuration of every plugin, and the index built from it.
 *
 * <p>The index is a derived view of the selector lists, so the two must never be
 * published separately: a reader that saw a new index with the old selector lists, or
 * the old index with the new lists, would be given a wrong answer. This object holds
 * both, and the gateway replaces it in a single write, so a reader that takes it once
 * reads a consistent pair.
 *
 * <p>The request path reads only the {@link SelectorSnapshot}, which carries a
 * plugin's list and its index together. The selector lists are also exposed on their
 * own, for the callers that predate the index.
 */
public final class SelectorCacheState {

    /**
     * The selector lists, by plugin name. Kept for the callers that read the lists
     * only; the request path reads the snapshot instead.
     */
    private final ConcurrentMap<String, List<SelectorData>> selectors;

    /**
     * The selector snapshot of every plugin, by plugin name.
     */
    private final Map<String, SelectorSnapshot> snapshots;

    private SelectorCacheState(final ConcurrentMap<String, List<SelectorData>> selectors,
                               final Map<String, SelectorSnapshot> snapshots) {
        this.selectors = selectors;
        this.snapshots = snapshots;
    }

    /**
     * An empty state.
     *
     * @return the empty state
     */
    public static SelectorCacheState empty() {
        return new SelectorCacheState(Maps.newConcurrentMap(), Map.of());
    }

    /**
     * A state whose selector lists are the given map and whose snapshots are the given
     * ones.
     *
     * <p>The two are published together by the single write that installs this state,
     * so the lists and the indexes always come from the same configuration.
     *
     * @param selectors the selector lists
     * @param snapshots the snapshots
     * @return the state
     */
    static SelectorCacheState of(final ConcurrentMap<String, List<SelectorData>> selectors,
                                 final Map<String, SelectorSnapshot> snapshots) {
        return new SelectorCacheState(selectors, Map.copyOf(snapshots));
    }

    /**
     * The selector lists, by plugin name.
     *
     * @return the selector lists
     */
    public ConcurrentMap<String, List<SelectorData>> getSelectors() {
        return selectors;
    }

    /**
     * The selector snapshot of one plugin, carrying its list and its index.
     *
     * @param pluginName the plugin name
     * @return the snapshot, or {@code null} when the plugin has no selectors
     */
    public SelectorSnapshot getSnapshot(final String pluginName) {
        return snapshots.get(pluginName);
    }

    /**
     * A copy of this state with one plugin's snapshot replaced.
     *
     * <p>The selector lists are shared with this state rather than copied, because a
     * single-selector update has always been visible in the list map in place. The
     * snapshot carries the same list, so a reader of the snapshot and a reader of the
     * list see the same selectors.
     *
     * @param pluginName the plugin name
     * @param snapshot the plugin's new snapshot, or {@code null} to drop it
     * @return the new state
     */
    public SelectorCacheState withSnapshot(final String pluginName, final SelectorSnapshot snapshot) {
        final Map<String, SelectorSnapshot> nextSnapshots = new HashMap<>(snapshots);
        if (Objects.isNull(snapshot)) {
            nextSnapshots.remove(pluginName);
        } else {
            nextSnapshots.put(pluginName, snapshot);
        }
        return new SelectorCacheState(selectors, Map.copyOf(nextSnapshots));
    }

    /**
     * A copy of this state with several plugins' snapshots replaced at once, and with
     * a new selector list map.
     *
     * <p>A batch refresh replaces the list map so that a reader that took the map
     * before the refresh keeps reading the configuration it took.
     *
     * @param replacements the new snapshots, by plugin name
     * @param nextSelectors the new selector list map
     * @return the new state
     */
    public SelectorCacheState withAll(final Map<String, SelectorSnapshot> replacements,
                                      final ConcurrentMap<String, List<SelectorData>> nextSelectors) {
        final Map<String, SelectorSnapshot> nextSnapshots = new HashMap<>(snapshots);
        nextSnapshots.putAll(replacements);
        nextSnapshots.keySet().retainAll(nextSelectors.keySet());
        return new SelectorCacheState(nextSelectors, Map.copyOf(nextSnapshots));
    }
}

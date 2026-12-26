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
import org.apache.shenyu.common.dto.RuleData;

import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ConcurrentMap;

/**
 * The rule configuration of every selector, and the index built from it.
 *
 * <p>The index is a derived view of the rule lists, so the two must never be
 * published separately: a reader that saw a new index with the old rule lists, or
 * the old index with the new rule lists, would be given a wrong answer. This object
 * holds both, and the gateway replaces it in a single write, so a reader that takes
 * it once reads a consistent pair.
 *
 * <p>The request path reads only the {@link RuleSnapshot}, which carries a
 * selector's rules and their index together. The rule lists are also exposed on
 * their own, for the callers that predate the index.
 *
 * <p>This is the rule-side counterpart of {@link SelectorCacheState}, and it carries
 * the same guarantee: the lists and the indexes are published together.
 */
public final class RuleCacheState {

    /**
     * The rule lists, by selector id. Kept for the callers that read the lists only;
     * the request path reads the snapshot instead.
     */
    private final ConcurrentMap<String, List<RuleData>> rules;

    /**
     * The rule snapshot of every selector, by selector id.
     */
    private final Map<String, RuleSnapshot> snapshots;

    private RuleCacheState(final ConcurrentMap<String, List<RuleData>> rules,
                            final Map<String, RuleSnapshot> snapshots) {
        this.rules = rules;
        this.snapshots = snapshots;
    }

    /**
     * An empty state.
     *
     * @return the empty state
     */
    public static RuleCacheState empty() {
        return new RuleCacheState(Maps.newConcurrentMap(), Map.of());
    }

    /**
     * A state whose rule lists are the given map and whose snapshots are the given
     * ones.
     *
     * <p>The two are published together by the single write that installs this state,
     * so the lists and the indexes always come from the same configuration.
     *
     * @param rules the rule lists
     * @param snapshots the snapshots
     * @return the state
     */
    static RuleCacheState of(final ConcurrentMap<String, List<RuleData>> rules,
                             final Map<String, RuleSnapshot> snapshots) {
        return new RuleCacheState(rules, Map.copyOf(snapshots));
    }

    /**
     * The rule lists, by selector id.
     *
     * @return the rule lists
     */
    public ConcurrentMap<String, List<RuleData>> getRules() {
        return rules;
    }

    /**
     * The rule snapshot of one selector, carrying its rules and their index.
     *
     * @param selectorId the selector id
     * @return the snapshot, or {@code null} when the selector has no rules
     */
    public RuleSnapshot getSnapshot(final String selectorId) {
        return snapshots.get(selectorId);
    }

    /**
     * A copy of this state with one selector's snapshot replaced.
     *
     * <p>The rule lists are shared with this state rather than copied, because a
     * single-rule update has always been visible in the list map in place. The
     * snapshot carries the same list, so a reader of the snapshot and a reader of the
     * list see the same rules.
     *
     * @param selectorId the selector id
     * @param snapshot the selector's new snapshot, or {@code null} to drop it
     * @return the new state
     */
    public RuleCacheState withSnapshot(final String selectorId, final RuleSnapshot snapshot) {
        final Map<String, RuleSnapshot> nextSnapshots = new HashMap<>(snapshots);
        if (Objects.isNull(snapshot)) {
            nextSnapshots.remove(selectorId);
        } else {
            nextSnapshots.put(selectorId, snapshot);
        }
        return new RuleCacheState(rules, Map.copyOf(nextSnapshots));
    }

    /**
     * A copy of this state with several selectors' snapshots replaced at once, and
     * with a new rule list map.
     *
     * <p>A batch refresh replaces the list map so that a reader that took the map
     * before the refresh keeps reading the configuration it took.
     *
     * @param replacements the new snapshots, by selector id
     * @param nextRules the new rule list map
     * @return the new state
     */
    public RuleCacheState withAll(final Map<String, RuleSnapshot> replacements,
                                  final ConcurrentMap<String, List<RuleData>> nextRules) {
        final Map<String, RuleSnapshot> nextSnapshots = new HashMap<>(snapshots);
        nextSnapshots.putAll(replacements);
        return new RuleCacheState(nextRules, Map.copyOf(nextSnapshots));
    }
}

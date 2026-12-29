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
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentMap;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * The tests for {@link RuleCacheState}.
 *
 * <p>The state carries the rule lists and the indexes built from them, and it is
 * replaced in a single write. A reader that takes the state once must read a list
 * and an index that belong together.
 */
public final class RuleCacheStateTest {

    private static final String TENANT_HEADER = "X-Tenant";

    private static final String PATH = "/api/orders";

    private static final String SELECTOR = "selector-0";

    private static final String OTHER_SELECTOR = "selector-1";

    /**
     * An empty state has no snapshots, and asking for one is not an error.
     */
    @Test
    public void anEmptyStateHasNoSnapshots() {
        final RuleCacheState state = RuleCacheState.empty();

        assertTrue(state.getRules().isEmpty());
        assertNull(state.getSnapshot(SELECTOR));
    }

    /**
     * A snapshot that is installed for a selector is found by that selector.
     */
    @Test
    public void aSnapshotIsFoundByItsSelector() {
        final RuleSnapshot snapshot = RuleSnapshot.of(List.of(tenantRule("t1", 0)));

        final RuleCacheState state = RuleCacheState.empty().withSnapshot(SELECTOR, snapshot);

        assertSame(snapshot, state.getSnapshot(SELECTOR));
        assertNull(state.getSnapshot(OTHER_SELECTOR));
    }

    /**
     * Replacing a selector's snapshot leaves the other selectors alone.
     */
    @Test
    public void replacingOneSnapshotLeavesTheOthersAlone() {
        final RuleSnapshot first = RuleSnapshot.of(List.of(tenantRule("t1", 0)));
        final RuleSnapshot second = RuleSnapshot.of(List.of(tenantRule("t2", 0)));
        final RuleSnapshot replacement = RuleSnapshot.of(List.of(tenantRule("t3", 0)));

        final RuleCacheState state = RuleCacheState.empty()
                .withSnapshot(SELECTOR, first)
                .withSnapshot(OTHER_SELECTOR, second)
                .withSnapshot(SELECTOR, replacement);

        assertSame(replacement, state.getSnapshot(SELECTOR));
        assertSame(second, state.getSnapshot(OTHER_SELECTOR));
    }

    /**
     * A selector whose snapshot is dropped is no longer found. This is what a
     * removal does.
     */
    @Test
    public void aDroppedSnapshotIsGone() {
        final RuleSnapshot snapshot = RuleSnapshot.of(List.of(tenantRule("t1", 0)));

        final RuleCacheState state = RuleCacheState.empty()
                .withSnapshot(SELECTOR, snapshot)
                .withSnapshot(SELECTOR, null);

        assertNull(state.getSnapshot(SELECTOR));
    }

    /**
     * The state is replaced, not modified: the state a writer took before the
     * replacement still describes the configuration it was taken from.
     */
    @Test
    public void theStateIsReplacedRatherThanModified() {
        final RuleSnapshot first = RuleSnapshot.of(List.of(tenantRule("t1", 0)));
        final RuleSnapshot second = RuleSnapshot.of(List.of(tenantRule("t2", 0)));

        final RuleCacheState before = RuleCacheState.empty().withSnapshot(SELECTOR, first);
        final RuleCacheState after = before.withSnapshot(SELECTOR, second);

        assertSame(first, before.getSnapshot(SELECTOR),
                "the state taken before the replacement must not change");
        assertSame(second, after.getSnapshot(SELECTOR));
    }

    /**
     * The snapshot of a selector and the list of the same selector describe the
     * same rules, so a reader of either sees the same configuration.
     */
    @Test
    public void theSnapshotAndTheListDescribeTheSameRules() {
        final List<RuleData> rules = List.of(tenantRule("t1", 0), tenantRule("t2", 1));
        final ConcurrentMap<String, List<RuleData>> lists = Maps.newConcurrentMap();
        lists.put(SELECTOR, rules);

        final RuleCacheState state = RuleCacheState.of(lists, Map.of(SELECTOR, RuleSnapshot.of(rules)));

        assertEquals(idsOf(rules), idsOf(state.getRules().get(SELECTOR)));
        assertEquals(idsOf(rules), idsOf(state.getSnapshot(SELECTOR).getRules()));
        assertEquals(List.of("t1"), idsOf(state.getSnapshot(SELECTOR).getIndex().candidates("t1")),
                "the index of the snapshot must describe the rules of the list");
    }

    /**
     * A batch refresh replaces the list map, so a reader that took the map before
     * the refresh keeps reading the configuration it took.
     */
    @Test
    public void aBatchRefreshReplacesTheListMap() {
        final List<RuleData> before = List.of(tenantRule("t1", 0));
        final List<RuleData> after = List.of(tenantRule("t2", 0));
        final ConcurrentMap<String, List<RuleData>> beforeMap = Maps.newConcurrentMap();
        beforeMap.put(SELECTOR, before);
        final ConcurrentMap<String, List<RuleData>> afterMap = Maps.newConcurrentMap();
        afterMap.put(SELECTOR, after);

        final RuleCacheState state = RuleCacheState.of(beforeMap, Map.of(SELECTOR, RuleSnapshot.of(before)))
                .withAll(Map.of(SELECTOR, RuleSnapshot.of(after)), afterMap);

        assertEquals(idsOf(after), idsOf(state.getRules().get(SELECTOR)));
        assertEquals(idsOf(after), idsOf(state.getSnapshot(SELECTOR).getRules()));
    }

    /**
     * The state that a batch refresh produced keeps the snapshots of the
     * selectors the batch did not mention.
     */
    @Test
    public void aBatchRefreshKeepsTheUnmentionedSnapshots() {
        final RuleSnapshot other = RuleSnapshot.of(List.of(tenantRule("t9", 0)));

        final RuleCacheState state = RuleCacheState.empty()
                .withSnapshot(OTHER_SELECTOR, other)
                .withAll(Map.of(SELECTOR, RuleSnapshot.of(List.of(tenantRule("t1", 0)))),
                        Maps.newConcurrentMap());

        assertSame(other, state.getSnapshot(OTHER_SELECTOR),
                "a selector the batch did not mention must keep its snapshot");
    }

    /**
     * The snapshot map of a state cannot be changed through the state, so a
     * reader cannot corrupt another reader's view.
     */
    @Test
    public void theSnapshotMapCannotBeChangedThroughTheState() {
        final RuleSnapshot snapshot = RuleSnapshot.of(List.of(tenantRule("t1", 0)));
        final RuleCacheState state = RuleCacheState.empty().withSnapshot(SELECTOR, snapshot);

        assertThrows(UnsupportedOperationException.class,
                () -> state.getSnapshot(SELECTOR).getRules().add(tenantRule("t2", 1)),
                "the rule list of a snapshot must not be modifiable");
    }

    /**
     * The index of a snapshot is built on demand, so a state that nobody reads
     * costs nothing.
     */
    @Test
    public void aStateThatNobodyReadsBuildsNoIndex() {
        final RuleSnapshot snapshot = RuleSnapshot.of(List.of(tenantRule("t1", 0)));

        final RuleCacheState state = RuleCacheState.empty().withSnapshot(SELECTOR, snapshot);

        assertFalse(state.getSnapshot(SELECTOR).isIndexBuilt(),
                "installing a snapshot must not build its index");
        assertNotNull(state.getSnapshot(SELECTOR).getIndex());
    }

    private static List<String> idsOf(final List<RuleData> rules) {
        return rules.stream().map(RuleData::getId).collect(Collectors.toList());
    }

    private static RuleData tenantRule(final String tenant, final int sort) {
        final ConditionData header = new ConditionData();
        header.setParamType("header");
        header.setParamName(TENANT_HEADER);
        header.setOperator("=");
        header.setParamValue(tenant);
        final ConditionData path = new ConditionData();
        path.setParamType("uri");
        path.setParamName("/");
        path.setOperator("match");
        path.setParamValue(PATH);
        return RuleData.builder()
                .id(tenant)
                .name(tenant)
                .pluginName("rule-cache-state-test")
                .selectorId(SELECTOR)
                .enabled(true)
                .matchRestful(false)
                .matchMode(MatchModeEnum.AND.getCode())
                .sort(sort)
                .conditionDataList(new ArrayList<>(List.of(header, path)))
                .build();
    }
}

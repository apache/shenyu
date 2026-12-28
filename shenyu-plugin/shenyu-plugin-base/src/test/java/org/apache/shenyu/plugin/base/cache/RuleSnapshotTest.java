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

import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * The tests for {@link RuleSnapshot}.
 *
 * <p>The snapshot carries a rule list and the index built from it. The two must
 * never disagree, and the index must not cost anything until it is asked for.
 */
public final class RuleSnapshotTest {

    private static final String TENANT_HEADER = "X-Tenant";

    private static final String PATH = "/api/orders";

    /**
     * The snapshot the writer published last. The writer replaces it in one write,
     * and a reader takes it once, the way the gateway will once it publishes the
     * snapshots.
     */
    private static volatile RuleSnapshot publishedSnapshot;

    /**
     * A snapshot that is never asked for its index never builds one, so a gateway
     * that does not use the index pays nothing for it.
     */
    @Test
    public void theIndexIsNotBuiltUntilItIsAskedFor() {
        final RuleSnapshot snapshot = RuleSnapshot.of(List.of(tenantRule("t1", 0), tenantRule("t2", 1)));

        assertFalse(snapshot.isIndexBuilt(),
                "a snapshot that nobody asked for must not have built an index");

        final RuleIndex index = snapshot.getIndex();

        assertNotNull(index);
        assertTrue(snapshot.isIndexBuilt(),
                "asking for the index must build it");
    }

    /**
     * The index is built once and kept, so a request that arrives every second
     * does not rebuild it every second.
     */
    @Test
    public void theIndexIsBuiltOnceAndKept() {
        final RuleSnapshot snapshot = RuleSnapshot.of(List.of(tenantRule("t1", 0)));

        final RuleIndex first = snapshot.getIndex();
        final RuleIndex second = snapshot.getIndex();

        assertSame(first, second,
                "the index must be built once and kept");
    }

    /**
     * The index is a pure function of the rule list, so it describes the rules the
     * snapshot carries, not some other configuration.
     */
    @Test
    public void theIndexDescribesTheRulesOfTheSnapshot() {
        final List<RuleData> rules = List.of(tenantRule("t1", 0), tenantRule("t2", 1), pathRule("path-only", 2));
        final RuleSnapshot snapshot = RuleSnapshot.of(rules);

        final RuleIndex index = snapshot.getIndex();

        assertTrue(index.isPartitionable());
        assertEquals("header", index.getParamType());
        assertEquals(TENANT_HEADER, index.getParamName());
        assertEquals(2, index.bucketCount());
        assertEquals(1, index.unpartitionedCount());
        assertEquals(List.of("t1", "path-only"), idsOf(index.candidates("t1")),
                "the candidates must come from the rules the snapshot carries");
    }

    /**
     * The rule list is the one the snapshot was built with, in the same order.
     */
    @Test
    public void theRulesAreTheOnesTheSnapshotWasBuiltWith() {
        final List<RuleData> rules = List.of(tenantRule("t1", 0), pathRule("path-only", 1));

        final RuleSnapshot snapshot = RuleSnapshot.of(rules);

        assertEquals(idsOf(rules), idsOf(snapshot.getRules()),
                "the snapshot must carry the rules it was built with, in order");
    }

    /**
     * The snapshot does not hold on to the caller's list: a caller that changes
     * the list afterwards cannot change the snapshot.
     */
    @Test
    public void theSnapshotIsUnaffectedByALaterChangeToTheCallersList() {
        final List<RuleData> rules = new ArrayList<>(List.of(tenantRule("t1", 0)));
        final RuleSnapshot snapshot = RuleSnapshot.of(rules);

        rules.add(tenantRule("t2", 1));

        assertEquals(1, snapshot.getRules().size(),
                "a change to the caller's list must not reach the snapshot");
        assertEquals(1, snapshot.getIndex().bucketCount(),
                "a change to the caller's list must not reach the index");
        assertEquals(List.of("t1"), idsOf(snapshot.getIndex().candidates("t1")),
                "a change to the caller's list must not reach the index");
    }

    /**
     * An empty rule list is not an error: it produces a snapshot whose index
     * narrows nothing.
     */
    @Test
    public void anEmptyRuleListProducesASnapshotThatNarrowsNothing() {
        final RuleSnapshot snapshot = RuleSnapshot.of(List.of());

        assertTrue(snapshot.getRules().isEmpty());
        assertFalse(snapshot.getIndex().isPartitionable());
        assertTrue(snapshot.getIndex().candidates("anything").isEmpty());
    }

    /**
     * A null rule list is not an error either.
     */
    @Test
    public void aNullRuleListProducesASnapshotThatNarrowsNothing() {
        final RuleSnapshot snapshot = RuleSnapshot.of(null);

        assertTrue(snapshot.getRules().isEmpty());
        assertFalse(snapshot.getIndex().isPartitionable());
        assertTrue(snapshot.getIndex().candidates("anything").isEmpty());
    }

    /**
     * The snapshot and its index are read together, so a reader that takes the
     * snapshot never sees a rule list from one configuration and an index from
     * another.
     *
     * <p>A writer publishes a new snapshot while readers read the old one. A
     * reader that took the old snapshot must still find an index that describes
     * the old rules, and a reader that took the new snapshot must find an index
     * that describes the new ones.</p>
     */
    @Test
    public void aReaderNeverSeesARuleListFromOneConfigurationAndAnIndexFromAnother() throws Exception {
        final RuleSnapshot first = RuleSnapshot.of(List.of(tenantRule("t1", 0), tenantRule("t2", 1)));
        final RuleSnapshot second = RuleSnapshot.of(List.of(tenantRule("t3", 0), tenantRule("t4", 1)));
        publishedSnapshot = first;
        final int rounds = 2_000;
        final CountDownLatch start = new CountDownLatch(1);
        final ExecutorService executor = Executors.newFixedThreadPool(4);
        try {
            final Future<?> writer = executor.submit(() -> {
                await(start);
                for (int round = 0; round < rounds; round++) {
                    // The writer publishes a snapshot whose rules and index belong
                    // together, exactly as the gateway will once it publishes them.
                    final List<RuleData> rules = List.of(
                            tenantRule("w" + round + "-a", 0),
                            tenantRule("w" + round + "-b", 1));
                    final RuleSnapshot published = RuleSnapshot.of(rules);
                    published.getIndex();
                    publishedSnapshot = published;
                }
                // The two configurations the reader knows are published last, so the
                // reader sees them too.
                publishedSnapshot = first;
                publishedSnapshot = second;
            });
            final Future<?> reader = executor.submit(() -> {
                await(start);
                for (int round = 0; round < rounds; round++) {
                    final RuleSnapshot snapshot = publishedSnapshot;
                    assertIndexDescribesItsRules(snapshot);
                }
            });
            start.countDown();
            writer.get(60, TimeUnit.SECONDS);
            reader.get(60, TimeUnit.SECONDS);
        } finally {
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(10, TimeUnit.SECONDS));
        }

        assertIndexDescribesItsRules(first);
        assertIndexDescribesItsRules(second);
    }

    private static void await(final CountDownLatch latch) {
        try {
            latch.await(10, TimeUnit.SECONDS);
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            throw new IllegalStateException(e);
        }
    }

    /**
     * The index of a snapshot must describe exactly the rules the snapshot
     * carries, which is checked by rebuilding the index from those rules and
     * comparing what the two indexes report.
     */
    private static void assertIndexDescribesItsRules(final RuleSnapshot snapshot) {
        assertNotNull(snapshot);
        final RuleIndex index = snapshot.getIndex();
        final RuleIndex rebuilt = RuleIndex.build(snapshot.getRules());

        assertEquals(rebuilt.isPartitionable(), index.isPartitionable(),
                "the index must be partitionable exactly when the rules say so");
        assertEquals(rebuilt.getParamType(), index.getParamType(),
                "the index must key the parameter the rules say");
        assertEquals(rebuilt.getParamName(), index.getParamName(),
                "the index must key the parameter the rules say");
        assertEquals(rebuilt.bucketCount(), index.bucketCount(),
                "the index must have the buckets the rules say");
        assertEquals(rebuilt.unpartitionedCount(), index.unpartitionedCount(),
                "the index must have the unpartitioned rules the rules say");
        assertEquals(idsOf(rebuilt.candidates("t1")), idsOf(index.candidates("t1")),
                "the index must offer the candidates the rules say");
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
        return rule(tenant, sort, MatchModeEnum.AND, List.of(header, pathCondition()));
    }

    private static RuleData pathRule(final String id, final int sort) {
        return rule(id, sort, MatchModeEnum.AND, List.of(pathCondition()));
    }

    private static ConditionData pathCondition() {
        final ConditionData path = new ConditionData();
        path.setParamType("uri");
        path.setParamName("/");
        path.setOperator("match");
        path.setParamValue(PATH);
        return path;
    }

    private static RuleData rule(final String id, final int sort, final MatchModeEnum mode,
                                 final List<ConditionData> conditions) {
        return RuleData.builder()
                .id(id)
                .name(id)
                .pluginName("rule-snapshot-test")
                .selectorId("selector-0")
                .enabled(true)
                .matchRestful(false)
                .matchMode(mode.getCode())
                .sort(sort)
                .conditionDataList(new ArrayList<>(conditions))
                .build();
    }
}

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

import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.lang.reflect.Method;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for the configuration generation and the batch removal cascade.
 *
 * <p>The generation isolates derived match results from configuration changes. A
 * request reads the generation once and puts it into every match cache key it
 * writes, so a result computed against a configuration that has since been replaced
 * is never read again.</p>
 *
 * <p>The batch removal cascade removes the child rules of the selectors that leave
 * the configuration. A rule left behind would still be matched for its selector id,
 * even though the selector no longer exists.</p>
 */
public final class MatchCacheGenerationTest {

    private static final String PLUGIN_NAME = "MOCK_PLUGIN";

    private static final String SELECTOR_ID = "MOCK_SELECTOR_ID";

    private static final String RULE_ID = "MOCK_RULE_ID";

    private final BaseDataCache cache = BaseDataCache.getInstance();

    @BeforeEach
    public void setUp() {
        cache.cleanPluginData();
        cache.cleanSelectorData();
        cache.cleanRuleData();
    }

    @AfterEach
    public void tearDown() {
        cache.cleanPluginData();
        cache.cleanSelectorData();
        cache.cleanRuleData();
        MatchDataCache.getInstance().cleanRuleDataData();
    }

    /**
     * A configuration change moves the generation.
     */
    @Test
    public void testGenerationMovesOnEveryConfigurationChange() {
        final long before = cache.getVersion();

        cache.cachePluginData(pluginData());

        assertTrue(cache.getVersion() > before,
                "caching a plugin must move the configuration generation");
    }

    /**
     * The generation moves when a selector is cached, removed and refreshed.
     */
    @Test
    public void testGenerationMovesOnSelectorChanges() {
        cache.cacheSelectData(selectorData());

        final long afterCache = cache.getVersion();
        cache.removeSelectData(selectorData());
        assertTrue(cache.getVersion() > afterCache,
                "removing a selector must move the configuration generation");

        final long afterRemove = cache.getVersion();
        cache.refreshSelectorData(List.of(selectorData()));
        assertTrue(cache.getVersion() > afterRemove,
                "refreshing a selector must move the configuration generation");
    }

    /**
     * The generation moves when a rule is cached, removed and refreshed.
     */
    @Test
    public void testGenerationMovesOnRuleChanges() {
        cache.cacheRuleData(ruleData());

        final long afterCache = cache.getVersion();
        cache.removeRuleData(ruleData());
        assertTrue(cache.getVersion() > afterCache,
                "removing a rule must move the configuration generation");

        final long afterRemove = cache.getVersion();
        cache.refreshRuleData(List.of(ruleData()));
        assertTrue(cache.getVersion() > afterRemove,
                "refreshing a rule must move the configuration generation");
    }

    /**
     * An authoritative selector snapshot that removes every row must also remove the
     * child rules of the removed selectors.
     *
     * <p>This is the batch path. It bypasses the per-selector removal, so without a
     * cascade of its own the rules of a removed selector stay in the cache and are
     * still matched for the id of a selector that no longer exists.</p>
     */
    @Test
    public void testAuthoritativeEmptySelectorSnapshotRemovesTheChildRules() {
        cache.cacheSelectData(selectorData());
        cache.cacheRuleData(ruleData());
        assertNotNull(cache.obtainRuleData(SELECTOR_ID), "the rule must be cached before the snapshot");

        removeSelectDataBatch(List.of(selectorData()));

        assertNull(cache.obtainRuleData(SELECTOR_ID),
                "the child rules of a removed selector must not survive the batch removal");
    }

    /**
     * The same snapshot must move the generation, so that a match result computed
     * against the previous configuration cannot be read as if it had been computed
     * against the current one.
     */
    @Test
    public void testAuthoritativeEmptySelectorSnapshotMovesTheGeneration() {
        cache.cacheSelectData(selectorData());
        cache.cacheRuleData(ruleData());

        final long before = cache.getVersion();
        removeSelectDataBatch(List.of(selectorData()));

        assertTrue(cache.getVersion() > before,
                "the batch removal must move the configuration generation");
    }

    /**
     * A batch that carries no usable row still moves the generation, because the
     * caller asked for a removal.
     */
    @Test
    public void testBatchRemovalMovesTheGenerationEvenWithoutAUsableRow() {
        cache.cacheSelectData(selectorData());

        final long before = cache.getVersion();
        removeSelectDataBatch(List.of(new SelectorData()));

        assertTrue(cache.getVersion() > before,
                "the batch removal must move the configuration generation");
    }

    /**
     * A match cache entry written under one generation must not be readable under the
     * next one.
     *
     * <p>This is the property the generation exists for: a request that finished on
     * the previous configuration must not publish a result that a later request
     * reads.</p>
     */
    @Test
    public void testAMatchCacheEntryIsNotReadableUnderTheNextGeneration() {
        final String path = "/api/orders";
        MatchDataCache.getInstance().cacheRuleData(SELECTOR_ID, path, ruleData(), 8, 128, 60000L);
        assertNotNull(MatchDataCache.getInstance().obtainRuleData(PLUGIN_NAME, SELECTOR_ID, path),
                "the entry must be readable under the generation it was written in");

        cache.cacheSelectData(selectorData());

        assertNull(MatchDataCache.getInstance().obtainRuleData(PLUGIN_NAME, SELECTOR_ID, path + ":1"),
                "an entry written under an older generation must not be readable under the next one");
    }

    /**
     * Removing a selector by plugin name removes the child rules of the selectors
     * that go with it.
     */
    @Test
    public void testRemovingASelectorByPluginNameRemovesTheChildRules() {
        cache.cacheSelectData(selectorData());
        cache.cacheRuleData(ruleData());

        cache.removeSelectDataByPluginName(PLUGIN_NAME);

        assertNull(cache.obtainRuleData(SELECTOR_ID),
                "the child rules of a removed selector must not survive");
    }

    /**
     * Removing a single selector removes the child rules of that selector.
     */
    @Test
    public void testRemovingASingleSelectorRemovesTheChildRules() {
        cache.cacheSelectData(selectorData());
        cache.cacheRuleData(ruleData());

        cache.removeSelectData(selectorData());

        assertNull(cache.obtainRuleData(SELECTOR_ID),
                "the child rules of a removed selector must not survive");
    }

    /**
     * Removing a rule whose selector id is blank sweeps every selector bucket, so a
     * dangling rule does not stay cached under an arbitrary selector.
     *
     * <p>The sweep looks for the rule's own id in every bucket. A rule of another id
     * stays where it is.</p>
     */
    @Test
    public void testRemovingADanglingRuleSweepsEveryBucket() {
        final RuleData dangling = ruleData();
        dangling.setId("DANGLING_RULE_ID");
        dangling.setSelectorId("");
        cache.cacheRuleData(dangling);
        assertNotNull(cache.obtainRuleData(""), "the dangling rule must be cached before the removal");

        cache.removeRuleData(dangling);

        assertNull(cache.obtainRuleData(""),
                "removing a dangling rule must sweep every selector bucket");
    }

    /**
     * A refresh of one plugin must not remove the rules of another plugin.
     */
    @Test
    public void testARefreshOfOnePluginKeepsTheOtherGroups() {
        cache.cacheSelectData(selectorData());
        cache.cacheRuleData(ruleData());

        cache.refreshPluginData(List.of(pluginData()));

        assertNotNull(cache.obtainRuleData(SELECTOR_ID),
                "a plugin refresh must not remove the rules of another group");
    }

    /**
     * The generation must not lose an increment when several writers change the
     * configuration at the same time.
     *
     * <p>The configuration writes are not serialized against each other, so a
     * read-modify-write on a plain counter can lose an increment. A lost increment
     * means two different configuration states share one generation, which breaks
     * the isolation the generation exists for.</p>
     */
    @Test
    public void testTheGenerationDoesNotLoseAnIncrementUnderConcurrentWrites() throws InterruptedException {
        final int writers = 8;
        final int writesPerWriter = 200;
        final long before = cache.getVersion();
        final CountDownLatch start = new CountDownLatch(1);
        final CountDownLatch done = new CountDownLatch(writers);
        final ExecutorService pool = Executors.newFixedThreadPool(writers);
        try {
            for (int writer = 0; writer < writers; writer++) {
                final int index = writer;
                pool.submit(() -> {
                    try {
                        start.await();
                        for (int write = 0; write < writesPerWriter; write++) {
                            cache.cachePluginData(pluginData("PLUGIN_" + index + "_" + write));
                        }
                    } catch (InterruptedException e) {
                        Thread.currentThread().interrupt();
                    } finally {
                        done.countDown();
                    }
                });
            }
            start.countDown();
            assertTrue(done.await(30, TimeUnit.SECONDS), "the concurrent writers must finish");
        } finally {
            pool.shutdownNow();
        }
        final long expected = before + (long) writers * writesPerWriter;
        assertEquals(expected, cache.getVersion(),
                "every configuration change must move the generation, even under concurrent writes");
    }

    /**
     * Calls the package-private batch removal, which is not part of the public API.
     *
     * @param selectors the selectors to remove
     */
    private void removeSelectDataBatch(final List<SelectorData> selectors) {
        try {
            final Method method = BaseDataCache.class.getDeclaredMethod("removeSelectDataBatch", List.class);
            method.setAccessible(true);
            method.invoke(cache, selectors);
        } catch (ReflectiveOperationException e) {
            throw new IllegalStateException(e);
        }
    }

    private PluginData pluginData() {
        return pluginData(PLUGIN_NAME);
    }

    private PluginData pluginData(final String name) {
        return PluginData.builder()
                .name(name)
                .enabled(true)
                .role("Proxy")
                .build();
    }

    private SelectorData selectorData() {
        return SelectorData.builder()
                .id(SELECTOR_ID)
                .name(SELECTOR_ID)
                .pluginName(PLUGIN_NAME)
                .enabled(true)
                .type(0)
                .matchMode(0)
                .sort(0)
                .conditionList(List.of())
                .build();
    }

    private RuleData ruleData() {
        return RuleData.builder()
                .id(RULE_ID)
                .name(RULE_ID)
                .pluginName(PLUGIN_NAME)
                .selectorId(SELECTOR_ID)
                .enabled(true)
                .matchMode(0)
                .sort(0)
                .conditionDataList(List.of())
                .build();
    }
}

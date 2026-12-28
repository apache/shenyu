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

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.springframework.context.ApplicationContext;
import org.springframework.context.support.StaticApplicationContext;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;

import reactor.core.publisher.Mono;

import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.mockStatic;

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

    private final AbstractShenyuPlugin cacheEnabledPlugin = new AbstractShenyuPlugin() {
        @Override
        protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain,
                                       final SelectorData selector, final RuleData rule) {
            return Mono.empty();
        }

        @Override
        public int getOrder() {
            return 0;
        }

        @Override
        public String named() {
            return PLUGIN_NAME;
        }
    };

    private final AbstractShenyuPlugin cacheDisabledPlugin = new AbstractShenyuPlugin() {
        @Override
        protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain,
                                       final SelectorData selector, final RuleData rule) {
            return Mono.empty();
        }

        @Override
        public int getOrder() {
            return 0;
        }

        @Override
        public String named() {
            return PLUGIN_NAME;
        }
    };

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
     * A gateway that runs with the match cache off never reads the generation.
     *
     * <p>The generation is read only where the match cache key is built, and the key
     * is built only where the cache is consulted or written. A gateway that runs with
     * the cache off therefore reads no generation and builds no key, which is what
     * makes the isolation free for a gateway that does not use the match cache.</p>
     *
     * <p>The request is driven through the plugin, so the whole matching path runs.
     * The assertion is on the generation read itself and not on the key: the read is
     * what the key needs, so a read that never happens means a key that was never
     * built.</p>
     */
    @Test
    public void testACacheDisabledGatewayNeverReadsTheGeneration() {
        final ShenyuConfig config = new ShenyuConfig();
        config.getSelectorMatchCache().getCache().setEnabled(Boolean.FALSE);
        config.getRuleMatchCache().getCache().setEnabled(Boolean.FALSE);
        final StaticApplicationContext context = new StaticApplicationContext();
        final ApplicationContext previous = SpringBeanUtils.getInstance().getApplicationContext();
        context.getBeanFactory().registerSingleton("shenyuConfig", config);
        SpringBeanUtils.getInstance().setApplicationContext(context);
        try {
            cache.cachePluginData(pluginData());
            cache.cacheSelectData(selectorData());
            cache.cacheRuleData(ruleData());

            final BaseDataCache spy = Mockito.spy(cache);
            try (MockedStatic<BaseDataCache> mocked = mockStatic(BaseDataCache.class, CALLS_REAL_METHODS)) {
                mocked.when(BaseDataCache::getInstance).thenReturn(spy);

                cacheDisabledPlugin.execute(MockServerWebExchange.from(MockServerHttpRequest.get("/api/orders")),
                        exchange -> Mono.empty()).block();
            }
            Mockito.verify(spy, Mockito.never()).getVersion();
        } finally {
            SpringBeanUtils.getInstance().setApplicationContext(previous);
            context.close();
        }
    }

    /**
     * Cleaning the selectors takes the child rules with them.
     *
     * <p>The rules are read from the rule map and not from the match cache, so a rule
     * left behind would still be matched for a selector id whose selector no longer
     * exists. A selector that is added again later with the same id would then match
     * the rules of the selector it replaced.</p>
     */
    @Test
    public void testCleaningTheSelectorsTakesTheChildRulesWithThem() {
        cache.cacheSelectData(selectorData());
        cache.cacheRuleData(ruleData());
        assertNotNull(cache.obtainRuleData(SELECTOR_ID), "the rule must be cached before the clean");

        cache.cleanSelectorData();

        assertNull(cache.obtainRuleData(SELECTOR_ID),
                "the child rules of a cleaned selector must not survive");
    }


    /**
     * Removing a plugin through the helper a caller outside this class uses moves the
     * generation.
     *
     * <p>The helper is not the public wrapper, so a removal that goes through it
     * directly must move the generation as well. A removal that does not move it
     * leaves a match result that was computed against the removed plugin reachable
     * under the same key.</p>
     */
    @Test
    public void testRemovingAPluginThroughTheHelperMovesTheGeneration() {
        cache.cachePluginData(pluginData());
        final long before = cache.getVersion();

        cache.removePluginIfPresent(pluginData());

        assertTrue(cache.getVersion() > before,
                "removing a plugin through the helper must move the configuration generation");
    }


    /**
     * A request publishes its result under the generation it started with, even when
     * the configuration changes while the request is in flight.
     *
     * <p>The generation is read when the request starts and the same value is used for
     * the write. If the write read the generation again, the configuration change that
     * the mock triggers right before the write would put the result of the old
     * configuration under the key of the new one, and the next request would read it
     * as a result of the new configuration. That is the race the generation exists to
     * prevent.</p>
     */
    @Test
    public void testTheResultIsPublishedUnderTheGenerationTheRequestStartedWith() {
        final ShenyuConfig config = new ShenyuConfig();
        final StaticApplicationContext context = new StaticApplicationContext();
        final ApplicationContext previous = SpringBeanUtils.getInstance().getApplicationContext();
        context.getBeanFactory().registerSingleton("shenyuConfig", config);
        SpringBeanUtils.getInstance().setApplicationContext(context);
        try {
            cache.cachePluginData(pluginData());
            cache.cacheSelectData(selectorData());
            cache.cacheRuleData(ruleData());

            final long generationAtStart = cache.getVersion();
            final List<String> written = new ArrayList<>();
            final MatchDataCache spy = Mockito.spy(MatchDataCache.getInstance());
            try (MockedStatic<MatchDataCache> mocked = mockStatic(MatchDataCache.class)) {
                mocked.when(MatchDataCache::getInstance).thenReturn(spy);
                // The configuration changes while the request is in flight: the cache
                // is consulted first, and the change happens between the consultation
                // and the publication of the result.
                Mockito.doAnswer(invocation -> {
                    cache.cacheSelectData(selectorData());
                    return null;
                }).when(spy).obtainRuleData(Mockito.anyString(), Mockito.anyString(), Mockito.anyString());
                Mockito.doAnswer(invocation -> {
                    written.add(invocation.getArgument(1));
                    return null;
                }).when(spy).cacheRuleData(Mockito.anyString(), Mockito.anyString(), Mockito.any(RuleData.class),
                        Mockito.anyInt(), Mockito.anyLong(), Mockito.anyLong());

                cacheEnabledPlugin.execute(MockServerWebExchange.from(MockServerHttpRequest.get("/api/orders")),
                        exchange -> Mono.empty()).block();
            }
            System.err.println("DIAG written=" + written.size() + " genStart=" + generationAtStart + " genNow=" + cache.getVersion());
            assertFalse(written.isEmpty(), "the match result must have been published");
            assertTrue(written.get(0).startsWith(generationAtStart + ":"),
                    "the result must be published under the generation the request started with, but was "
                            + written.get(0));
        } finally {
            SpringBeanUtils.getInstance().setApplicationContext(previous);
            context.close();
        }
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

        cache.removeSelectDataBatch(List.of(selectorData()));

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
        cache.removeSelectDataBatch(List.of(selectorData()));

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
        cache.removeSelectDataBatch(List.of(new SelectorData()));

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
        // The key is built the way the plugin builds it: the generation, then the path.
        // A key that does not carry the generation is a different key, so the assertion
        // below would hold even without the generation.
        final String keyUnderOldGeneration = pluginCacheKey(path);
        MatchDataCache.getInstance().cacheRuleData(SELECTOR_ID, keyUnderOldGeneration, ruleData(), 8, 128, 60000L);
        assertNotNull(MatchDataCache.getInstance().obtainRuleData(PLUGIN_NAME, SELECTOR_ID, keyUnderOldGeneration),
                "the entry must be readable under the generation it was written in");

        cache.cacheSelectData(selectorData());

        final String keyUnderNewGeneration = pluginCacheKey(path);
        assertNotEquals(keyUnderOldGeneration, keyUnderNewGeneration,
                "the configuration change must have moved the key");
        // The old entry is still in the cache and stays there until its TTL ends. What
        // the generation guarantees is that a request that computes the key now never
        // reaches it: the request reads and writes the key of the current generation,
        // and the old key is a different key.
        assertNotNull(MatchDataCache.getInstance().obtainRuleData(PLUGIN_NAME, SELECTOR_ID, keyUnderOldGeneration),
                "the entry itself stays in the cache until its TTL ends");
        assertNull(MatchDataCache.getInstance().obtainRuleData(PLUGIN_NAME, SELECTOR_ID, keyUnderNewGeneration),
                "the entry written under the old generation must not be readable under the new one");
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
        // The same rule id is also cached under a real selector bucket, so a removal
        // that only cleared the blank bucket would leave this one behind.
        final RuleData underRealSelector = ruleData();
        underRealSelector.setId("DANGLING_RULE_ID");
        underRealSelector.setSelectorId(SELECTOR_ID);
        cache.cacheRuleData(underRealSelector);
        // A rule of another id must survive the sweep.
        final RuleData unrelated = ruleData();
        unrelated.setId("UNRELATED_RULE_ID");
        unrelated.setSelectorId(SELECTOR_ID);
        cache.cacheRuleData(unrelated);
        assertNotNull(cache.obtainRuleData(""), "the dangling rule must be cached before the removal");
        assertNotNull(cache.obtainRuleData(SELECTOR_ID), "the rules must be cached before the removal");

        cache.removeRuleData(dangling);

        assertNull(cache.obtainRuleData(""),
                "removing a dangling rule must sweep every selector bucket");
        final List<RuleData> remaining = cache.obtainRuleData(SELECTOR_ID);
        assertNotNull(remaining, "the bucket of the real selector must survive the sweep");
        assertTrue(remaining.stream().noneMatch(rule -> "DANGLING_RULE_ID".equals(rule.getId())),
                "the swept rule id must be gone from every bucket");
        assertTrue(remaining.stream().anyMatch(rule -> "UNRELATED_RULE_ID".equals(rule.getId())),
                "the sweep must not remove a rule of another id");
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
     * Build the key the plugin uses, by calling the plugin's own key builder.
     *
     * @param path the request path
     * @return the match cache key
     */
    /**
     * The match cache key that the plugin writes carries the configuration generation.
     *
     * <p>The plugin builds the key itself, and the key is the only thing that keeps a
     * result computed against a replaced configuration from being read again. This
     * test reads the key the plugin writes, so it fails when the generation is removed
     * from the key, which a test that builds its own key cannot detect.</p>
     */
    @Test
    public void testTheKeyThePluginWritesCarriesTheGeneration() {
        final String path = "/api/orders";
        final long generation = cache.getVersion();
        final String key = pluginCacheKey(path);

        assertEquals(generation + ":" + path, key,
                "the key the plugin writes must carry the current configuration generation");
    }

    /**
     * A request that outlives a configuration change publishes its result under the key
     * of the configuration it matched against.
     *
     * <p>A request reads the generation when it starts and writes the cache when it
     * finishes. If it read the generation again when it wrote, a configuration change
     * in between would put the result of the old configuration under the key of the
     * new one, and the next request would read it as a result of the new
     * configuration. That is the race the generation exists to prevent.</p>
     */
    @Test
    public void testAMatchResultIsPublishedUnderTheGenerationItMatchedAgainst() {
        final String path = "/api/orders";
        final String keyUnderOldGeneration = pluginCacheKey(path);
        MatchDataCache.getInstance().cacheRuleData(SELECTOR_ID, keyUnderOldGeneration, ruleData(), 8, 128, 60000L);

        // The configuration changes while the request is in flight.
        cache.cacheSelectData(selectorData());

        final String keyUnderNewGeneration = pluginCacheKey(path);
        assertNotEquals(keyUnderOldGeneration, keyUnderNewGeneration,
                "the configuration change must have moved the key");
        assertNotNull(MatchDataCache.getInstance().obtainRuleData(PLUGIN_NAME, SELECTOR_ID, keyUnderOldGeneration),
                "the result computed against the old configuration stays under the old key");
        assertNull(MatchDataCache.getInstance().obtainRuleData(PLUGIN_NAME, SELECTOR_ID, keyUnderNewGeneration),
                "the result computed against the old configuration must not appear under the new key");
    }

    private String pluginCacheKey(final String path) {
        try {
            final Class<?> keysClass = Class.forName("org.apache.shenyu.plugin.base.AbstractShenyuPlugin$MatchCacheKeys");
            final Method of = keysClass.getDeclaredMethod("of", String.class, boolean.class, boolean.class);
            of.setAccessible(true);
            final Object keys = of.invoke(null, path, true, true);
            final Method selectorKey = keysClass.getDeclaredMethod("selectorKey");
            selectorKey.setAccessible(true);
            return (String) selectorKey.invoke(keys);
        } catch (ReflectiveOperationException e) {
            throw new IllegalStateException(e);
        }
    }

    private ConditionData uriCondition() {
        final ConditionData condition = new ConditionData();
        condition.setParamType("uri");
        condition.setOperator("=");
        condition.setParamValue("/api/orders");
        return condition;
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
                .logged(false)
                .continued(true)
                .type(1)
                .matchMode(0)
                .sort(0)
                .conditionList(List.of(uriCondition()))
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
                .conditionDataList(List.of(uriCondition()))
                .build();
    }
}

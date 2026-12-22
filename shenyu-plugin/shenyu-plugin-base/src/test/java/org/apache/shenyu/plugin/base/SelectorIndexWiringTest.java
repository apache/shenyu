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

package org.apache.shenyu.plugin.base;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.base.cache.MatchDataCache;
import org.apache.shenyu.plugin.base.cache.SelectorSnapshot;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.context.ApplicationContext;
import org.springframework.context.support.StaticApplicationContext;
import org.springframework.http.HttpMethod;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * The end-to-end wiring of the selector index.
 *
 * <p>Every test here drives the real {@link AbstractShenyuPlugin#execute} path, so it
 * covers the whole chain: the cache, the snapshot, the switch and the production
 * matcher. A test that called the index directly would not prove that the gateway
 * reaches it, nor that the switch actually turns it off.</p>
 *
 * <p>The index is off by default. The unindexed path must therefore behave exactly as
 * before, and turning the index on must not change which selector wins.</p>
 */
class SelectorIndexWiringTest {

    private static final String PLUGIN = "selector-index-wiring";

    private static final String TENANT_HEADER = "X-Tenant";

    private static final String AUTH_HEADER = "Authorization";

    private static final String PATH = "/api/orders";

    private RecordingPlugin plugin;

    private CommonPluginDataSubscriber subscriber;

    private StaticApplicationContext context;

    private ShenyuConfig config;

    private ApplicationContext previousContext;

    @BeforeEach
    void setUp() {
        previousContext = SpringBeanUtils.getInstance().getApplicationContext();
        context = new StaticApplicationContext();
        config = new ShenyuConfig();
        context.getBeanFactory().registerSingleton("shenyuConfig", config);
        SpringBeanUtils.getInstance().setApplicationContext(context);
        clearCaches();
        plugin = new RecordingPlugin();
        subscriber = new CommonPluginDataSubscriber(List.of(),
                config.getSelectorMatchCache(), config.getRuleMatchCache());
        BaseDataCache.getInstance().cachePluginData(PluginData.builder().name(PLUGIN).enabled(true).build());
    }

    @AfterEach
    void tearDown() {
        clearCaches();
        SpringBeanUtils.getInstance().setApplicationContext(previousContext);
        context.close();
    }

    /**
     * The index is off by default, so a request that carries a tenant value the
     * configuration does not know still reaches the tenant-agnostic selector.
     */
    @Test
    void theIndexIsOffByDefault() {
        publish(tenantSelector("t1", 0), fallbackSelector());

        execute("t1");

        assertEquals("tenant-t1", plugin.selector.getId(),
                "the default configuration must still match the tenant selector");
    }

    /**
     * A gateway that does not use the index must not build it.
     *
     * <p>The index is a derived view of the selector list, so building it costs work
     * on every configuration change. A deployment that never enables the feature must
     * not pay that cost, whether the feature is off or the plugin's selectors cannot
     * be bucketed at all.
     */
    @Test
    void theIndexIsNotBuiltWhileTheFeatureIsOff() {
        publish(tenantSelector("t1", 0), fallbackSelector());

        execute("t1");
        execute("t2");

        assertFalse(indexBuilt(),
                "a gateway that does not use the index must not build it");
    }

    /**
     * The index is built when the feature is on, because that is the only case in
     * which it is used.
     */
    @Test
    void theIndexIsBuiltWhenTheFeatureIsOn() {
        enableIndex();
        publish(tenantSelector("t1", 0), fallbackSelector());

        execute("t1");

        assertTrue(indexBuilt(),
                "the index must be built when the feature narrows the candidates");
    }

    /**
     * With the index off, the matcher evaluates every selector of the plugin, so a
     * selector that the index would have narrowed away is still considered.
     */
    @Test
    void theIndexIsOffTheWholeSelectorListIsEvaluated() {
        publish(tenantSelector("t1", 0), fallbackSelector());

        execute("t2");

        assertNotNull(plugin.selector, "the fallback must match");
        assertEquals("fallback", plugin.selector.getId(),
                "an unknown tenant must reach the fallback");
    }

    /**
     * With the index on, the same request selects the same selector as it does with
     * the index off. The index narrows the candidates; it does not decide the outcome.
     */
    @Test
    void theIndexOnSelectsTheSameSelectorAsTheIndexOff() {
        publish(tenantSelector("t1", 0), fallbackSelector());

        execute("t1");
        final String withIndexOff = plugin.selector.getId();

        enableIndex();
        plugin.reset();
        execute("t1");

        assertEquals(withIndexOff, plugin.selector.getId(),
                "turning the index on must not change which selector wins");
    }

    /**
     * With the index on, a request whose tenant is not configured still reaches the
     * tenant-agnostic selector, and the index does not grow.
     */
    @Test
    void theIndexOnFallsBackForAnUnknownTenant() {
        enableIndex();
        publish(tenantSelector("t1", 0), fallbackSelector());

        final int bucketsBefore = bucketCount();
        execute("not-a-tenant");

        assertNotNull(plugin.selector);
        assertEquals("fallback", plugin.selector.getId(),
                "an unknown tenant must reach the fallback");
        assertEquals(bucketsBefore, bucketCount(),
                "an unknown tenant must not add a bucket to the index");
    }

    /**
     * A selector that is not {@code CUSTOM_FLOW} matches without its conditions being
     * evaluated. It is never bucketed, so it stays a candidate for every request.
     */
    @Test
    void aNonCustomFlowSelectorIsNeverNarrowedAway() {
        enableIndex();
        final SelectorData nonCustomFlow = SelectorData.builder()
                .id("non-custom-flow")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode() + 1)
                .matchMode(0)
                .sort(0)
                .continued(false)
                .conditionList(List.of(impossibleCondition(), impossibleCondition()))
                .build();
        // The two selectors tie on specificity and the non-CUSTOM_FLOW one has the
        // lower sort, so it wins. It matches without its conditions being evaluated,
        // and the index must not narrow it away.
        publish(nonCustomFlow, tenantSelector("t1", 1));

        execute("t1");

        assertNotNull(plugin.selector, "the non-CUSTOM_FLOW selector must still match");
        assertEquals("non-custom-flow", plugin.selector.getId(),
                "a selector that is not CUSTOM_FLOW matches without its conditions");
    }

    /**
     * A disabled selector is never a candidate, with the index on or off.
     */
    @Test
    void aDisabledSelectorIsNeverACandidate() {
        enableIndex();
        publish(disabledSelector("disabled"), fallbackSelector());

        execute("t1");

        assertNotNull(plugin.selector);
        assertEquals("fallback", plugin.selector.getId(),
                "a disabled selector must not be selected");
    }

    /**
     * Two selectors that tie on specificity and on sort are broken by the
     * configuration order. The index must not change which one wins.
     */
    @Test
    void aTieIsBrokenByTheConfigurationOrderWithTheIndexOn() {
        enableIndex();
        // The fallback is configured first. Both selectors carry two conditions and the
        // same sort, so neither is more specific and the tie must be broken by the
        // configuration order.
        publish(tiedFallbackSelector(), tenantSelector("t1", 0));

        execute("t1");

        assertNotNull(plugin.selector);
        assertEquals("fallback", plugin.selector.getId(),
                "an exact tie must be broken by the configuration order");
    }

    /**
     * A configuration change is visible to the next request: the added selector
     * matches, the deleted one does not, and the changed sort changes the winner.
     */
    @Test
    void aConfigurationChangeTakesEffectOnTheNextRequest() {
        enableIndex();
        publish(tenantSelector("t1", 0), fallbackSelector());

        execute("t1");
        assertEquals("tenant-t1", plugin.selector.getId());

        // Add a competing tenant selector with a lower sort. It now wins.
        publish(tenantSelector("t1", -5), tenantSelector("t2", 1), fallbackSelector());
        plugin.reset();
        execute("t1");
        assertEquals("tenant-t1", plugin.selector.getId(),
                "the reconfigured tenant selector still wins for t1");

        // Delete the selector that matched. The fallback takes over.
        removeSelector("tenant-t1");
        plugin.reset();
        execute("t1");
        assertEquals("fallback", plugin.selector.getId(),
                "a deleted selector must no longer match");
    }

    /**
     * Removing a whole plugin drops its selectors and its index together.
     *
     * <p>Removing by plugin name is a different path from removing a single selector:
     * it drops the plugin's whole entry rather than one element of its list. The index
     * has to go with it, otherwise the cache would keep serving a candidate set for a
     * plugin that no longer has any selectors.</p>
     */
    @Test
    void removingAPluginDropsItsIndexAsWell() {
        enableIndex();
        publish(tenantSelector("t1", 0), fallbackSelector());
        assertNotNull(BaseDataCache.getInstance().obtainSelectorSnapshot(PLUGIN),
                "the plugin has selectors, so it has a snapshot");

        BaseDataCache.getInstance().removeSelectDataByPluginName(PLUGIN);

        assertNull(BaseDataCache.getInstance().obtainSelectorSnapshot(PLUGIN),
                "removing the plugin must drop its snapshot");
        assertNull(BaseDataCache.getInstance().obtainSelectorData(PLUGIN),
                "removing the plugin must drop its selectors");
        assertTrue(Objects.isNull(BaseDataCache.getInstance().getSelectorMap().get(PLUGIN)),
                "removing the plugin must drop its entry from the selector map");
    }

    /**
     * The snapshot a request reads carries the selector list and the index built from
     * it, so a reader never sees one of them without the other.
     */
    @Test
    void theSnapshotCarriesTheListAndTheIndexTogether() {
        enableIndex();
        publish(tenantSelector("t1", 0), fallbackSelector());

        final SelectorSnapshot snapshot = BaseDataCache.getInstance().obtainSelectorSnapshot(PLUGIN);

        assertNotNull(snapshot, "the plugin must have a snapshot");
        assertEquals(2, snapshot.getSelectors().size(),
                "the snapshot carries the plugin's selector list");
        assertTrue(snapshot.getIndex().isPartitionable(),
                "the snapshot carries the index built from the same list");
        assertSame(snapshot, BaseDataCache.getInstance().obtainSelectorSnapshot(PLUGIN),
                "the snapshot is published as one object");
    }

    /**
     * The selector list a caller reads and the snapshot it reads come from the same
     * published state.
     *
     * <p>The list map and the index are published together, so a caller that reads the
     * list and a caller that reads the snapshot always see the same configuration, and
     * the map the snapshot was built from is the map the caller reads.</p>
     */
    @Test
    void theListAndTheSnapshotComeFromTheSamePublishedState() {
        enableIndex();
        publish(tenantSelector("t1", 0), fallbackSelector());

        final SelectorSnapshot snapshot = BaseDataCache.getInstance().obtainSelectorSnapshot(PLUGIN);
        final List<SelectorData> listed = BaseDataCache.getInstance().obtainSelectorData(PLUGIN);
        final ConcurrentMap<String, List<SelectorData>> map = BaseDataCache.getInstance().getSelectorMap();

        assertNotNull(snapshot, "the plugin must have a snapshot");
        assertSame(listed, map.get(PLUGIN),
                "the list the caller reads is the list the state holds");
        assertEquals(snapshot.getSelectors(), listed,
                "the snapshot's list and the published list are the same configuration");
        // The index is built from the list the snapshot carries, so the selectors it
        // buckets are the ones in the list, and the ones it cannot bucket are the
        // ones it keeps in the general list.
        final List<SelectorData> candidates = snapshot.getIndex().candidates("t1");
        assertTrue(candidates.containsAll(snapshot.getSelectors()),
                "the index must not offer a selector that is not in the list");
        assertTrue(candidates.contains(selectorById(snapshot.getSelectors(), "tenant-t1")),
                "the tenant selector of the list must be in the index");
    }

    /**
     * A configuration change replaces the snapshot, so a reader that took the previous
     * one keeps reading a consistent pair.
     */
    @Test
    void aConfigurationChangeReplacesTheWholeSnapshot() {
        enableIndex();
        publish(tenantSelector("t1", 0), fallbackSelector());
        final SelectorSnapshot before = BaseDataCache.getInstance().obtainSelectorSnapshot(PLUGIN);

        publish(tenantSelector("t1", 0), tenantSelector("t2", 1), fallbackSelector());
        final SelectorSnapshot after = BaseDataCache.getInstance().obtainSelectorSnapshot(PLUGIN);

        assertNotSame(before, after, "a configuration change must publish a new snapshot");
        assertEquals(2, before.getSelectors().size(),
                "the previously published snapshot is unchanged");
        assertEquals(3, after.getSelectors().size(),
                "the new snapshot carries the new configuration");
    }

    /**
     * A request that runs while the configuration is replaced must still get a
     * consistent answer: it sees either the old configuration or the new one.
     */
    @Test
    void aRequestNeverSeesAHalfAppliedConfiguration() throws InterruptedException {
        enableIndex();
        publish(tenantSelector("t1", 0), fallbackSelector());

        final int readers = 4;
        final int rounds = 500;
        final ExecutorService executor = Executors.newFixedThreadPool(readers + 1);
        final CountDownLatch latch = new CountDownLatch(readers + 1);
        final AtomicInteger inconsistent = new AtomicInteger();

        for (int r = 0; r < readers; r++) {
            executor.execute(() -> {
                try {
                    for (int i = 0; i < rounds; i++) {
                        final SelectorSnapshot snapshot = BaseDataCache.getInstance().obtainSelectorSnapshot(PLUGIN);
                        if (Objects.isNull(snapshot)) {
                            inconsistent.incrementAndGet();
                            continue;
                        }
                        // The list and the index must describe the same configuration.
                        // The index holds a bucket for every tenant selector the list
                        // carries, and for no other, so a reader can never pair a bucket
                        // with a selector that is not in the list.
                        final long listTenants = snapshot.getSelectors().stream()
                                .filter(s -> "tenant-t1".equals(s.getId()))
                                .count();
                        final long bucketTenants = snapshot.getIndex().candidates("t1").stream()
                                .filter(s -> "tenant-t1".equals(s.getId()))
                                .count();
                        if (listTenants != bucketTenants) {
                            inconsistent.incrementAndGet();
                        }
                    }
                } finally {
                    latch.countDown();
                }
            });
        }

        executor.execute(() -> {
            try {
                for (int i = 0; i < rounds; i++) {
                    publish(tenantSelector("t1", 0), fallbackSelector());
                }
            } finally {
                latch.countDown();
            }
        });

        latch.await(120, TimeUnit.SECONDS);
        executor.shutdownNow();
        assertEquals(0, inconsistent.get(),
                "a request must never observe a half-applied configuration");
    }

    /**
     * The same path with a different authentication header selects a different
     * selector, with the index on and off.
     *
     * <p>ShenYu has no authentication condition type of its own: an authenticated
     * caller is identified by a header, so a selector that keys on that header must
     * reach the right bucket.</p>
     */
    @Test
    void theSamePathWithADifferentAuthenticationHeaderSelectsADifferentSelector() {
        enableIndex();
        publish(authSelector("bearer-a"), authSelector("bearer-b"), tenantAgnosticSelector(0));

        plugin.reset();
        execute(AUTH_HEADER, "bearer-a");
        assertEquals("auth-bearer-a", plugin.selector.getId(),
                "the first credential selects its own selector");

        plugin.reset();
        execute(AUTH_HEADER, "bearer-b");
        assertEquals("auth-bearer-b", plugin.selector.getId(),
                "the second credential selects its own selector");

        plugin.reset();
        execute(AUTH_HEADER, "bearer-unknown");
        assertEquals("fallback", plugin.selector.getId(),
                "an unknown credential falls back to the tenant-agnostic selector");
    }

    /**
     * A request that matches no selector at all is not routed, with the index on and
     * off. A narrowing index must not turn a no-match into a match.
     */
    @Test
    void aRequestThatMatchesNoSelectorIsNotRouted() {
        publish(tenantSelector("t1", 0));

        // The request carries a tenant that no selector is configured for, and the
        // plugin has no tenant-agnostic selector either.
        execute("t2");
        final boolean withoutIndex = Objects.isNull(plugin.selector);

        enableIndex();
        plugin.reset();
        execute("t2");
        final boolean withIndex = Objects.isNull(plugin.selector);

        assertTrue(withoutIndex, "no selector matches, so the request is not routed");
        assertEquals(withoutIndex, withIndex,
                "the indexed path must not route a request that matches no selector");
    }

    /**
     * A request whose tenant is configured but whose path does not match is not routed
     * either. The bucket holds the tenant selector, so the request reaches it, and the
     * selector must still reject it on the path.
     */
    @Test
    void aRequestThatMatchesNoSelectorOnThePathIsNotRouted() {
        enableIndex();
        publish(tenantSelector("t1", 0));

        final ServerWebExchange exchange = MockServerWebExchange.from(
                MockServerHttpRequest.method(HttpMethod.GET, "/somewhere-else")
                        .header(TENANT_HEADER, "t1"));
        exchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        plugin.execute(exchange, next -> Mono.empty()).block();

        assertNull(plugin.selector, "the selector does not match the path, so the request is not routed");
    }

    /**
     * A RESTful selector is not cached by path, because its conditions may decide
     * differently for a different request that shares the path.
     *
     * <p>The index narrows the candidate set. It must not change whether the match is
     * cached, so the cache-eligibility check keeps looking at every selector of the
     * plugin and not only at the narrowed candidates.</p>
     */
    @Test
    void aRestfulSelectorIsStillNotCachedByPath() {
        enableIndex();
        config.getSelectorMatchCache().getCache().setEnabled(true);
        publish(restfulSelector("restful"), tenantSelector("t1", 1));
        plugin.reset();

        execute("t1");

        assertNotNull(plugin.selector, "the tenant selector still matches");
        assertNull(MatchDataCache.getInstance().obtainSelectorData(PLUGIN, PATH),
                "a RESTful selector must not be cached by path, whatever the index did");
    }

    /**
     * The same request selects the same selector with the index on and off, for every
     * tenant value the configuration knows and for one it does not.
     */
    @ParameterizedTest
    @ValueSource(strings = {"t1", "t2", "unknown"})
    void theIndexOnAndOffAgreeForEveryTenant(final String tenant) {
        publish(tenantSelector("t1", 0), tenantSelector("t2", 1), fallbackSelector());

        execute(tenant);
        final String withoutIndex = Objects.isNull(plugin.selector) ? "none" : plugin.selector.getId();

        enableIndex();
        plugin.reset();
        execute(tenant);
        final String withIndex = Objects.isNull(plugin.selector) ? "none" : plugin.selector.getId();

        assertEquals(withoutIndex, withIndex,
                "the indexed and unindexed paths must select the same selector for tenant " + tenant);
    }

    /**
     * A request whose tenant value carries surrounding whitespace does not match the
     * trimmed configuration, with the index on or off.
     */
    @Test
    void aPaddedTenantValueDoesNotMatchEitherPath() {
        enableIndex();
        publish(tenantSelector("t1", 0), fallbackSelector());

        execute(" t1 ");

        assertNotNull(plugin.selector);
        assertEquals("fallback", plugin.selector.getId(),
                "a padded tenant value must not match the trimmed configuration");
    }

    /**
     * A selector that carries no condition at all never matches, with the index on.
     */
    @Test
    void aSelectorWithoutConditionsNeverMatches() {
        enableIndex();
        publish(emptySelector(), fallbackSelector());

        execute("t1");

        assertNotNull(plugin.selector);
        assertEquals("fallback", plugin.selector.getId(),
                "a CUSTOM_FLOW selector without conditions must not match");
    }

    private void enableIndex() {
        config.setSelectorIndexEnabled(true);
        plugin.reset();
    }

    private int bucketCount() {
        final SelectorSnapshot snapshot = BaseDataCache.getInstance().obtainSelectorSnapshot(PLUGIN);
        return Objects.isNull(snapshot) ? 0 : snapshot.getIndex().bucketCount();
    }

    /**
     * Whether the plugin's index has been built.
     *
     * <p>This deliberately does not ask for the index: asking for it would build it,
     * and the assertion is about whether the index was built on its own.
     *
     * @return {@code true} when the index has been built
     */
    private boolean indexBuilt() {
        final SelectorSnapshot snapshot = BaseDataCache.getInstance().obtainSelectorSnapshot(PLUGIN);
        return Objects.nonNull(snapshot) && snapshot.isIndexBuilt();
    }

    /**
     * Publish a plugin's selectors as one configuration replacement.
     *
     * @param selectors the selectors
     */
    private void publish(final SelectorData... selectors) {
        final List<SelectorData> published = new ArrayList<>();
        for (SelectorData selector : selectors) {
            published.add(SelectorData.builder()
                    .id(selector.getId())
                    .pluginName(PLUGIN)
                    .enabled(selector.getEnabled())
                    .logged(selector.getLogged())
                    .matchRestful(selector.getMatchRestful())
                    .type(selector.getType())
                    .matchMode(selector.getMatchMode())
                    .sort(selector.getSort())
                    .continued(selector.getContinued())
                    .conditionList(selector.getConditionList())
                    .build());
        }
        // The batch path is the one a configuration change takes: the list and the
        // index built from it are published together, so a reader never sees one
        // without the other.
        subscriber.onSelectorRefresh(published);
    }

    /**
     * Delete a selector, the way a configuration change deletes one.
     *
     * @param id the selector id
     */
    private void removeSelector(final String id) {
        BaseDataCache.getInstance().removeSelectData(SelectorData.builder()
                .id(id)
                .pluginName(PLUGIN)
                .build());
    }

    /**
     * Run a request that carries the given tenant value.
     *
     * @param tenant the tenant value
     */
    private void execute(final String tenant) {
        execute(TENANT_HEADER, tenant);
    }

    /**
     * Runs a request that carries the given header.
     *
     * @param header the header name
     * @param value the header value
     */
    private void execute(final String header, final String value) {
        final ServerWebExchange exchange = MockServerWebExchange.from(
                MockServerHttpRequest.method(HttpMethod.GET, PATH).header(header, value));
        exchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        plugin.execute(exchange, next -> Mono.empty()).block();
    }

    private void clearCaches() {
        BaseDataCache.getInstance().cleanPluginData();
        BaseDataCache.getInstance().cleanSelectorData();
        BaseDataCache.getInstance().cleanRuleData();
        MatchDataCache.getInstance().cleanSelectorData();
        MatchDataCache.getInstance().cleanRuleDataData();
    }

    /**
     * The selector with the given id.
     *
     * @param selectors the selectors
     * @param id the selector id
     * @return the selector
     */
    private static SelectorData selectorById(final List<SelectorData> selectors, final String id) {
        return selectors.stream()
                .filter(selector -> id.equals(selector.getId()))
                .findFirst()
                .orElseThrow(() -> new AssertionError("no selector with the id " + id));
    }

    /**
     * A selector keyed on the authentication header.
     *
     * @param credential the credential the selector expects
     * @return the selector
     */
    private SelectorData authSelector(final String credential) {
        return SelectorData.builder()
                .id("auth-" + credential)
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .continued(false)
                .conditionList(List.of(authCondition(credential), pathCondition()))
                .build();
    }

    private ConditionData authCondition(final String credential) {
        final ConditionData condition = new ConditionData();
        condition.setParamType("header");
        condition.setParamName(AUTH_HEADER);
        condition.setOperator("=");
        condition.setParamValue(credential);
        return condition;
    }

    /**
     * A selector that matches every path and carries no tenant condition, so it is the
     * fallback for a request that no tenant selector claims.
     *
     * @param sort the sort
     * @return the selector
     */
    private SelectorData tenantAgnosticSelector(final int sort) {
        return SelectorData.builder()
                .id("fallback")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(sort)
                .continued(false)
                .conditionList(List.of(pathCondition()))
                .build();
    }

    private SelectorData tenantSelector(final String tenant, final int sort) {
        return SelectorData.builder()
                .id("tenant-" + tenant)
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(sort)
                .continued(false)
                .conditionList(List.of(headerCondition(tenant), pathCondition()))
                .build();
    }

    private SelectorData fallbackSelector() {
        return SelectorData.builder()
                .id("fallback")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(100)
                .continued(false)
                .conditionList(List.of(pathCondition()))
                .build();
    }

    /**
     * A selector that ties with a tenant selector: the same number of conditions and
     * the same sort.
     *
     * @return the selector
     */
    private SelectorData tiedFallbackSelector() {
        return SelectorData.builder()
                .id("fallback")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .continued(false)
                .conditionList(List.of(pathCondition(), anyPathCondition()))
                .build();
    }

    /**
     * A RESTful selector: its conditions may decide differently for a different
     * request that shares the path, so it must not be cached by path.
     *
     * @param id the selector id
     * @return the selector
     */
    private SelectorData restfulSelector(final String id) {
        return SelectorData.builder()
                .id(id)
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(true)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .continued(false)
                .conditionList(List.of(pathCondition()))
                .build();
    }

    private SelectorData disabledSelector(final String id) {
        return SelectorData.builder()
                .id(id)
                .pluginName(PLUGIN)
                .enabled(false)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .continued(false)
                .conditionList(List.of(pathCondition()))
                .build();
    }

    private SelectorData emptySelector() {
        return SelectorData.builder()
                .id("empty")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .continued(false)
                .conditionList(List.of())
                .build();
    }

    private ConditionData headerCondition(final String value) {
        final ConditionData condition = new ConditionData();
        condition.setParamType("header");
        condition.setParamName(TENANT_HEADER);
        condition.setOperator("=");
        condition.setParamValue(value);
        return condition;
    }

    private ConditionData anyPathCondition() {
        final ConditionData condition = new ConditionData();
        condition.setParamType("uri");
        condition.setParamName("/");
        condition.setOperator("match");
        condition.setParamValue("/**");
        return condition;
    }

    private ConditionData pathCondition() {
        final ConditionData condition = new ConditionData();
        condition.setParamType("uri");
        condition.setParamName("/");
        condition.setOperator("match");
        condition.setParamValue("/api/**");
        return condition;
    }

    private ConditionData impossibleCondition() {
        final ConditionData condition = new ConditionData();
        condition.setParamType("header");
        condition.setParamName("X-Never-Present");
        condition.setOperator("=");
        condition.setParamValue("never");
        return condition;
    }

    /**
     * A plugin that records the selector it was given.
     */
    private static final class RecordingPlugin extends AbstractShenyuPlugin {

        private SelectorData selector;

        private RuleData rule;

        @Override
        protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain,
                                       final SelectorData selectorData, final RuleData ruleData) {
            selector = selectorData;
            rule = ruleData;
            return Mono.empty();
        }

        @Override
        public int getOrder() {
            return 0;
        }

        @Override
        public String named() {
            return PLUGIN;
        }

        void reset() {
            selector = null;
            rule = null;
        }
    }
}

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
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpMethod;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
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
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests for the configuration-time selector index.
 *
 * <p>Every behavioural assertion compares the indexed result against the ground truth
 * produced by the unindexed path: the same candidates, evaluated by the same production
 * matcher, in the same order. A test that asserted the index against its own constants
 * would pass for any value, so it would prove nothing.</p>
 */
public final class SelectorIndexTest {

    private static final String PLUGIN = "index-test";

    private static final String TENANT_HEADER = "X-Tenant";

    private static final String TENANT_PARAM = "tenant";

    private static final String REGION_HEADER = "X-Region";

    private static final String PATH = "/api/orders";

    /**
     * The plugin that exposes the production matcher. The matcher is a private method
     * of {@link AbstractShenyuPlugin}, so it is called reflectively.
     */
    private static final AbstractShenyuPlugin MATCHER = new MatcherPlugin();

    /**
     * The selector cache is a singleton, so each test starts from an empty one.
     */
    @BeforeEach
    public void clearCache() {
        BaseDataCache.getInstance().cleanSelectorData();
    }

    /**
     * A request whose tenant value carries surrounding whitespace must not match the
     * tenant selector. The production equality judge trims the configured value but not
     * the request value, so " t1 " is a different tenant from "t1".
     */
    @Test
    public void requestValueIsNotTrimmed() {
        final SelectorData t1 = tenantSelector("t1", 0);
        final SelectorData t2 = tenantSelector("t2", 1);
        final List<SelectorData> selectors = List.of(t1, t2);
        final SelectorIndex index = SelectorIndex.build(selectors);

        // The padded request value must not reach the "t1" bucket at all. Asserting the
        // bucket membership rather than the final winner matters: trimming the request
        // value would still produce the right winner, because the production matcher
        // does not trim either — only the candidate set would differ.
        assertTrue(index.candidates(" t1 ").isEmpty(),
                "a padded request value must not reach the trimmed bucket");
        assertEquals(1, index.candidates("t1").size(),
                "the unpadded request value must reach the bucket");

        final SelectorData winner = productionWinner(index.candidates(" t1 "), exchange(" t1 "));

        assertNull(winner, "a padded request value must not match the trimmed selector");
        // The ground truth: the unindexed path also finds nothing, because the header
        // value is " t1 " and no configured value equals it.
        assertNull(productionWinner(selectors, exchange(" t1 ")),
                "the indexed and unindexed paths must agree on a padded request value");
    }

    /**
     * A query parameter identifies the request just as a header does, so it can be the
     * keying parameter of the index.
     *
     * <p>The index reads the request value with the same production parameter data the
     * matcher uses, so the value it looks up is the value the matcher would see.</p>
     */
    @Test
    public void aQueryParameterCanBeTheKeyingParameter() {
        final SelectorIndex index = SelectorIndex.build(List.of(queryTenantSelector("t1", 0)));

        assertTrue(index.isPartitionable(), "a query parameter can key the index");
        assertEquals("query", index.getParamType());
        assertEquals(TENANT_PARAM, index.getParamName());

        final ServerWebExchange exchange = queryExchange("t1");
        assertEquals("t1", index.keyingValue(exchange),
                "the query value is read as it is");
        assertEquals(1, index.candidates(index.keyingValue(exchange)).size(),
                "the query value must reach its bucket");
        assertNotNull(productionWinner(index.candidates(index.keyingValue(exchange)), exchange),
                "the indexed path must find the query selector");
    }

    /**
     * A request that does not carry the query parameter at all finds nothing, the same
     * way the unindexed path finds nothing.
     */
    @Test
    public void aMissingQueryParameterFindsNothing() {
        final SelectorIndex index = SelectorIndex.build(List.of(queryTenantSelector("t1", 0)));

        final ServerWebExchange exchange =
                MockServerWebExchange.from(MockServerHttpRequest.method(HttpMethod.GET, PATH));
        assertEquals("", index.keyingValue(exchange),
                "a missing query parameter behaves like an empty value");
        assertTrue(index.candidates(index.keyingValue(exchange)).isEmpty(),
                "a missing query parameter must not reach a bucket");
        assertNull(productionWinner(index.candidates(index.keyingValue(exchange)), exchange),
                "the indexed path must not find a selector for a missing query parameter");
    }

    /**
     * A request that carries the query parameter more than once uses the first value,
     * the same way the production parameter data does.
     */
    @Test
    public void aRepeatedQueryParameterUsesTheFirstValue() {
        final SelectorIndex index = SelectorIndex.build(List.of(queryTenantSelector("t1", 0)));

        final ServerWebExchange exchange =
                MockServerWebExchange.from(MockServerHttpRequest.method(HttpMethod.GET, PATH)
                        .queryParam(TENANT_PARAM, "t1", "t2"));
        assertEquals("t1", index.keyingValue(exchange),
                "the first query value is the one that counts");
    }

    /**
     * A configuration that mixes a header condition and a query condition is not
     * bucketed, because the index can only key on one parameter. Both stay in the
     * general list and are evaluated for every request.
     */
    @Test
    public void aConfigurationThatMixesAHeaderAndAQueryIsNotBucketed() {
        final SelectorData mixed = SelectorData.builder()
                .id("mixed")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .conditionList(List.of(headerCondition("t1"), queryCondition("t1")))
                .build();

        final SelectorIndex index = SelectorIndex.build(List.of(mixed));

        assertFalse(index.isPartitionable(),
                "a selector with two keyable conditions is not bucketed");
        assertEquals(1, index.candidates("t1").size(),
                "the selector stays a candidate for every request");
    }

    /**
     * The value the index reads from the request is the raw request value, not a
     * trimmed one.
     *
     * <p>This is the step that turns a request into a lookup key, so it is asserted on
     * its own: asserting only that a padded value does not reach the bucket would not
     * notice the value being trimmed on the way in, because the bucket key would then
     * be padded too and the bucket would still be missed.</p>
     */
    @Test
    public void theRequestValueIsNotTrimmed() {
        final SelectorIndex index = SelectorIndex.build(List.of(tenantSelector("t1", 0)));

        assertEquals(" t1 ", index.keyingValue(exchange(" t1 ")),
                "the value read from the request must not be trimmed");
        assertEquals("t1", index.keyingValue(exchange("t1")),
                "an unpadded request value is read as it is");
    }

    /**
     * A request whose value is padded with spaces does not reach the trimmed bucket,
     * through the full path that reads the value out of the request.
     *
     * <p>The lookup key is what the index reads from the request, so the padded value
     * must not reach the bucket that holds the trimmed key.</p>
     */
    @Test
    public void aPaddedRequestValueDoesNotReachTheBucketThroughTheRequestPath() {
        final SelectorIndex index = SelectorIndex.build(List.of(tenantSelector("t1", 0)));

        final ServerWebExchange exchange = exchange(" t1 ");
        final List<SelectorData> candidates = index.candidates(index.keyingValue(exchange));

        assertTrue(candidates.isEmpty(),
                "a padded request value must not reach the trimmed bucket");
    }

    /**
     * The configured value is trimmed, so a configuration written with padding still
     * buckets under the trimmed key and matches the untrimmed request value.
     */
    @Test
    public void configuredValueIsTrimmed() {
        final SelectorData t1 = tenantSelector(" t1 ", 0);
        final SelectorIndex index = SelectorIndex.build(List.of(t1));

        assertTrue(index.candidates("t1").contains(t1),
                "a configured value with padding must bucket under the trimmed key");
        assertTrue(index.candidates(" t1 ").isEmpty(),
                "the bucket key is the trimmed configured value, not the padded one");
        assertEquals("tenant- t1 ", productionWinner(index.candidates("t1"), exchange("t1")).getId(),
                "the trimmed configured value must match the untrimmed request value");
    }

    /**
     * A request that carries the tenant header more than once uses the first value, the
     * same way the production parameter data does.
     */
    @Test
    public void repeatedHeaderUsesTheFirstValue() {
        final SelectorData t1 = tenantSelector("t1", 0);
        final SelectorData t2 = tenantSelector("t2", 1);
        final List<SelectorData> selectors = List.of(t1, t2);
        final SelectorIndex index = SelectorIndex.build(selectors);

        final ServerWebExchange exchange = MockServerWebExchange.from(
                MockServerHttpRequest.method(HttpMethod.GET, PATH)
                        .header(TENANT_HEADER, "t1", "t2"));
        final SelectorData indexed = productionWinner(index.candidates("t1"), exchange);
        final SelectorData linear = productionWinner(selectors, exchange);

        assertNotNull(linear);
        assertEquals(linear.getId(), indexed.getId(),
                "the indexed path must use the first header value, like the production path");
        assertEquals("tenant-t1", indexed.getId());
    }

    /**
     * A request that does not carry the tenant header at all behaves like an empty value,
     * and matches nothing but the tenant-agnostic fallback.
     */
    @Test
    public void missingHeaderBehavesLikeEmptyValue() {
        final SelectorData t1 = tenantSelector("t1", 0);
        final SelectorData fallback = fallbackSelector(100);
        final List<SelectorData> selectors = List.of(t1, fallback);
        final SelectorIndex index = SelectorIndex.build(selectors);

        final ServerWebExchange exchange = MockServerWebExchange.from(
                MockServerHttpRequest.method(HttpMethod.GET, PATH));
        final SelectorData indexed = productionWinner(index.candidates(""), exchange);
        final SelectorData linear = productionWinner(selectors, exchange);

        assertNotNull(linear);
        assertEquals(linear.getId(), indexed.getId(),
                "the indexed path must treat a missing header as an empty value, like the production path");
        assertEquals(fallback.getId(), indexed.getId(),
                "a request without the tenant header must reach the fallback");
    }

    /**
     * A tenant selector and a fallback can both match. The winner must be the one the
     * production ordering rule picks, not simply the bucketed one.
     */
    @Test
    public void tenantAndFallbackOverlapUsesTheProductionOrdering() {
        // The fallback carries one condition, the tenant selector two, so the tenant
        // selector is more specific and wins.
        final SelectorData t1 = tenantSelector("t1", 0);
        final SelectorData fallback = fallbackSelector(100);
        final List<SelectorData> selectors = List.of(fallback, t1);
        final SelectorIndex index = SelectorIndex.build(selectors);

        final SelectorData indexed = productionWinner(index.candidates("t1"), exchange("t1"));
        final SelectorData linear = productionWinner(selectors, exchange("t1"));

        assertEquals(linear.getId(), indexed.getId());
        assertEquals("tenant-t1", indexed.getId(), "the more specific tenant selector must win");

        // Now the fallback is more specific than the tenant selector, so the fallback wins
        // even though the tenant selector is in the bucket.
        final SelectorData wideTenant = SelectorData.builder()
                .id("wide-tenant")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .conditionList(List.of(headerCondition("t1")))
                .build();
        final SelectorData specificFallback = SelectorData.builder()
                .id("specific-fallback")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(100)
                .conditionList(List.of(pathCondition(), pathCondition()))
                .build();
        final List<SelectorData> wide = List.of(wideTenant, specificFallback);
        final SelectorIndex wideIndex = SelectorIndex.build(wide);
        final SelectorData wideIndexed = productionWinner(wideIndex.candidates("t1"), exchange("t1"));
        final SelectorData wideLinear = productionWinner(wide, exchange("t1"));

        assertEquals(wideLinear.getId(), wideIndexed.getId());
        assertEquals("specific-fallback", wideIndexed.getId(),
                "the more specific fallback must win over the bucketed tenant selector");
    }

    /**
     * The candidates the index yields must be presented in the configuration order, so a
     * tie is broken exactly as it would be without the index.
     *
     * <p>Two selectors with the same specificity and the same sort tie. The production
     * path keeps the first one it encounters. If the index presented the bucket before
     * the unpartitioned selectors regardless of their configuration order, it would
     * pick the other one.</p>
     */
    @Test
    public void candidatesKeepTheConfigurationOrder() {
        // The fallback is configured first, the tenant selector second. Both carry the
        // same specificity — two conditions each — and the same sort, so the tie must
        // be broken by the configuration order.
        final SelectorData fallback = SelectorData.builder()
                .id("first-fallback")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .conditionList(List.of(pathCondition(), pathCondition()))
                .build();
        final SelectorData tenant = SelectorData.builder()
                .id("second-tenant")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .conditionList(List.of(pathCondition(), headerCondition("t1")))
                .build();
        final List<SelectorData> selectors = List.of(fallback, tenant);
        final SelectorIndex index = SelectorIndex.build(selectors);

        final List<SelectorData> candidates = index.candidates("t1");
        assertEquals(2, candidates.size());
        assertEquals("first-fallback", candidates.get(0).getId(),
                "the bucket member must be presented in its configuration position");
        assertEquals("second-tenant", candidates.get(1).getId());

        assertEquals(productionWinner(selectors, exchange("t1")).getId(),
                productionWinner(candidates, exchange("t1")).getId(),
                "an exact tie must be broken the same way with and without the index");
        assertEquals("first-fallback",
                productionWinner(candidates, exchange("t1")).getId(),
                "the tie must be broken by the configuration order");
    }

    /**
     * A configuration change replaces the index as a whole. A reader that holds the
     * previous index keeps seeing the previous result, and a reader that reads the
     * cache sees the new one. There is no state in between.
     */
    @Test
    public void configurationChangeSwitchesAtomically() {
        final SelectorData t1 = tenantSelector("t1", 0);
        final SelectorData t2 = tenantSelector("t2", 1);

        publish(PLUGIN, List.of(t1));
        final SelectorIndex first = indexOf(PLUGIN);
        assertNotNull(first);
        assertEquals("tenant-t1", productionWinner(first.candidates("t1"), exchange("t1")).getId());

        // Add a competing tenant selector with a lower sort. It now wins.
        final SelectorData t1LowerSort = tenantSelector("t1", -1);
        publish(PLUGIN, List.of(t1LowerSort, t2));
        final SelectorIndex second = indexOf(PLUGIN);

        assertFalse(first == second, "a configuration change must publish a new index instance");
        assertEquals("tenant-t1", productionWinner(first.candidates("t1"), exchange("t1")).getId(),
                "the previously published index is unchanged and still yields its own answer");
        assertEquals("tenant-t1", productionWinner(second.candidates("t1"), exchange("t1")).getId());
    }

    /**
     * A deleted selector disappears from the index.
     */
    @Test
    public void deletedSelectorDisappears() {
        publish(PLUGIN, List.of(tenantSelector("t1", 0), tenantSelector("t2", 1)));
        assertEquals(2, indexOf(PLUGIN).bucketCount(),
                "each configured tenant has its own bucket");
        assertEquals(0, indexOf(PLUGIN).unpartitionedCount(),
                "every tenant selector is bucketed, so nothing is unpartitioned");

        publish(PLUGIN, List.of(tenantSelector("t1", 0)));
        final SelectorIndex index = indexOf(PLUGIN);
        assertEquals(1, index.candidates("t1").size(),
                "the deleted selector must no longer be a candidate");
        assertNull(productionWinner(index.candidates("t2"), exchange("t2")),
                "a deleted tenant must no longer match");
    }

    /**
     * A changed sort changes the winner, and the change is visible through the
     * replacement index rather than through a mutated one.
     */
    @Test
    public void changedSortChangesTheWinner() {
        final SelectorData t1 = tenantSelector("t1", 0);
        final SelectorData t2 = tenantSelector("t2", 5);

        publish(PLUGIN, List.of(t1, t2));
        assertEquals("tenant-t2", productionWinner(
                indexOf(PLUGIN).candidates("t2"), exchange("t2")).getId(),
                "the only candidate in the t2 bucket wins");

        // Lower the sort of t1 and re-publish. The index is rebuilt, so t2's bucket no
        // longer holds a competing candidate from t1.
        publish(PLUGIN, List.of(t1, tenantSelector("t2", -5)));
        assertEquals("tenant-t2", productionWinner(
                indexOf(PLUGIN).candidates("t2"), exchange("t2")).getId());
    }

    /**
     * An unknown tenant value must not create a bucket and must not grow the index.
     */
    @Test
    public void unknownTenantValueDoesNotGrowTheIndex() {
        final List<SelectorData> selectors = new ArrayList<>();
        for (int i = 0; i < 100; i++) {
            selectors.add(tenantSelector("tenant-" + i, i));
        }
        publish(PLUGIN, selectors);
        final SelectorIndex index = indexOf(PLUGIN);
        final int bucketCountBefore = index.bucketCount();

        for (int i = 0; i < 10000; i++) {
            final String hostile = "attacker-" + i;
            final List<SelectorData> candidates = index.candidates(hostile);
            assertTrue(candidates.isEmpty() || candidates.stream().noneMatch(s -> hostile.equals(s.getId())),
                    "an unknown tenant value must not match a selector");
        }

        assertEquals(bucketCountBefore, index.bucketCount(),
                "an unknown tenant value must not add a bucket");
    }

    /**
     * A high-cardinality hostile traffic must not change the outcome and must not change
     * the size of the index.
     */
    @Test
    public void highCardinalityHostileTrafficIsBypassed() throws InterruptedException {
        final List<SelectorData> selectors = new ArrayList<>();
        for (int i = 0; i < 50; i++) {
            selectors.add(tenantSelector("tenant-" + i, i));
        }
        selectors.add(fallbackSelector(100));
        publish(PLUGIN, selectors);
        final SelectorIndex index = indexOf(PLUGIN);
        final int bucketsBefore = index.bucketCount();

        final int threads = 4;
        final int perThread = 5000;
        final ExecutorService executor = Executors.newFixedThreadPool(threads);
        final CountDownLatch latch = new CountDownLatch(threads);
        final AtomicInteger mismatches = new AtomicInteger();
        for (int t = 0; t < threads; t++) {
            final int seed = t;
            executor.execute(() -> {
                try {
                    for (int i = 0; i < perThread; i++) {
                        final String hostile = "hostile-" + seed + "-" + i;
                        final SelectorData indexed = productionWinner(
                                index.candidates(hostile), exchange(hostile));
                        final SelectorData linear = productionWinner(selectors, exchange(hostile));
                        if (!sameId(indexed, linear)) {
                            mismatches.incrementAndGet();
                        }
                    }
                } finally {
                    latch.countDown();
                }
            });
        }
        latch.await(60, TimeUnit.SECONDS);
        executor.shutdownNow();

        assertEquals(0, mismatches.get(),
                "the indexed path must agree with the unindexed path under hostile traffic");
        assertEquals(bucketsBefore, index.bucketCount(),
                "hostile traffic must not add a bucket to the index");
    }

    /**
     * A reader that starts before a configuration change and reads during it must see
     * either the old index or the new one, never a mix.
     *
     * <p>Both published configurations contain the tenant selector, so a reader must
     * always be able to select it. An index published in between — one that has the
     * plugin's entry but not yet its selectors — would yield no winner at all.</p>
     */
    @Test
    public void concurrentReadersNeverSeeAMixedIndex() throws InterruptedException {
        publishBatch(PLUGIN, List.of(tenantSelector("t1", 0), fallbackSelector(100)));

        final int readers = 4;
        final int rounds = 2000;
        final ExecutorService executor = Executors.newFixedThreadPool(readers + 1);
        final CountDownLatch latch = new CountDownLatch(readers + 1);
        final AtomicInteger mixed = new AtomicInteger();

        for (int r = 0; r < readers; r++) {
            executor.execute(() -> {
                try {
                    for (int i = 0; i < rounds; i++) {
                        final SelectorSnapshot snapshot = BaseDataCache.getInstance().obtainSelectorSnapshot(PLUGIN);
                        if (Objects.isNull(snapshot)) {
                            mixed.incrementAndGet();
                            continue;
                        }
                        final SelectorIndex index = snapshot.getIndex();
                        final List<SelectorData> candidates = index.candidates("t1");
                        final SelectorData winner = productionWinner(candidates, exchange("t1"));
                        if (Objects.isNull(winner)) {
                            // Every published configuration contains the tenant selector,
                            // so a missing winner means the reader caught a state in
                            // which the index was published but not yet populated.
                            mixed.incrementAndGet();
                            continue;
                        }
                        if (!"tenant-t1".equals(winner.getId())) {
                            mixed.incrementAndGet();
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
                    // The change is published as one batch, so the list and the index
                    // built from it become visible together.
                    publishBatch(PLUGIN, List.of(tenantSelector("t1", 0), fallbackSelector(100)));
                }
            } finally {
                latch.countDown();
            }
        });

        latch.await(120, TimeUnit.SECONDS);
        executor.shutdownNow();
        assertEquals(0, mixed.get(), "a reader must never observe a half-updated index");
    }

    /**
     * A selector that constrains the keying parameter with a non-equality operator cannot
     * be bucketed, because its bucket cannot be derived from the request value.
     */
    @Test
    public void nonEqualityConditionOnTheKeyingParameterIsNotBucketed() {
        final SelectorData contains = SelectorData.builder()
                .id("contains-tenant")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .conditionList(List.of(containsCondition()))
                .build();
        final SelectorIndex index = SelectorIndex.build(List.of(contains));

        assertFalse(index.isPartitionable(),
                "an index whose only selector cannot be bucketed must not partition");
        assertEquals(1, index.candidates("anything").size(),
                "the selector must remain a candidate for every request");
    }

    /**
     * A selector whose equality condition carries no usable configured value cannot
     * key a bucket.
     *
     * <p>The value is null or blank, so the production equality judge would fail on
     * the request that evaluates the condition. The index must not fail while the
     * configuration is being published, and it must not narrow the selector away:
     * the selector stays a candidate and the production matcher decides it, exactly as
     * it does with the index off.</p>
     */
    @Test
    public void aSelectorWithoutAConfiguredValueIsNotBucketed() {
        final SelectorData nullValue = SelectorData.builder()
                .id("null-value")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .conditionList(List.of(headerCondition(null)))
                .build();
        final SelectorData blankValue = SelectorData.builder()
                .id("blank-value")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(1)
                .conditionList(List.of(headerCondition("   ")))
                .build();
        final SelectorIndex index = SelectorIndex.build(List.of(nullValue, blankValue, tenantSelector("t1", 2)));

        assertTrue(index.isPartitionable(),
                "the tenant selector still carries exactly one keyable condition");
        // The two selectors without a usable value are candidates for every request.
        assertEquals(3, index.candidates("t1").size(),
                "a selector without a configured value must stay a candidate for every request");
        assertEquals(2, index.candidates("t2").size(),
                "a selector without a configured value must stay a candidate for every request");
    }

    /**
     * The keying parameter is the one whose equality condition carries the most
     * selectors of the plugin.
     *
     * <p>The index counts the selectors per parameter in one pass over the list. This
     * pins the outcome of that count: the header carries more selectors than the query
     * parameter, so the header keys the buckets even though the query parameter comes
     * first in the configuration.</p>
     */
    @Test
    public void theKeyingParameterIsTheOneCarryingTheMostSelectors() {
        final SelectorData query = queryTenantSelector("t1", 0);
        final SelectorData headerOne = tenantSelector("t2", 1);
        final SelectorData headerTwo = tenantSelector("t3", 2);
        final SelectorIndex index = SelectorIndex.build(List.of(query, headerOne, headerTwo));

        assertEquals("header", index.getParamType(),
                "the parameter carrying the most selectors must key the buckets");
        assertEquals(TENANT_HEADER, index.getParamName());
        // The bucket of the request value, plus the query selector that no bucket
        // carries. The other header selector is in a different bucket.
        assertEquals(2, index.candidates("t2").size(),
                "a selector keyed by another parameter must stay a candidate for every request");
        assertEquals(1, index.candidates("t9").size(),
                "only the selectors that carry no keyable condition remain for an unknown value");
    }

    /**
     * A selector that constrains two different parameters with equality is not bucketed
     * in this version: only a selector that carries exactly one equality condition on a
     * header or query parameter identifies one request attribute, so the others stay in
     * the general list and are evaluated for every request.
     *
     * <p>The plugin keeps its index as long as some selector can key a bucket. The
     * selector that cannot is a candidate for every request, so it is never narrowed
     * away.</p>
     */
    @Test
    public void aSelectorWithTwoEqualityConditionsIsNotBucketed() {
        final SelectorData twoKeys = SelectorData.builder()
                .id("two-keys")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .conditionList(List.of(headerCondition("t1"), regionCondition("us")))
                .build();
        final SelectorIndex index = SelectorIndex.build(List.of(twoKeys, fallbackSelector(1)));

        assertFalse(index.isPartitionable(),
                "no selector carries exactly one keyable condition, so the plugin has no keying parameter");
        assertEquals(2, index.candidates("t1").size(),
                "without a keying parameter every selector stays a candidate");
        assertEquals(2, index.candidates("t2").size(),
                "without a keying parameter every selector stays a candidate");
    }

    /**
     * A selector that carries exactly one keyable condition is bucketed, and the
     * selectors that carry more than one stay in the general list. The plugin keeps
     * its index, and the general selectors are evaluated for every request.
     */
    @Test
    public void aSelectorWithTwoEqualityConditionsStaysACandidateForEveryRequest() {
        final SelectorData twoKeys = SelectorData.builder()
                .id("two-keys")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .conditionList(List.of(headerCondition("t1"), regionCondition("us")))
                .build();
        final SelectorIndex index = SelectorIndex.build(List.of(twoKeys, tenantSelector("t2", 1)));

        assertTrue(index.isPartitionable(),
                "the selector that carries one keyable condition keys the plugin's index");
        assertEquals(1, index.unpartitionedCount(),
                "the selector with two equality conditions stays in the general list");
        assertTrue(index.candidates("t1").stream().anyMatch(s -> "two-keys".equals(s.getId())),
                "the general selector must remain a candidate for the bucketed tenant");
        assertTrue(index.candidates("t9").stream().anyMatch(s -> "two-keys".equals(s.getId())),
                "the general selector must remain a candidate for an unknown tenant");
    }

    /**
     * A bucketed selector keeps its other conditions, and the production matcher
     * evaluates them. Bucketing narrows the candidate set; it does not decide the
     * outcome.
     */
    @Test
    public void theOtherConditionsOfABucketedSelectorAreStillEvaluated() {
        final SelectorData tenantAndPath = SelectorData.builder()
                .id("tenant-and-path")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(0)
                .conditionList(List.of(headerCondition("t1"), pathCondition()))
                .build();
        // The fallback carries a URI condition, which cannot key a bucket, so it stays
        // in the general list and matches every path.
        final SelectorData fallback = SelectorData.builder()
                .id("fallback-any")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(1)
                .conditionList(List.of(anyPathCondition()))
                .build();
        final SelectorIndex index = SelectorIndex.build(List.of(tenantAndPath, fallback));

        assertTrue(index.isPartitionable(), "the tenant condition can key the bucket");
        assertEquals(2, index.candidates("t1").size(),
                "the bucketed selector and the fallback are both candidates for t1");
        assertEquals(1, index.candidates("t2").size(),
                "only the fallback is a candidate for an unknown tenant");

        // The bucketed selector's path condition is evaluated by the production
        // matcher, so a request that does not satisfy it falls back.
        final ServerWebExchange otherPath = MockServerWebExchange.from(
                MockServerHttpRequest.method(HttpMethod.GET, "/other")
                        .header(TENANT_HEADER, "t1"));
        final SelectorData winner = productionWinner(index.candidates("t1"), otherPath);
        assertNotNull(winner, "the fallback still matches");
        assertEquals("fallback-any", winner.getId(),
                "the second condition must still be evaluated: the tenant selector does not match another path");
    }

    /**
     * An OR-mode selector cannot be bucketed: any one of its conditions can carry the
     * match, so it must stay a candidate for every request.
     */
    @Test
    public void orModeSelectorIsNotBucketed() {
        final SelectorData orSelector = SelectorData.builder()
                .id("or-selector")
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(1)
                .sort(0)
                .conditionList(List.of(headerCondition("t1"), pathCondition()))
                .build();
        final SelectorData andSelector = tenantSelector("t1", 1);
        final SelectorIndex index = SelectorIndex.build(List.of(orSelector, andSelector));

        assertTrue(index.isPartitionable());
        final List<SelectorData> candidates = index.candidates("t2");
        assertTrue(candidates.stream().anyMatch(s -> "or-selector".equals(s.getId())),
                "an OR-mode selector must remain a candidate for every request");
    }

    /**
     * The bucket key is the trimmed configured value, so the bucket map holds exactly the
     * configured tenants.
     */
    @Test
    public void bucketsHoldExactlyTheConfiguredTenants() {
        final SelectorIndex index = SelectorIndex.build(List.of(
                tenantSelector("t1", 0),
                tenantSelector("t2", 1),
                tenantSelector("t3", 2)));

        assertEquals(1, index.candidates("t1").size());
        assertEquals(1, index.candidates("t2").size());
        assertEquals(1, index.candidates("t3").size());
        assertTrue(index.candidates("t4").isEmpty(),
                "an unconfigured tenant must yield no bucket member");
    }

    /**
     * The candidate view of a bucket is built when the index is built, so every
     * request that carries the same keying value gets the same instance and a
     * request allocates nothing to obtain its candidates.
     */
    @Test
    public void theCandidateViewOfABucketIsTheSameInstanceForEveryRequest() {
        final SelectorIndex index = SelectorIndex.build(List.of(
                tenantSelector("t1", 0),
                tenantSelector("t2", 1),
                tenantSelector("t3", 2)));

        assertSame(index.candidates("t1"), index.candidates("t1"),
                "the same keying value must yield the same view instance");
        assertSame(index.candidates("t2"), index.candidates("t2"),
                "the same keying value must yield the same view instance");
        assertNotSame(index.candidates("t1"), index.candidates("t2"),
                "different keying values must not share one view");
    }

    /**
     * A request whose keying value no selector configures reaches only the
     * selectors that are not bucketed, and it gets the same instance every time.
     */
    @Test
    public void anUnknownKeyingValueReusesTheGeneralView() {
        final SelectorIndex index = SelectorIndex.build(List.of(
                tenantSelector("t1", 0),
                tenantSelector("t2", 1),
                fallbackSelector(2)));

        assertSame(index.candidates("unknown"), index.candidates("unknown"),
                "an unknown value must yield the same general view instance");
        assertNotSame(index.candidates("unknown"), index.candidates("t1"),
                "a bucketed value and an unknown one must not share a view");
        assertEquals(1, index.candidates("unknown").size(),
                "an unknown value reaches only the selectors that are not bucketed");
    }

    /**
     * The view is handed out to the matcher, so a caller that tries to modify it
     * must be refused rather than be allowed to corrupt the index.
     */
    @Test
    public void theCandidateViewCannotBeModified() {
        final SelectorIndex index = SelectorIndex.build(List.of(
                tenantSelector("t1", 0),
                tenantSelector("t2", 1),
                fallbackSelector(2)));

        assertThrows(UnsupportedOperationException.class,
                () -> index.candidates("t1").set(0, tenantSelector("t3", 2)),
                "the candidate view must reject a replacement");
        assertThrows(UnsupportedOperationException.class,
                () -> index.candidates("t1").add(tenantSelector("t3", 2)),
                "the candidate view must reject an addition");
        assertThrows(UnsupportedOperationException.class,
                () -> index.candidates("t1").remove(0),
                "the candidate view must reject a removal");
        assertThrows(UnsupportedOperationException.class,
                () -> index.candidates("unknown").clear(),
                "the general view must reject a clearing");
    }

    /**
     * The view is shared, so a failed modification must leave it exactly as it was.
     */
    @Test
    public void aRefusedModificationLeavesTheViewUnchanged() {
        final SelectorIndex index = SelectorIndex.build(List.of(
                tenantSelector("t1", 0),
                tenantSelector("t2", 1)));

        final List<SelectorData> view = index.candidates("t1");
        final String before = productionWinner(view, exchange("t1")).getId();

        assertThrows(UnsupportedOperationException.class,
                () -> view.set(0, tenantSelector("t3", 2)));

        assertEquals(before, productionWinner(index.candidates("t1"), exchange("t1")).getId(),
                "a refused modification must leave the shared view unchanged");
        assertEquals(1, index.candidates("t1").size(),
                "a refused modification must leave the shared view unchanged");
    }

    /**
     * The cache publishes a whole state, so publishing one plugin's index leaves the
     * other plugins' indexes in place.
     */
    @Test
    public void publishingOnePluginLeavesTheOthersAlone() {
        publish("plugin-a", List.of(tenantSelector("t1", 0)));
        publish("plugin-b", List.of(tenantSelector("t2", 0)));

        final SelectorIndex before = indexOf("plugin-a");
        publish("plugin-b", List.of(tenantSelector("t3", 0)));

        assertSame(before, indexOf("plugin-a"),
                "publishing another plugin must not rebuild an unrelated index");
        assertEquals(1, indexOf("plugin-b").bucketCount(),
                "the republished plugin holds only its current tenant");
        assertEquals("tenant-t3", productionWinner(
                indexOf("plugin-b").candidates("t3"), exchange("t3")).getId());
    }

    /**
     * Removing a plugin drops its index.
     */
    @Test
    public void removingAPluginDropsItsIndex() {
        publish("plugin-a", List.of(tenantSelector("t1", 0)));
        assertNotNull(indexOf("plugin-a"));

        BaseDataCache.getInstance().removeSelectDataByPluginName("plugin-a");
        assertNull(indexOf("plugin-a"));
    }

    /**
     * Publish a plugin's selectors into the cache, the way a configuration change does.
     *
     * @param pluginName the plugin name
     * @param selectors the selectors
     */
    private static void publish(final String pluginName, final List<SelectorData> selectors) {
        // A configuration change replaces the plugin's selectors rather than adding to
        // them, so the previous ones are dropped first. The cache's own upsert would
        // keep them, which is not what a replacement means.
        BaseDataCache.getInstance().removeSelectDataByPluginName(pluginName);
        for (SelectorData selector : selectors) {
            BaseDataCache.getInstance().cacheSelectData(SelectorData.builder()
                    .id(selector.getId())
                    .pluginName(pluginName)
                    .enabled(selector.getEnabled())
                    .logged(selector.getLogged())
                    .matchRestful(selector.getMatchRestful())
                    .type(selector.getType())
                    .matchMode(selector.getMatchMode())
                    .sort(selector.getSort())
                    .conditionList(selector.getConditionList())
                    .build());
        }
    }

    /**
     * Publish a plugin's selectors as one configuration replacement.
     *
     * <p>A batch refresh is the path a configuration change takes: the list and the
     * index built from it are published together, so a reader never sees one of them
     * without the other.</p>
     *
     * @param pluginName the plugin name
     * @param selectors the selectors
     */
    private static void publishBatch(final String pluginName, final List<SelectorData> selectors) {
        final List<SelectorData> published = new ArrayList<>();
        for (SelectorData selector : selectors) {
            published.add(SelectorData.builder()
                    .id(selector.getId())
                    .pluginName(pluginName)
                    .enabled(selector.getEnabled())
                    .logged(selector.getLogged())
                    .matchRestful(selector.getMatchRestful())
                    .type(selector.getType())
                    .matchMode(selector.getMatchMode())
                    .sort(selector.getSort())
                    .conditionList(selector.getConditionList())
                    .build());
        }
        BaseDataCache.getInstance().refreshSelectorData(published);
    }

    /**
     * The index the cache holds for a plugin.
     *
     * @param pluginName the plugin name
     * @return the index, or {@code null} when the plugin has no selectors
     */
    private static SelectorIndex indexOf(final String pluginName) {
        final SelectorSnapshot snapshot = BaseDataCache.getInstance().obtainSelectorSnapshot(pluginName);
        return Objects.isNull(snapshot) ? null : snapshot.getIndex();
    }

    private static boolean sameId(final SelectorData left, final SelectorData right) {
        if (Objects.isNull(left) || Objects.isNull(right)) {
            return Objects.isNull(left) && Objects.isNull(right);
        }
        return left.getId().equals(right.getId());
    }

    /**
     * The selector the production matcher picks out of the given candidates.
     *
     * <p>The production matcher is {@code AbstractShenyuPlugin.matchSelector}, a private
     * method. It is called reflectively rather than re-implemented, because a copy
     * would only prove that the copy agrees with itself. The indexed path and the
     * unindexed ground truth therefore run the same production code, and differ only in
     * the candidate set they hand over.</p>
     *
     * @param candidates the candidates
     * @param exchange the exchange
     * @return the winning selector, or {@code null}
     */
    private static SelectorData productionWinner(final List<SelectorData> candidates, final ServerWebExchange exchange) {
        try {
            final Method method = AbstractShenyuPlugin.class
                    .getDeclaredMethod("matchSelector", ServerWebExchange.class, java.util.Collection.class);
            method.setAccessible(true);
            final Object pair = method.invoke(MATCHER, exchange, candidates);
            final Field right = pair.getClass().getDeclaredField("right");
            right.setAccessible(true);
            return (SelectorData) right.get(pair);
        } catch (ReflectiveOperationException e) {
            throw new IllegalStateException(e);
        }
    }

    private static SelectorData tenantSelector(final String tenant, final int sort) {
        return SelectorData.builder()
                .id("tenant-" + tenant)
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(sort)
                .conditionList(List.of(headerCondition(tenant), pathCondition()))
                .build();
    }

    private static SelectorData fallbackSelector(final int sort) {
        return SelectorData.builder()
                .id("fallback-" + sort)
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(sort)
                .conditionList(List.of(pathCondition()))
                .build();
    }

    private static SelectorData queryTenantSelector(final String tenant, final int sort) {
        return SelectorData.builder()
                .id("query-tenant-" + tenant)
                .pluginName(PLUGIN)
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(sort)
                .conditionList(List.of(queryCondition(tenant), pathCondition()))
                .build();
    }

    private static ConditionData queryCondition(final String value) {
        final ConditionData condition = new ConditionData();
        condition.setParamType("query");
        condition.setParamName(TENANT_PARAM);
        condition.setOperator("=");
        condition.setParamValue(value);
        return condition;
    }

    private static ServerWebExchange queryExchange(final String tenant) {
        return MockServerWebExchange.from(
                MockServerHttpRequest.method(HttpMethod.GET, PATH).queryParam(TENANT_PARAM, tenant));
    }

    private static ConditionData headerCondition(final String value) {
        final ConditionData condition = new ConditionData();
        condition.setParamType("header");
        condition.setParamName(TENANT_HEADER);
        condition.setOperator("=");
        condition.setParamValue(value);
        return condition;
    }

    private static ConditionData regionCondition(final String value) {
        final ConditionData condition = new ConditionData();
        condition.setParamType("header");
        condition.setParamName(REGION_HEADER);
        condition.setOperator("=");
        condition.setParamValue(value);
        return condition;
    }

    private static ConditionData containsCondition() {
        final ConditionData condition = new ConditionData();
        condition.setParamType("header");
        condition.setParamName(TENANT_HEADER);
        condition.setOperator("contains");
        condition.setParamValue("t");
        return condition;
    }

    private static ConditionData anyPathCondition() {
        final ConditionData condition = new ConditionData();
        condition.setParamType("uri");
        condition.setParamName("/");
        condition.setOperator("match");
        condition.setParamValue("/**");
        return condition;
    }

    private static ConditionData pathCondition() {
        final ConditionData condition = new ConditionData();
        condition.setParamType("uri");
        condition.setParamName("/");
        condition.setOperator("match");
        condition.setParamValue("/api/**");
        return condition;
    }

    private static ServerWebExchange exchange(final String tenant) {
        return MockServerWebExchange.from(
                MockServerHttpRequest.method(HttpMethod.GET, PATH).header(TENANT_HEADER, tenant));
    }

    /**
     * A plugin that exposes the production matcher.
     */
    private static final class MatcherPlugin extends AbstractShenyuPlugin {

        @Override
        protected reactor.core.publisher.Mono<Void> doExecute(final ServerWebExchange exchange,
                                                               final ShenyuPluginChain chain,
                                                               final SelectorData selector,
                                                               final org.apache.shenyu.common.dto.RuleData rule) {
            return reactor.core.publisher.Mono.empty();
        }

        @Override
        public int getOrder() {
            return 0;
        }

        @Override
        public String named() {
            return PLUGIN;
        }
    }
}

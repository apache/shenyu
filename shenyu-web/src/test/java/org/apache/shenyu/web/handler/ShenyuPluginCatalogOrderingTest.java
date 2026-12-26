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

package org.apache.shenyu.web.handler;

import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests generic runtime plugin sort anchoring through {@link ShenyuPlugin#sortAfter()}
 * and {@link ShenyuPlugin#sortBefore()}.
 */
class ShenyuPluginCatalogOrderingTest {

    private static final String EARLY = "ordering-early";

    private static final String TARGET = "ordering-target";

    private static final String ANCHORED = "ordering-anchored";

    private static final String SAME_BUCKET = "ordering-same-bucket";

    private static final String LATE = "ordering-late";

    private static final String CYCLE_A = "ordering-cycle-a";

    private static final String CYCLE_B = "ordering-cycle-b";

    private static final String BEFORE_TARGET = "ordering-before-target";

    private static final String BEFORE_EARLY = "ordering-before-early";

    private static final String BEFORE_LATE = "ordering-before-late";

    private static final String BOTH = "ordering-both";

    @AfterEach
    void clearPluginData() {
        List.of(EARLY, TARGET, ANCHORED, SAME_BUCKET, LATE, CYCLE_A, CYCLE_B)
                .forEach(BaseDataCache.getInstance()::removePluginDataByPluginName);
    }

    @Test
    void shouldFollowAnchoredPluginSortAtRuntime() {
        ShenyuPlugin early = unanchored(EARLY, 10);
        ShenyuPlugin target = unanchored(TARGET, 90);
        ShenyuPlugin anchored = after(ANCHORED, 91, TARGET);
        ShenyuPlugin sameBucket = unanchored(SAME_BUCKET, 95);
        ShenyuPlugin late = unanchored(LATE, 100);
        BaseDataCache cache = BaseDataCache.getInstance();
        cache.cachePluginData(PluginData.builder().name(TARGET).sort(500).enabled(true).build());
        cache.cachePluginData(PluginData.builder().name(SAME_BUCKET).sort(500).enabled(true).build());
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(
                List.of(anchored, late, sameBucket, target, early), (key, message) -> { });

        assertOrder(catalog.sortEnabledPlugins(null), EARLY, LATE, TARGET, ANCHORED, SAME_BUCKET);

        cache.cachePluginData(PluginData.builder().name(TARGET).sort(5).enabled(true).build());
        assertOrder(catalog.sortEnabledPlugins(TARGET), TARGET, ANCHORED, EARLY, LATE, SAME_BUCKET);
    }

    @Test
    void shouldSortMissingTargetNormallyAndIgnoreCycles() {
        ShenyuPlugin early = unanchored(EARLY, 10);
        ShenyuPlugin cycleA = after(CYCLE_A, 20, CYCLE_B);
        ShenyuPlugin cycleB = after(CYCLE_B, 30, CYCLE_A);
        ShenyuPlugin orphan = after(ANCHORED, 91, TARGET);
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(
                List.of(orphan, cycleB, early, cycleA), (key, message) -> { });

        assertOrder(catalog.sortEnabledPlugins(null), EARLY, ANCHORED, CYCLE_A, CYCLE_B);
    }

    @Test
    void shouldIgnoreMissingTargetAndAnchorToEnabledTarget() {
        ShenyuPlugin early = unanchored(EARLY, 10);
        ShenyuPlugin target = unanchored(TARGET, 20);
        ShenyuPlugin late = unanchored(LATE, 30);
        ShenyuPlugin afterWithMissing = after(ANCHORED, 40, TARGET, SAME_BUCKET);
        ShenyuPlugin beforeWithMissing = before(BEFORE_EARLY, 50, TARGET, SAME_BUCKET);
        ShenyuPluginCatalog afterCatalog = new ShenyuPluginCatalog(
                List.of(afterWithMissing, late, target, early), (key, message) -> { });
        ShenyuPluginCatalog beforeCatalog = new ShenyuPluginCatalog(
                List.of(beforeWithMissing, late, target, early), (key, message) -> { });

        assertOrder(afterCatalog.sortEnabledPlugins(null), EARLY, TARGET, ANCHORED, LATE);
        assertOrder(beforeCatalog.sortEnabledPlugins(null), EARLY, BEFORE_EARLY, TARGET, LATE);
    }

    @Test
    void shouldInsertBeforeTargetAtRuntime() {
        ShenyuPlugin early = unanchored(EARLY, 10);
        ShenyuPlugin target = unanchored(TARGET, 90);
        ShenyuPlugin beforeLate = before(BEFORE_LATE, 70, TARGET);
        ShenyuPlugin beforeEarly = before(BEFORE_EARLY, 60, TARGET);
        ShenyuPlugin late = unanchored(LATE, 100);
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(
                List.of(beforeLate, late, target, beforeEarly, early), (key, message) -> { });

        assertOrder(catalog.sortEnabledPlugins(null), EARLY, BEFORE_EARLY, BEFORE_LATE, TARGET, LATE);
    }

    @Test
    void shouldInsertBeforeAnchoredTargetAfterItsOwnAnchorIsInserted() {
        ShenyuPlugin early = unanchored(EARLY, 10);
        ShenyuPlugin target = unanchored(TARGET, 80);
        ShenyuPlugin anchoredTarget = after(ANCHORED, 60, TARGET);
        ShenyuPlugin before = before(BEFORE_EARLY, 50, ANCHORED);
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(
                List.of(before, anchoredTarget, target, early), (key, message) -> { });

        assertOrder(catalog.sortEnabledPlugins(null), EARLY, TARGET, BEFORE_EARLY, ANCHORED);
    }

    @Test
    void shouldInsertAfterAllSortAfterTargets() {
        ShenyuPlugin target = unanchored(TARGET, 20);
        ShenyuPlugin otherTarget = unanchored(BEFORE_TARGET, 80);
        ShenyuPlugin anchored = after(ANCHORED, 50, TARGET, BEFORE_TARGET);
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(
                List.of(anchored, otherTarget, target), (key, message) -> { });

        assertOrder(catalog.sortEnabledPlugins(null), TARGET, BEFORE_TARGET, ANCHORED);
    }

    @Test
    void shouldInsertBeforeAllSortBeforeTargets() {
        ShenyuPlugin target = unanchored(TARGET, 20);
        ShenyuPlugin otherTarget = unanchored(BEFORE_TARGET, 80);
        ShenyuPlugin anchored = before(ANCHORED, 50, TARGET, BEFORE_TARGET);
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(
                List.of(anchored, otherTarget, target), (key, message) -> { });

        assertOrder(catalog.sortEnabledPlugins(null), ANCHORED, TARGET, BEFORE_TARGET);
    }

    @Test
    void shouldKeepOrderForPluginsAnchoredAfterSameTarget() {
        ShenyuPlugin target = unanchored(TARGET, 20);
        ShenyuPlugin late = after(LATE, 60, TARGET);
        ShenyuPlugin early = after(EARLY, 40, TARGET);
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(
                List.of(late, early, target), (key, message) -> { });

        assertOrder(catalog.sortEnabledPlugins(null), TARGET, EARLY, LATE);
    }

    @Test
    void shouldSortPluginBetweenWhenBothAnchorsAreSatisfied() {
        ShenyuPlugin targetAfter = unanchored(TARGET, 20);
        ShenyuPlugin targetBefore = unanchored(BEFORE_TARGET, 80);
        ShenyuPlugin both = new OrderedPlugin(BOTH, 50,
                Set.of(TARGET), Set.of(BEFORE_TARGET));
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(
                List.of(both, targetBefore, targetAfter), (key, message) -> { });

        assertOrder(catalog.sortEnabledPlugins(null), TARGET, BOTH, BEFORE_TARGET);
    }

    @Test
    void shouldRejectPluginWhoseBothAnchorsCannotBeSatisfied() {
        ShenyuPlugin incorrectlyBefore = unanchored(BEFORE_TARGET, 20);
        ShenyuPlugin incorrectlyAfter = unanchored(TARGET, 80);
        ShenyuPlugin both = new OrderedPlugin(BOTH, 50,
                Set.of(TARGET), Set.of(BEFORE_TARGET));
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(
                List.of(both, incorrectlyAfter, incorrectlyBefore), (key, message) -> { });

        IllegalStateException exception = assertThrows(IllegalStateException.class,
                () -> catalog.sortEnabledPlugins(null));
        assertTrue(exception.getMessage().contains(BOTH));
        assertTrue(exception.getMessage().contains(TARGET));
        assertTrue(exception.getMessage().contains(BEFORE_TARGET));
    }

    @Test
    void shouldIgnoreMissingTargetForTwoSidedAnchor() {
        ShenyuPlugin both = new OrderedPlugin(BOTH, 50,
                Set.of(TARGET, SAME_BUCKET), Set.of(BEFORE_TARGET));
        ShenyuPlugin target = unanchored(TARGET, 20);
        ShenyuPlugin beforeTarget = unanchored(BEFORE_TARGET, 80);
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(
                List.of(both, target, beforeTarget), (key, message) -> { });

        assertOrder(catalog.sortEnabledPlugins(null), TARGET, BOTH, BEFORE_TARGET);
    }

    @Test
    void shouldTreatTwoSidedAnchorAsSingleSidedWhenOneSideHasNoEnabledTarget() {
        ShenyuPlugin both = new OrderedPlugin(BOTH, 50, Set.of(TARGET), Set.of(SAME_BUCKET));
        ShenyuPlugin late = unanchored(LATE, 100);
        ShenyuPlugin target = unanchored(TARGET, 20);
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(
                List.of(both, late, target), (key, message) -> { });

        assertOrder(catalog.sortEnabledPlugins(null), TARGET, BOTH, LATE);
    }

    private void assertOrder(final List<ShenyuPlugin> plugins, final String... expected) {
        assertEquals(List.of(expected), plugins.stream().map(ShenyuPlugin::named).collect(Collectors.toList()));
    }

    private static OrderedPlugin unanchored(final String name, final int order) {
        return new OrderedPlugin(name, order, Set.of(), Set.of());
    }

    private static OrderedPlugin after(final String name, final int order, final String... targets) {
        return new OrderedPlugin(name, order, Set.of(targets), Set.of());
    }

    private static OrderedPlugin before(final String name, final int order, final String... targets) {
        return new OrderedPlugin(name, order, Set.of(), Set.of(targets));
    }

    private static final class OrderedPlugin implements ShenyuPlugin {

        private final String name;

        private final int order;

        private final Set<String> after;

        private final Set<String> before;

        private OrderedPlugin(final String name, final int order,
                              final Set<String> after, final Set<String> before) {
            this.name = name;
            this.order = order;
            this.after = after;
            this.before = before;
        }

        @Override
        public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
            return Mono.empty();
        }

        @Override
        public int getOrder() {
            return order;
        }

        @Override
        public String named() {
            return name;
        }

        @Override
        public Set<String> sortAfter() {
            return after;
        }

        @Override
        public Set<String> sortBefore() {
            return before;
        }
    }
}

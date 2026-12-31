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

import org.apache.commons.lang3.tuple.Pair;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * The narrowed candidate set and the complete rule list have to give the same
 * answer, and they must not give it differently from each other.
 *
 * <p>The rule index narrows the rules a request evaluates, so the winner is chosen
 * from the narrowed set, while the uniqueness and the cache eligibility are decided
 * over the complete list. This test drives the production matcher with both sets and
 * compares the answers, so a difference between them fails here.</p>
 */
public final class RuleNarrowingEquivalenceTest {

    private static final String TENANT_HEADER = "X-Tenant";

    private static final String PATH = "/api/orders";

    private static final String SELECTOR_ID = "selector-0";

    private TestPlugin plugin;

    private ServerWebExchange exchange;

    /**
     * Loads a production class by name, so that the test can call the private
     * production members the same way the production code does.
     *
     * @param name the fully qualified class name
     * @return the class
     */
    private static Class<?> classOf(final String name) {
        try {
            return Class.forName(name);
        } catch (ClassNotFoundException e) {
            throw new IllegalStateException(e);
        }
    }

    @BeforeEach
    public void setUp() {
        final ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuConfig.class)).thenReturn(new ShenyuConfig());
        SpringBeanUtils.getInstance().setApplicationContext(context);
        plugin = new TestPlugin();
        exchange = MockServerWebExchange.from(
                MockServerHttpRequest.get(PATH).header(TENANT_HEADER, "t1").build());
        final ShenyuContext shenyuContext = mock(ShenyuContext.class);
        exchange.getAttributes().put(Constants.CONTEXT, shenyuContext);
    }

    @AfterEach
    public void tearDown() {
        BaseDataCache.getInstance().cleanRuleData();
        MatchDataCache.getInstance().cleanRuleDataData();
    }

    /**
     * The winner is chosen from the narrowed set, and it is the rule the complete
     * list would have chosen as well.
     */
    @Test
    public void theNarrowedSetChoosesTheSameWinnerAsTheCompleteList() {
        final RuleData winner = tenantRule("t1", 0);
        final RuleData other = tenantRule("t2", 0);

        assertEquals(matchRuleSingle(allRules(winner, other)).idOfWinner(),
                matchRule(narrowedRules(winner, other), allRules(winner, other)).idOfWinner(),
                "the narrowed set must choose the same winner as the complete list");
    }

    /**
     * A rule outside the narrowed set that matches the same request makes the match
     * ambiguous, so the match is not unique even though the narrowed set holds a
     * single rule. That excluded rule cannot win even when it ranks first.
     */
    @Test
    public void aRuleOutsideTheNarrowedSetMakesTheMatchAmbiguous() {
        final RuleData inside = tenantRule("t1", 1);
        final RuleData outside = pathRule("outside", 0);
        final List<RuleData> rules = allRules(inside, outside);
        plugin.setMatchSortFirst(true);

        assertTrue(matchRule(List.of(inside), List.of(inside)).unique(),
                "a single rule must be a unique match");
        assertEquals("outside", matchRuleSingle(rules).idOfWinner(),
                "the fixture must make the excluded rule rank first over all rules");
        final MatchResult narrowed = matchRule(List.of(inside), rules);
        assertEquals("t1", narrowed.idOfWinner(), "the winner must come from the candidates");
        assertFalse(narrowed.unique(),
                "the uniqueness must be decided over the complete list, so a rule outside the narrowed set counts");
    }

    /**
     * The same rule listed twice is one match, so the match stays unique.
     */
    @Test
    public void theSameRuleTwiceIsStillOneMatch() {
        final RuleData rule = tenantRule("t1", 0);
        final RuleData copy = tenantRule("t1", 0);

        assertTrue(matchRule(List.of(rule), allRules(rule, copy)).unique(),
                "the same rule twice must stay unique");
    }

    /**
     * The sort order is read once, so a change of the switch during the match does
     * not split the comparison of that match.
     *
     * <p>The first rule flips the switch when the matcher compares it with the
     * second one, which happens in the middle of the scan. The two rules carry a
     * different specificity, so the two switch values decide the match
     * differently: with the switch on, the lower sort wins and the second rule
     * wins; with the switch off, the higher specificity wins and the first rule
     * wins. A matcher that reads the switch for every comparison would use the
     * new value and pick the first rule. A matcher that reads the switch once
     * keeps the old value and picks the second rule.</p>
     */
    @Test
    public void theSortOrderIsReadOncePerMatch() {
        final RuleData first = new FlippingRule("first", 2);
        final RuleData second = pathRule("second", 1);
        final RuleData other = tenantRule("t2", 0);

        plugin.setMatchSortFirst(true);
        final MatchResult result = matchRule(List.of(first, second), allRules(first, second, other));

        assertFalse(plugin.isMatchSortFirst(),
                "the switch must have been flipped during the match");
        assertEquals("second", result.idOfWinner(),
                "the winner must be decided by the switch value the match started with");
    }

    /**
     * The cache eligibility looks at the complete list: a rule outside the narrowed
     * set that is not decided by the path makes the path a bad cache key.
     */
    @Test
    public void theCacheEligibilityLooksAtTheCompleteList() {
        final RuleData inside = pathRule("inside", 0);
        final RuleData outside = tenantRule("t2", 0);

        final String key = plugin.matchRuleAndExecuteForTest(exchange, List.of(inside), List.of(inside, outside),
                SELECTOR_ID, PATH);

        assertNull(MatchDataCache.getInstance().obtainRuleData(plugin.named(), SELECTOR_ID, key),
                "a rule outside the narrowed set that is not decided by the path must block the cache entry");
    }

    /**
     * The negative cache eligibility looks at the complete list as well.
     */
    @Test
    public void theNegativeCacheEligibilityLooksAtTheCompleteList() {
        final RuleData inside = pathRuleWithOtherPath("inside", 0);
        final RuleData outside = tenantRule("t2", 0);

        final String key = plugin.matchRuleAndExecuteForTest(exchange, List.of(inside), List.of(inside, outside),
                SELECTOR_ID, PATH);

        assertNull(MatchDataCache.getInstance().obtainRuleData(plugin.named(), SELECTOR_ID, key),
                "a rule outside the narrowed set that is not decided by the path must block the negative entry");
    }

    /**
     * A rule outside the narrowed set that is decided by the path does not block the
     * cache entry, so the narrowing does not cost the cache.
     */
    @Test
    public void aPathOnlyRuleOutsideTheNarrowedSetDoesNotBlockTheCache() {
        final RuleData inside = pathRule("inside", 0);
        final RuleData outside = pathRuleWithOtherPath("outside", 0);

        final String key = plugin.matchRuleAndExecuteForTest(exchange, List.of(inside), List.of(inside, outside),
                SELECTOR_ID, PATH);

        assertNotNull(MatchDataCache.getInstance().obtainRuleData(plugin.named(), SELECTOR_ID, key),
                "a rule outside the narrowed set that is decided by the path must not block the cache entry");
    }

    /**
     * A narrower candidate list preserves the result when it still contains the
     * winner and the uniqueness check uses the complete list.
     */
    @Test
    public void theSingleCollectionPathAgreesWithTheTwoCollectionPath() {
        final RuleData first = tenantRule("t1", 0);
        final RuleData second = pathRule("second", 0);
        final List<RuleData> rules = allRules(first, second);

        final MatchResult single = matchRuleSingle(rules);
        final MatchResult pair = matchRule(List.of(first), rules);

        assertEquals(single.idOfWinner(), pair.idOfWinner(),
                "the two paths must choose the same winner");
        assertEquals(single.unique(), pair.unique(),
                "the two paths must compute the same uniqueness");
    }

    private MatchResult matchRule(final Collection<RuleData> candidates, final List<RuleData> allRules) {
        try {
            final Method method = AbstractShenyuPlugin.class
                    .getDeclaredMethod("matchRule", ServerWebExchange.class, Collection.class, Collection.class);
            method.setAccessible(true);
            final Pair<?, ?> pair = (Pair<?, ?>) method.invoke(plugin, exchange, candidates, allRules);
            return new MatchResult((Boolean) pair.getLeft(), (RuleData) pair.getRight());
        } catch (ReflectiveOperationException e) {
            throw new IllegalStateException(e);
        }
    }

    private MatchResult matchRuleSingle(final List<RuleData> rules) {
        try {
            final Method method = AbstractShenyuPlugin.class
                    .getDeclaredMethod("matchRule", ServerWebExchange.class, Collection.class);
            method.setAccessible(true);
            final Pair<?, ?> pair = (Pair<?, ?>) method.invoke(plugin, exchange, rules);
            return new MatchResult((Boolean) pair.getLeft(), (RuleData) pair.getRight());
        } catch (ReflectiveOperationException e) {
            throw new IllegalStateException(e);
        }
    }

    private List<RuleData> allRules(final RuleData... rules) {
        return new ArrayList<>(List.of(rules));
    }

    private List<RuleData> narrowedRules(final RuleData... rules) {
        return List.of(rules);
    }

    private RuleData tenantRule(final String tenant, final int sort) {
        final ConditionData header = new ConditionData();
        header.setParamType("header");
        header.setParamName(TENANT_HEADER);
        header.setOperator("=");
        header.setParamValue(tenant);
        return rule(tenant, sort, MatchModeEnum.AND, List.of(header, pathCondition()));
    }

    private RuleData pathRule(final String id, final int sort) {
        return rule(id, sort, MatchModeEnum.AND, List.of(pathCondition()));
    }

    /**
     * A rule that is decided by the path but not by this request's path, so that it
     * does not match the request.
     *
     * @param id the rule id
     * @param sort the sort
     * @return the rule
     */
    private RuleData pathRuleWithOtherPath(final String id, final int sort) {
        final ConditionData condition = new ConditionData();
        condition.setOperator("match");
        condition.setParamType("uri");
        condition.setParamName("/");
        condition.setParamValue("/other/**");
        return rule(id, sort, MatchModeEnum.AND, List.of(condition));
    }

    private RuleData rule(final String id, final int sort, final MatchModeEnum matchMode, final List<ConditionData> conditions) {
        return RuleData.builder()
                .id(id)
                .name(id)
                .pluginName("SHENYU")
                .selectorId(SELECTOR_ID)
                .sort(sort)
                .enabled(true)
                .matchMode(matchMode.getCode())
                .conditionDataList(conditions)
                .build();
    }

    private ConditionData pathCondition() {
        final ConditionData condition = new ConditionData();
        condition.setOperator("match");
        condition.setParamType("uri");
        condition.setParamName("/");
        condition.setParamValue("/api/**");
        return condition;
    }

    private ConditionData tenantCondition(final String tenant) {
        final ConditionData condition = new ConditionData();
        condition.setOperator("=");
        condition.setParamType("header");
        condition.setParamName(TENANT_HEADER);
        condition.setParamValue(tenant);
        return condition;
    }

    /**
     * A rule that flips the sort-first switch when the matcher compares it with
     * another rule.
     *
     * <p>The matcher compares the rules it has already seen with the rule it is
     * looking at, so the comparison is the point in the middle of the scan where
     * the switch can be changed under the running match.</p>
     */
    private final class FlippingRule extends RuleData {

        private FlippingRule(final String id, final int sort) {
            super();
            setId(id);
            setName(id);
            setPluginName("SHENYU");
            setSelectorId(SELECTOR_ID);
            setSort(sort);
            setEnabled(true);
            setMatchMode(MatchModeEnum.AND.getCode());
            setConditionDataList(new ArrayList<>(List.of(pathCondition(), tenantCondition("t1"))));
            setLogged(false);
            setMatchRestful(false);
        }

        @Override
        public boolean equals(final Object other) {
            plugin.setMatchSortFirst(false);
            return super.equals(other);
        }

        @Override
        public int hashCode() {
            return getId().hashCode();
        }
    }

    /**
     * The result the production matcher returned.
     */
    private static final class MatchResult {

        private final Boolean unique;

        private final RuleData winner;

        private MatchResult(final Boolean unique, final RuleData winner) {
            this.unique = unique;
            this.winner = winner;
        }

        private boolean unique() {
            return Boolean.TRUE.equals(unique);
        }

        private String idOfWinner() {
            return Objects.isNull(winner) ? "none" : winner.getId();
        }
    }

    /**
     * A plugin that exposes the production matcher.
     */
    static class TestPlugin extends AbstractShenyuPlugin {

        @Override
        protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain,
                                        final org.apache.shenyu.common.dto.SelectorData selector,
                                        final RuleData rule) {
            return Mono.empty();
        }

        @Override
        public int getOrder() {
            return 0;
        }

        @Override
        public String named() {
            return "SHENYU";
        }

        /**
         * Sets the sort-first matching mode the production matcher reads.
         *
         * @param sortFirst whether the sort decides before the specificity
         */
        void setMatchSortFirst(final boolean sortFirst) {
            try {
                final Field field = AbstractShenyuPlugin.class.getDeclaredField("matchSortFirst");
                field.setAccessible(true);
                field.set(this, sortFirst);
            } catch (ReflectiveOperationException e) {
                throw new IllegalStateException(e);
            }
        }

        /**
         * Whether the sort-first matching mode is on.
         *
         * @return {@code true} when the sort decides before the specificity
         */
        boolean isMatchSortFirst() {
            try {
                final Field field = AbstractShenyuPlugin.class.getDeclaredField("matchSortFirst");
                field.setAccessible(true);
                final Object value = field.get(this);
                return Boolean.TRUE.equals(value);
            } catch (ReflectiveOperationException e) {
                throw new IllegalStateException(e);
            }
        }

        /**
         * Loads the match configuration, so that the cache settings are available.
         */
        private void initMatchConfig() {
            try {
                final Method method = AbstractShenyuPlugin.class.getDeclaredMethod("initMatchConfig");
                method.setAccessible(true);
                method.invoke(this);
            } catch (ReflectiveOperationException e) {
                throw new IllegalStateException(e);
            }
        }

        /**
         * Runs the production rule matcher with its caching side effects, so that
         * the cache entries can be observed.
         *
         * @param exchange the exchange
         * @param candidates the candidates the winner is chosen from
         * @param allRules the plugin's complete rule list
         * @param selectorId the selector id
         * @param path the request path
         * @return the rule cache key the production code used
         */
        String matchRuleAndExecuteForTest(final ServerWebExchange exchange, final List<RuleData> candidates,
                                          final List<RuleData> allRules, final String selectorId, final String path) {
            initMatchConfig();
            try {
                final Class<?> keysClass = classOf("org.apache.shenyu.plugin.base.AbstractShenyuPlugin$MatchCacheKeys");
                final Method of = keysClass.getDeclaredMethod("of", String.class, boolean.class, boolean.class);
                of.setAccessible(true);
                final Object keys = of.invoke(null, path, false, true);
                final Method method = AbstractShenyuPlugin.class
                        .getDeclaredMethod("defaultMatchRule", ServerWebExchange.class, List.class,
                                List.class, String.class, keysClass);
                method.setAccessible(true);
                method.invoke(this, exchange, candidates, allRules, selectorId, keys);
                final Method ruleKey = keysClass.getDeclaredMethod("ruleKey");
                ruleKey.setAccessible(true);
                return (String) ruleKey.invoke(keys);
            } catch (ReflectiveOperationException e) {
                throw new IllegalStateException(e);
            }
        }
    }
}

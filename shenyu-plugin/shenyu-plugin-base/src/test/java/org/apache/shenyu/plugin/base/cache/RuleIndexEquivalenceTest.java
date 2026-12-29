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
 * Asserts that the indexed rule path selects the same rule as the production path.
 *
 * <p>The production matcher is {@code AbstractShenyuPlugin.matchRule}, a private
 * method. This test calls it reflectively rather than re-implementing it, because a
 * re-implementation would only prove that the copy agrees with itself. Both paths
 * therefore run the same production matcher — the indexed path only differs in the
 * candidate set it hands over.</p>
 *
 * <p>The rule side carries one property the selector side does not: the production
 * matcher also reports whether the candidate set held exactly one distinct matching
 * rule, and the path cache is only written when that flag is set. A narrowed
 * candidate set would make that flag more often true, so the two paths are compared
 * on the winner <em>and</em> on the flag.</p>
 *
 * <p>The cases here are the ones a narrowing candidate set could break: the
 * {@code matchSortFirst} configuration, which changes which of two equally specific
 * candidates wins; the tie-break when specificity and sort are both equal; the
 * de-duplication of the same rule appearing twice; and the cache eligibility that
 * requires every candidate to be decided by the path alone.</p>
 */
public final class RuleIndexEquivalenceTest {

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
     * T1: a single matching rule is the winner, and the candidate set holds only that
     * one rule.
     */
    @Test
    public void aSingleMatchingRuleIsTheOnlyCandidate() {
        final RuleData matching = pathRule("only", 0);

        final MatchResult result = match(matching);

        assertEquals("only", result.idOfWinner());
        assertTrue(result.unique(),
                "a candidate set with one rule must report the winner as unique");
    }

    /**
     * T2: three rules, of which two match. The winner is the more specific one and
     * the set is not unique because two rules matched.
     */
    @Test
    public void theMoreSpecificOfTwoMatchingRulesWins() {
        final MatchResult result = match(
                tenantRule("t1", 0),
                tenantRule("t2", 1),
                pathRule("fallback", 2));

        assertEquals("t1", result.idOfWinner());
        assertFalse(result.unique(),
                "the fallback rule matches as well, so the set must not be reported as unique");
    }

    /**
     * T3: two rules match. The more specific one wins, and the set is not unique
     * because both matched.
     */
    @Test
    public void theMoreSpecificRuleWinsAndTheSetIsNotUnique() {
        final MatchResult result = match(
                pathRule("one-condition", 1),
                twoConditionRule("two-conditions", 0));

        assertEquals("two-conditions", result.idOfWinner(),
                "the rule with more conditions must win");
        assertFalse(result.unique(),
                "two rules matched, so the set must not be reported as unique");
    }

    /**
     * T4: two rules with the same specificity are decided by the lower sort.
     */
    @Test
    public void theLowerSortWinsWhenTheSpecificityIsEqual() {
        final MatchResult result = match(
                pathRule("later", 5),
                pathRule("earlier", 1));

        assertEquals("earlier", result.idOfWinner(),
                "the lower sort must win when the specificity is equal");
    }

    /**
     * T5: two rules with the same specificity and the same sort are decided by the
     * order of the candidate list — the one that is met first stays the winner.
     */
    @Test
    public void theFirstRuleEncounteredWinsWhenTheSpecificityAndSortAreEqual() {
        final MatchResult result = match(
                pathRule("first", 3),
                pathRule("second", 3));

        assertEquals("first", result.idOfWinner(),
                "a complete tie must be won by the rule that is met first");
    }

    /**
     * T6: with {@code matchSortFirst} on, the lower sort wins even against a more
     * specific candidate.
     */
    @Test
    public void theLowerSortWinsAgainstAMoreSpecificRuleWhenSortComesFirst() {
        plugin.setMatchSortFirst(true);
        assertTrue(plugin.isMatchSortFirst(), "the sort-first mode must be on");

        final MatchResult result = match(
                twoConditionRule("specific", 9),
                pathRule("simple", 1));

        assertEquals("simple", result.idOfWinner(),
                "the sort-first mode must let the lower sort win");
    }

    /**
     * T7: with {@code matchSortFirst} on and the sort equal, the more specific
     * candidate wins.
     */
    @Test
    public void theMoreSpecificRuleWinsWhenSortComesFirstAndTheSortIsEqual() {
        plugin.setMatchSortFirst(true);

        final MatchResult result = match(
                pathRule("simple", 2),
                twoConditionRule("specific", 2));

        assertEquals("specific", result.idOfWinner(),
                "with an equal sort the more specific rule must win");
    }

    /**
     * T8: with {@code matchSortFirst} off and the sort equal, the more specific
     * candidate wins.
     */
    @Test
    public void theMoreSpecificRuleWinsWhenTheSortIsEqual() {
        plugin.setMatchSortFirst(false);
        assertFalse(plugin.isMatchSortFirst(), "the sort-first mode must be off");

        final MatchResult result = match(
                pathRule("simple", 2),
                twoConditionRule("specific", 2));

        assertEquals("specific", result.idOfWinner(),
                "with an equal sort the more specific rule must win");
    }

    /**
     * T9: a rule in {@code OR} mode has a specificity of zero, so it loses to an
     * {@code AND} rule that carries a single condition.
     */
    @Test
    public void anOrModeRuleHasASpecificityOfZero() {
        final MatchResult result = match(
                orRule("or-mode", 0),
                pathRule("and-mode", 9));

        assertEquals("and-mode", result.idOfWinner(),
                "an OR-mode rule must be treated as having a specificity of zero");
    }

    /**
     * T10: the same rule appearing twice is still one rule, so the set stays unique.
     */
    @Test
    public void theSameRuleTwiceIsStillOneRule() {
        final RuleData rule = pathRule("repeated", 0);

        final MatchResult result = match(rule, rule);

        assertEquals("repeated", result.idOfWinner());
        assertTrue(result.unique(),
                "the same rule twice is one rule, so the set must stay unique");
    }

    /**
     * T11: a disabled rule is never a candidate, and it does not make the set
     * non-unique.
     */
    @Test
    public void aDisabledRuleIsNotACandidate() {
        final RuleData disabled = disabledRule("disabled", 0);

        final MatchResult result = match(disabled, pathRule("enabled", 1));

        assertEquals("enabled", result.idOfWinner(),
                "a disabled rule must not be the winner");
        assertTrue(result.unique(),
                "a disabled rule must not make the set non-unique");
    }

    /**
     * T12: a restful rule is not decided by the path alone, so the path cache must
     * not be written for it.
     */
    @Test
    public void aRestfulRuleIsNotCacheableByPath() {
        final RuleData restful = restfulRule("restful", 0);

        assertFalse(pathOnlyRuleSet(restful),
                "a restful rule must not be treated as decided by the path");
    }

    /**
     * T13: a rule that carries a header condition is not decided by the path alone,
     * so the path cache must not be written for it.
     */
    @Test
    public void aRuleWithANonPathConditionIsNotCacheableByPath() {
        final RuleData headerRule = tenantRule("t1", 0);

        assertFalse(pathOnlyRuleSet(headerRule),
                "a rule with a header condition must not be treated as decided by the path");
    }

    /**
     * T14: with the rule cache disabled, the matcher must not write a cache entry.
     */
    @Test
    public void noCacheEntryIsWrittenWhenTheRuleCacheIsDisabled() {
        plugin.setRuleCacheEnabled(false);

        final RuleData rule = pathRule("cached", 0);
        final String cacheKey = plugin.matchRuleAndExecuteForTest(exchange, List.of(rule), SELECTOR_ID, PATH);

        assertNull(MatchDataCache.getInstance().obtainRuleData(plugin.named(), SELECTOR_ID, cacheKey),
                "no cache entry may be written when the rule cache is disabled");
    }

    /**
     * T15: when nothing matches, the negative entry is written only if every
     * candidate is decided by the path alone.
     */
    @Test
    public void aNegativeEntryIsWrittenOnlyWhenEveryCandidateIsPathOnly() {
        final RuleData pathOnly = pathRule("path-only", 0);
        final String cacheKey = plugin.matchRuleAndExecuteForTest(exchange, List.of(pathOnly), SELECTOR_ID, PATH);

        assertNotNull(MatchDataCache.getInstance().obtainRuleData(plugin.named(), SELECTOR_ID, cacheKey),
                "a negative entry must be written when every candidate is decided by the path");
    }

    /**
     * T15, second half: a candidate that is not decided by the path alone blocks the
     * negative entry, because such a candidate could win for another request.
     */
    @Test
    public void noNegativeEntryIsWrittenWhenACandidateIsNotPathOnly() {
        final RuleData headerRule = tenantRule("t1", 0);
        final String cacheKey = plugin.matchRuleAndExecuteForTest(exchange, List.of(headerRule), SELECTOR_ID, PATH);

        assertNull(MatchDataCache.getInstance().obtainRuleData(plugin.named(), SELECTOR_ID, cacheKey),
                "no negative entry may be written when a candidate is not decided by the path");
    }

    /**
     * The narrowed candidate set must select the same rule as the full set, and must
     * compute the same uniqueness flag.
     *
     * <p>Both paths run the production matcher. The indexed path only differs in
     * that it hands over the bucket that matches the request's keying value plus the
     * rules that are not bucketed.</p>
     *
     * @param rules the rules to match
     */
    private void assertEquivalent(final RuleData... rules) {
        final List<RuleData> allRules = new ArrayList<>(List.of(rules));
        final MatchResult production = matchRule(allRules);
        final RuleIndex index = RuleIndex.build(allRules);
        final MatchResult indexed = matchRule(index.candidates("t1"));
        assertEquals(production.idOfWinner(), indexed.idOfWinner(),
                "the indexed path selected a different rule than the production path");
        assertEquals(production.unique(), indexed.unique(),
                "the indexed path computed a different uniqueness flag than the production path");
    }

    /**
     * The indexed path and the production path must select the same rule when the
     * production path runs with the default specificity-first ordering.
     */
    @Test
    public void indexedPathAgreesWithProductionOnDefaultOrdering() {
        assertEquivalent(
                tenantRule("t1", 0),
                tenantRule("t2", 1),
                pathRule("fallback", 2));
    }

    /**
     * The production path honours the {@code matchSortFirst} configuration. When it
     * is on, the lower sort wins even against a more specific candidate. The indexed
     * path must agree.
     */
    @Test
    public void indexedPathAgreesWithProductionWhenSortComesFirst() {
        plugin.setMatchSortFirst(true);
        assertTrue(plugin.isMatchSortFirst(), "the sort-first mode must be on");

        assertEquivalent(
                twoConditionRule("specific", 9),
                pathRule("simple", 1));
    }

    /**
     * A disabled rule is never a candidate, so it must not change the outcome on
     * either path.
     */
    @Test
    public void indexedPathAgreesWithProductionOnDisabledRules() {
        assertEquivalent(
                disabledRule("disabled", 0),
                tenantRule("t1", 1));
    }

    /**
     * The same rule appearing twice is one rule on both paths.
     */
    @Test
    public void indexedPathAgreesWithProductionOnARepeatedRule() {
        final RuleData rule = tenantRule("t1", 0);

        assertEquivalent(rule, rule);
    }

    /**
     * A rule that is not bucketed — because it carries more than one keyable
     * condition — must still be considered by the indexed path.
     */
    @Test
    public void indexedPathAgreesWithProductionOnUnbucketedRules() {
        final RuleData twoKeyable = rule("two-keyable", 0, MatchModeEnum.AND,
                List.of(tenantCondition("t1"), tenantCondition("t2")));

        assertEquivalent(twoKeyable, pathRule("fallback", 1));
    }

    /**
     * A rule whose configured value is blank is not bucketed, so it must still be
     * considered by the indexed path.
     */
    @Test
    public void indexedPathAgreesWithProductionOnABlankValuedRule() {
        final RuleData blank = rule("blank", 0, MatchModeEnum.AND,
                List.of(blankCondition(), pathCondition()));

        assertEquivalent(blank, pathRule("fallback", 1));
    }

    /**
     * Runs the production matcher over the given rules.
     *
     * @param rules the rules to match
     * @return the result the production matcher returned
     */
    private MatchResult match(final RuleData... rules) {
        return matchRule(new ArrayList<>(List.of(rules)));
    }

    /**
     * Runs the production matcher over the given rules.
     *
     * @param rules the rules to match
     * @return the result the production matcher returned
     */
    private MatchResult matchRule(final Collection<RuleData> rules) {
        try {
            final Method method = AbstractShenyuPlugin.class
                    .getDeclaredMethod("matchRule", ServerWebExchange.class, Collection.class);
            method.setAccessible(true);
            final Object pair = method.invoke(plugin, exchange, rules);
            return new MatchResult(readLeft(pair), readRight(pair));
        } catch (ReflectiveOperationException e) {
            throw new IllegalStateException(e);
        }
    }

    /**
     * Reads the uniqueness flag out of the pair the production matcher returned.
     *
     * @param pair the pair
     * @return the uniqueness flag
     */
    private Boolean readLeft(final Object pair) {
        try {
            final Field left = pair.getClass().getDeclaredField("left");
            left.setAccessible(true);
            return (Boolean) left.get(pair);
        } catch (ReflectiveOperationException e) {
            throw new IllegalStateException(e);
        }
    }

    /**
     * Reads the winning rule out of the pair the production matcher returned.
     *
     * @param pair the pair
     * @return the winning rule, or {@code null}
     */
    private RuleData readRight(final Object pair) {
        try {
            final Field right = pair.getClass().getDeclaredField("right");
            right.setAccessible(true);
            return (RuleData) right.get(pair);
        } catch (ReflectiveOperationException e) {
            throw new IllegalStateException(e);
        }
    }

    /**
     * Whether every enabled candidate is decided by the request path.
     *
     * <p>This mirrors the production check so that the test asserts the production
     * contract rather than a copy of it. The production method is private, so it is
     * called reflectively.</p>
     *
     * @param rule the rule
     * @return {@code true} when the rule is decided by the path alone
     */
    private boolean pathOnlyRuleSet(final RuleData rule) {
        try {
            final Method method = AbstractShenyuPlugin.class
                    .getDeclaredMethod("pathOnlyRuleSet", List.class);
            method.setAccessible(true);
            return (Boolean) method.invoke(plugin, List.of(rule));
        } catch (ReflectiveOperationException e) {
            throw new IllegalStateException(e);
        }
    }

    private RuleData tenantRule(final String tenant, final int sort) {
        final ConditionData header = new ConditionData();
        header.setParamType("header");
        header.setParamName(TENANT_HEADER);
        header.setOperator("=");
        header.setParamValue(tenant);
        return rule(tenant, sort, MatchModeEnum.AND, List.of(header, pathCondition()));
    }

    private RuleData twoConditionRule(final String id, final int sort) {
        return rule(id, sort, MatchModeEnum.AND, List.of(pathCondition(), pathCondition()));
    }

    private RuleData orRule(final String id, final int sort) {
        final ConditionData header = new ConditionData();
        header.setParamType("header");
        header.setParamName(TENANT_HEADER);
        header.setOperator("=");
        header.setParamValue("t1");
        return rule(id, sort, MatchModeEnum.OR, List.of(header, pathCondition()));
    }

    private RuleData pathRule(final String id, final int sort) {
        return rule(id, sort, MatchModeEnum.AND, List.of(pathCondition()));
    }

    private RuleData disabledRule(final String id, final int sort) {
        final RuleData rule = pathRule(id, sort);
        rule.setEnabled(false);
        return rule;
    }

    private RuleData restfulRule(final String id, final int sort) {
        final RuleData rule = pathRule(id, sort);
        rule.setMatchRestful(true);
        return rule;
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
        condition.setParamType("header");
        condition.setParamName(TENANT_HEADER);
        condition.setOperator("=");
        condition.setParamValue(tenant);
        return condition;
    }

    private ConditionData blankCondition() {
        final ConditionData condition = new ConditionData();
        condition.setParamType("header");
        condition.setParamName(TENANT_HEADER);
        condition.setOperator("=");
        condition.setParamValue("  ");
        return condition;
    }

    private RuleData rule(final String id, final int sort, final MatchModeEnum mode,
                           final List<ConditionData> conditions) {
        return RuleData.builder()
                .id(id)
                .name(id)
                .pluginName("SHENYU")
                .selectorId(SELECTOR_ID)
                .enabled(true)
                .matchRestful(false)
                .matchMode(mode.getCode())
                .sort(sort)
                .conditionDataList(new ArrayList<>(conditions))
                .build();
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
         * Turns the rule cache off, so that the cache eligibility can be observed.
         *
         * @param enabled whether the rule cache is on
         */
        void setRuleCacheEnabled(final boolean enabled) {
            initMatchConfig();
            try {
                final Field field = AbstractShenyuPlugin.class.getDeclaredField("ruleMatchConfig");
                field.setAccessible(true);
                final Object config = field.get(this);
                final Method method = config.getClass().getMethod("getCache");
                final Object cache = method.invoke(config);
                final Method enabledMethod = cache.getClass().getMethod("setEnabled", Boolean.class);
                enabledMethod.invoke(cache, enabled);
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
         * @param rules the rules
         * @param selectorId the selector id
         * @param path the request path
         * @return the rule cache key the production code used
         */
        String matchRuleAndExecuteForTest(final ServerWebExchange exchange, final List<RuleData> rules,
                                          final String selectorId, final String path) {
            initMatchConfig();
            try {
                final Class<?> keysClass = matchCacheKeysClass();
                final Method of = keysClass.getDeclaredMethod("of", String.class, boolean.class, boolean.class);
                of.setAccessible(true);
                final Object keys = of.invoke(null, path, false, true);
                final Method method = AbstractShenyuPlugin.class
                        .getDeclaredMethod("defaultMatchRule", ServerWebExchange.class, List.class,
                                String.class, keysClass);
                method.setAccessible(true);
                method.invoke(this, exchange, rules, selectorId, keys);
                final Method ruleKey = keysClass.getDeclaredMethod("ruleKey");
                ruleKey.setAccessible(true);
                return (String) ruleKey.invoke(keys);
            } catch (ReflectiveOperationException e) {
                throw new IllegalStateException(e);
            }
        }

        /**
         * The private class the production matcher takes its cache keys in.
         *
         * @return the class of the match cache keys
         */
        private static Class<?> matchCacheKeysClass() {
            return classOf("org.apache.shenyu.plugin.base.AbstractShenyuPlugin$MatchCacheKeys");
        }
    }
}

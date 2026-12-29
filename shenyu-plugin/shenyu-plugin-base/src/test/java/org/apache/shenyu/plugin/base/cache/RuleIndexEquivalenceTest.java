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
import org.apache.shenyu.common.config.ShenyuConfig.MatchCacheConfig;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationContext;
import org.springframework.context.support.StaticApplicationContext;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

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

/**
 * Pins the rule index against the production matcher.
 *
 * <p>The rule index buckets the rules of a selector by the value of a single
 * equality condition on a header or a query parameter, and keeps the rules that
 * cannot be bucketed in a general list. A request reads the keying value once,
 * takes that bucket together with the general list, and the production matcher
 * decides the winner over that candidate set.</p>
 *
 * <p>The candidate set is therefore not the rule list. The test runs the
 * production matcher over the complete rule list and over the candidate set the
 * index hands over, and compares the two on the winner and on the uniqueness
 * flag.</p>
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
 * merge order of the bucket and the general list; the de-duplication of the same
 * rule appearing twice; and the cache eligibility that requires every candidate to
 * be decided by the path alone.</p>
 */
public final class RuleIndexEquivalenceTest {

    private static final String TENANT_HEADER = "X-Tenant";

    private static final String PATH = "/api/orders";

    private static final String SELECTOR_ID = "selector-0";

    private static final String PLUGIN_NAME = "SHENYU";

    private TestPlugin plugin;

    private ServerWebExchange exchange;

    private ShenyuConfig shenyuConfig;

    private StaticApplicationContext context;

    private ApplicationContext previousContext;

    @BeforeEach
    public void setUp() {
        previousContext = SpringBeanUtils.getInstance().getApplicationContext();
        shenyuConfig = new ShenyuConfig();
        context = new StaticApplicationContext();
        context.getBeanFactory().registerSingleton("shenyuConfig", shenyuConfig);
        SpringBeanUtils.getInstance().setApplicationContext(context);
        plugin = newPlugin();
        exchange = MockServerWebExchange.from(
                MockServerHttpRequest.get(PATH).header(TENANT_HEADER, "t1").build());
        clearCaches();
        BaseDataCache.getInstance().cachePluginData(
                PluginData.builder().name(PLUGIN_NAME).enabled(true).build());
        BaseDataCache.getInstance().cacheSelectData(selector());
    }

    /**
     * The selector the request matches, so that the request reaches the rule
     * matching.
     *
     * @return the selector
     */
    private SelectorData selector() {
        final SelectorData selector =
                SelectorData.builder()
                        .id(SELECTOR_ID)
                        .pluginName(PLUGIN_NAME)
                        .enabled(true)
                        .logged(false)
                        .matchRestful(false)
                        .continued(true)
                        .matchMode(MatchModeEnum.AND.getCode())
                        .type(1)
                        .conditionList(List.of(pathCondition()))
                        .build();
        return selector;
    }

    @AfterEach
    public void tearDown() {
        clearCaches();
        SpringBeanUtils.getInstance().setApplicationContext(previousContext);
        context.close();
    }

    /**
     * Clears the caches the test observes.
     */
    private void clearCaches() {
        BaseDataCache.getInstance().cleanRuleData();
        BaseDataCache.getInstance().cleanSelectorData();
        MatchDataCache.getInstance().cleanRuleDataData();
    }

    /**
     * Builds a plugin that has loaded the match configuration.
     *
     * <p>The production matcher reads the matching mode from the field the
     * configuration was loaded into, so the configuration must be loaded before the
     * matcher runs.</p>
     *
     * @return the plugin
     */
    private TestPlugin newPlugin() {
        final TestPlugin created = new TestPlugin();
        created.loadMatchConfig();
        return created;
    }

    /**
     * T1: a single matching rule is the winner, and the set is reported as unique.
     */
    @Test
    public void aSingleMatchingRuleWins() {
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
        shenyuConfig.setMatchSortFirst(true);
        plugin = newPlugin();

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
        shenyuConfig.setMatchSortFirst(true);
        plugin = newPlugin();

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
        shenyuConfig.setMatchSortFirst(false);
        plugin = newPlugin();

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
     *
     * <p>The rule is driven through the public request path, so that the cache
     * eligibility the production code decides is the one under observation.</p>
     */
    @Test
    public void aRestfulRuleIsNotCacheableByPath() {
        final RuleData restful = restfulRule("restful", 0);

        final String cacheKey = executeWithRules(restful);

        assertNull(MatchDataCache.getInstance().obtainRuleData(PLUGIN_NAME, SELECTOR_ID, cacheKey),
                "a restful rule must not be cached by the path");
    }

    /**
     * T13: a rule that carries a header condition is not decided by the path alone,
     * so the path cache must not be written for it.
     */
    @Test
    public void aRuleWithANonPathConditionIsNotCacheableByPath() {
        final RuleData headerRule = tenantRule("t1", 0);

        final String cacheKey = executeWithRules(headerRule);

        assertNull(MatchDataCache.getInstance().obtainRuleData(PLUGIN_NAME, SELECTOR_ID, cacheKey),
                "a rule with a header condition must not be cached by the path");
    }

    /**
     * T14: with the rule cache disabled, the matcher must not write a cache entry.
     */
    @Test
    public void noCacheEntryIsWrittenWhenTheRuleCacheIsDisabled() {
        disableRuleCache();

        final String cacheKey = executeWithRules(pathRule("cached", 0));

        assertNull(MatchDataCache.getInstance().obtainRuleData(PLUGIN_NAME, SELECTOR_ID, cacheKey),
                "no cache entry may be written when the rule cache is disabled");
    }

    /**
     * T15: when nothing matches, the negative entry is written only if every
     * candidate is decided by the path alone.
     *
     * <p>The candidate does not match the request path, so the matcher takes the
     * negative branch and writes the empty entry that records "no rule matched".</p>
     */
    @Test
    public void aNegativeEntryIsWrittenOnlyWhenEveryCandidateIsPathOnly() {
        final RuleData pathOnly = otherPathRule("path-only", 0);

        final String cacheKey = executeWithRules(pathOnly);

        final RuleData cached = MatchDataCache.getInstance().obtainRuleData(PLUGIN_NAME, SELECTOR_ID, cacheKey);
        assertNotNull(cached,
                "a negative entry must be written when every candidate is decided by the path");
        assertNull(cached.getId(),
                "the negative entry must carry no rule id");
    }

    /**
     * T15, second half: a candidate that is not decided by the path alone blocks the
     * negative entry, because such a candidate could win for another request.
     */
    @Test
    public void noNegativeEntryIsWrittenWhenACandidateIsNotPathOnly() {
        final RuleData headerRule = tenantRule("t1", 0);

        final String cacheKey = executeWithRules(headerRule);

        assertNull(MatchDataCache.getInstance().obtainRuleData(PLUGIN_NAME, SELECTOR_ID, cacheKey),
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
        shenyuConfig.setMatchSortFirst(true);
        plugin = newPlugin();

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
     * The candidate set the index hands over must be narrower than the rule list,
     * and the winner must not change because of it.
     *
     * <p>The general rule stands in front of the bucketed rule in the rule list, and
     * both carry two conditions and the same sort, so the tie is decided by the
     * order of the candidate set. The candidate set must keep that order, so the
     * general rule stays the winner.</p>
     */
    @Test
    public void theCandidateSetKeepsTheRuleListOrderWhenTheGeneralRuleComesFirst() {
        final RuleData general = twoConditionRule("general", 0);
        final RuleData bucketed = tenantRule("t1", 0);
        final RuleData otherBucket = tenantRule("t2", 0);
        final List<RuleData> allRules = List.of(general, bucketed, otherBucket);

        final RuleIndex index = RuleIndex.build(allRules);
        assertTrue(index.isPartitionable(), "the index must be partitionable for this case");
        final List<RuleData> candidates = index.candidates("t1");
        assertTrue(candidates.size() < allRules.size(),
                "the candidate set must be narrower than the rule list");
        assertEquals("general", candidates.get(0).getId(),
                "the candidate set must keep the rule list order");
        assertEquals("general", matchRule(candidates).idOfWinner(),
                "the general rule must win the tie because it comes first in the rule list");
        assertEquivalent(general, bucketed, otherBucket);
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
     * <p>The production matcher is private and returns the uniqueness flag next to
     * the winning rule, and the public request path does not report that flag, so
     * the matcher is called reflectively here. Everything else in this test goes
     * through the public path.</p>
     *
     * @param rules the rules to match
     * @return the result the production matcher returned
     */
    private MatchResult matchRule(final Collection<RuleData> rules) {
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

    /**
     * Turns the rule cache off, so that the cache eligibility can be observed.
     */
    private void disableRuleCache() {
        final MatchCacheConfig cache = new MatchCacheConfig();
        cache.setEnabled(false);
        shenyuConfig.getRuleMatchCache().setCache(cache);
        plugin = newPlugin();
    }

    /**
     * Runs the public request path with the given rules and returns the rule cache
     * key the production code used.
     *
     * <p>The cache key carries the configuration generation. The test builds the key
     * from {@code BaseDataCache.getVersion() + ":" + path}, mirroring the
     * production key format.</p>
     *
     * @param rules the rules the matcher sees
     * @return the rule cache key
     */
    private String executeWithRules(final RuleData... rules) {
        for (RuleData rule : rules) {
            rule.setSelectorId(SELECTOR_ID);
            BaseDataCache.getInstance().cacheRuleData(rule);
        }
        plugin.execute(exchange, chain -> Mono.empty()).block();
        return BaseDataCache.getInstance().getVersion() + ":" + PATH;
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

    /**
     * A rule that is decided by the path alone but does not match the request path,
     * so that the matcher takes its negative branch.
     *
     * @param id the rule id
     * @param sort the sort
     * @return the rule
     */
    private RuleData otherPathRule(final String id, final int sort) {
        final ConditionData condition = new ConditionData();
        condition.setOperator("match");
        condition.setParamType("uri");
        condition.setParamName("/");
        condition.setParamValue("/other/**");
        return rule(id, sort, MatchModeEnum.AND, List.of(condition));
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
                .pluginName(PLUGIN_NAME)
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
                                       final SelectorData selector,
                                       final RuleData rule) {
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

        /**
         * Loads the match configuration, so that the production matcher reads the
         * configured matching mode.
         *
         * <p>The production matcher reads {@code matchSortFirst} from the field the
         * configuration was loaded into, so the configuration must be loaded before
         * the matcher runs.</p>
         */
        void loadMatchConfig() {
            try {
                final Method method = AbstractShenyuPlugin.class.getDeclaredMethod("initMatchConfig");
                method.setAccessible(true);
                method.invoke(this);
            } catch (ReflectiveOperationException e) {
                throw new IllegalStateException(e);
            }
        }
    }
}

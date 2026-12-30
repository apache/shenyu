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
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.base.cache.MatchDataCache;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.MockedStatic;
import org.springframework.context.ApplicationContext;
import org.springframework.context.support.StaticApplicationContext;
import org.springframework.http.HttpMethod;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.time.LocalDateTime;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;

/**
 * Positive path cache entries must respect all competing candidates.
 */
class PositiveMatchCacheTest {

    private static final String PLUGIN = "positive-cache-test";

    private final RecordingPlugin plugin = new RecordingPlugin();

    private final StaticApplicationContext context = new StaticApplicationContext();

    private final ShenyuConfig config = new ShenyuConfig();

    private ApplicationContext previousContext;

    @BeforeEach
    void setUp() {
        previousContext = SpringBeanUtils.getInstance().getApplicationContext();
        context.getBeanFactory().registerSingleton("shenyuConfig", config);
        SpringBeanUtils.getInstance().setApplicationContext(context);
        clearCaches();
        BaseDataCache.getInstance().cachePluginData(PluginData.builder().name(PLUGIN).enabled(true).build());
    }

    @AfterEach
    void tearDown() {
        clearCaches();
        SpringBeanUtils.getInstance().setApplicationContext(previousContext);
        context.close();
    }

    @ParameterizedTest
    @ValueSource(strings = {"header", "query", "req_method"})
    void genericSelectorMustNotShadowDynamicCompetitor(final String paramType) {
        SelectorData generic = selector("generic", List.of(uriCondition()), false);
        SelectorData special = selector("special", List.of(uriCondition(), dynamicCondition(paramType)), false);
        BaseDataCache.getInstance().cacheSelectData(generic);
        BaseDataCache.getInstance().cacheSelectData(special);

        execute(false);
        assertSame(generic, plugin.selector);
        execute(true);
        assertSame(special, plugin.selector);
        assertNull(MatchDataCache.getInstance().obtainSelectorData(PLUGIN, selectorCacheKey()));
        MatchDataCache.getInstance().cleanSelectorData();
        execute(true);
        assertSame(special, plugin.selector);
        execute(false);
        assertSame(generic, plugin.selector);
    }

    @ParameterizedTest
    @ValueSource(strings = {"header", "query", "req_method"})
    void genericRuleMustNotShadowDynamicCompetitor(final String paramType) {
        SelectorData selector = selector("selector", List.of(uriCondition()), true);
        RuleData generic = rule("generic", List.of(uriCondition()));
        RuleData special = rule("special", List.of(uriCondition(), dynamicCondition(paramType)));
        BaseDataCache.getInstance().cacheSelectData(selector);
        BaseDataCache.getInstance().cacheRuleData(generic);
        BaseDataCache.getInstance().cacheRuleData(special);

        execute(false);
        assertSame(generic, plugin.rule);
        execute(true);
        assertSame(special, plugin.rule);
        assertNull(MatchDataCache.getInstance().obtainRuleData(PLUGIN, "selector", ruleCacheKey()));
        MatchDataCache.getInstance().cleanRuleDataData();
        execute(true);
        assertSame(special, plugin.rule);
        execute(false);
        assertSame(generic, plugin.rule);
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void onlyEnabledCacheChecksCandidateEligibility(final boolean selectorCacheEnabled) {
        config.getSelectorMatchCache().getCache().setEnabled(selectorCacheEnabled);
        config.getRuleMatchCache().getCache().setEnabled(!selectorCacheEnabled);
        SelectorData selector = spy(selector("selector", List.of(uriCondition()), true));
        RuleData rule = spy(rule("generic", List.of(uriCondition())));
        BaseDataCache.getInstance().cacheSelectData(selector);
        BaseDataCache.getInstance().cacheRuleData(rule);

        execute(false);

        assertSame(selector, plugin.selector);
        assertSame(rule, plugin.rule);
        if (selectorCacheEnabled) {
            assertSame(selector, MatchDataCache.getInstance().obtainSelectorData(PLUGIN, selectorCacheKey()));
            verify(rule, never()).getMatchRestful();
        } else {
            assertSame(rule, MatchDataCache.getInstance().obtainRuleData(PLUGIN, "selector", ruleCacheKey()));
            verify(selector, never()).getMatchRestful();
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void largeRuleSetMatchesByHeaderWithOrWithoutCaching(final boolean cacheEnabled) {
        config.getSelectorMatchCache().getCache().setEnabled(cacheEnabled);
        config.getRuleMatchCache().getCache().setEnabled(cacheEnabled);
        BaseDataCache cache = BaseDataCache.getInstance();
        cache.cacheSelectData(selector("selector", List.of(uriCondition()), true));
        cache.cacheRuleData(rule("fallback", List.of(uriCondition())));
        for (int index = 1; index < 100; index++) {
            String tenant = "tenant-" + index;
            cache.cacheRuleData(rule(tenant, List.of(uriCondition(), condition("header", "X-Tenant", tenant))));
        }

        for (int pass = 0; pass < 2; pass++) {
            for (int index = 1; index < 100; index++) {
                assertMatchedRule("unconfigured", "fallback");
                String tenant = "tenant-" + index;
                assertMatchedRule(tenant, tenant);
            }
        }

        int executions = plugin.executions;
        plugin.execute(MockServerWebExchange.from(MockServerHttpRequest.get("/unmatched").header("X-Tenant", "tenant-99")),
                exchange -> Mono.empty()).block();
        assertEquals(executions, plugin.executions);
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void matchingRequiresBothTenantHeaderAndQuery(final boolean cacheEnabled) {
        config.getSelectorMatchCache().getCache().setEnabled(cacheEnabled);
        config.getRuleMatchCache().getCache().setEnabled(cacheEnabled);
        BaseDataCache cache = BaseDataCache.getInstance();
        cache.cacheSelectData(selector("selector", List.of(uriCondition()), true));
        cache.cacheRuleData(rule("fallback", List.of(uriCondition())));
        cache.cacheRuleData(rule("special", List.of(uriCondition(), dynamicCondition("header"), dynamicCondition("query"))));

        assertMatchedRule(MockServerHttpRequest.get("/x?tenant=a").header("X-Tenant", "a").build(), "special");
        assertMatchedRule(MockServerHttpRequest.get("/x?tenant=b").header("X-Tenant", "a").build(), "fallback");
        assertMatchedRule(MockServerHttpRequest.get("/x?tenant=a").build(), "fallback");
        assertMatchedRule("a", "fallback");
        assertMatchedRule(MockServerHttpRequest.get("/x?tenant=a").header("X-Tenant", "a").build(), "special");
    }

    private void assertMatchedRule(final String tenant, final String expectedRule) {
        assertMatchedRule(MockServerHttpRequest.get("/x").header("X-Tenant", tenant).build(), expectedRule);
    }

    private void assertMatchedRule(final MockServerHttpRequest request, final String expectedRule) {
        int executions = plugin.executions;
        plugin.execute(MockServerWebExchange.from(request), exchange -> Mono.empty()).block();
        assertEquals(executions + 1, plugin.executions);
        assertEquals(expectedRule, plugin.rule.getId());
    }

    @ParameterizedTest
    @CsvSource({"false,false", "false,true", "true,false", "true,true"})
    void pathOnlyCandidatesStillCacheWithDisabledDynamicCompetitors(final boolean sortFirst, final boolean includeDisabled) {
        config.setMatchSortFirst(sortFirst);
        SelectorData generic = selector("generic", List.of(uriCondition()), true);
        RuleData genericRule = rule("generic", List.of(uriCondition()));
        genericRule.setSelectorId(generic.getId());
        BaseDataCache.getInstance().cacheSelectData(generic);
        BaseDataCache.getInstance().cacheRuleData(genericRule);
        BaseDataCache.getInstance().cacheSelectData(selector("other", List.of(condition("uri", "/", "/other")), false));
        RuleData otherRule = rule("other", List.of(condition("uri", "/", "/other")));
        otherRule.setSelectorId(generic.getId());
        BaseDataCache.getInstance().cacheRuleData(otherRule);
        if (includeDisabled) {
            SelectorData disabled = selector("disabled", List.of(uriCondition(), dynamicCondition("header")), false);
            disabled.setEnabled(false);
            BaseDataCache.getInstance().cacheSelectData(disabled);
            RuleData disabledRule = rule("disabled", List.of(uriCondition(), dynamicCondition("header")));
            disabledRule.setEnabled(false);
            disabledRule.setSelectorId(generic.getId());
            BaseDataCache.getInstance().cacheRuleData(disabledRule);
        }
        execute(false);
        assertSame(generic, MatchDataCache.getInstance().obtainSelectorData(PLUGIN, selectorCacheKey()));
        assertSame(genericRule, MatchDataCache.getInstance().obtainRuleData(PLUGIN, generic.getId(), ruleCacheKey()));
        execute(true);
        assertSame(generic, plugin.selector);
        assertSame(genericRule, plugin.rule);
        assertEquals(2, plugin.executions);
    }

    @ParameterizedTest
    @CsvSource({"false,false,false", "false,false,true", "false,true,false", "false,true,true",
            "true,false,false", "true,false,true", "true,true,false", "true,true,true"})
    void configuredPrioritySelectsTheWinnerForOverlappingMatches(final boolean sortFirst, final boolean ruleStage, final boolean cacheEnabled) {
        config.setMatchSortFirst(sortFirst);
        config.getSelectorMatchCache().getCache().setEnabled(cacheEnabled);
        config.getRuleMatchCache().getCache().setEnabled(cacheEnabled);
        prepareStage(ruleStage);
        addCandidate(ruleStage, "disabled", 0, List.of(uriCondition(), dynamicCondition("header")), false);
        addCandidate(ruleStage, "unmatched", 1, List.of(condition("uri", "/", "/other")), true);
        addCandidate(ruleStage, "generic", 10, List.of(uriCondition()), true);
        addCandidate(ruleStage, "specific", 20, List.of(uriCondition(), dynamicCondition("header")), true);

        assertWinner(ruleStage, false, "generic");
        assertWinner(ruleStage, true, sortFirst ? "generic" : "specific");
        assertNull(ruleStage ? MatchDataCache.getInstance().obtainRuleData(PLUGIN, "selector", ruleCacheKey())
                : MatchDataCache.getInstance().obtainSelectorData(PLUGIN, selectorCacheKey()));
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void equalSortUsesSpecificityAndPreservesEncounterOrder(final boolean ruleStage) {
        config.setMatchSortFirst(true);
        prepareStage(ruleStage);
        addCandidate(ruleStage, "generic", 10, List.of(uriCondition()), true);
        addCandidate(ruleStage, "first", 10, List.of(uriCondition(), dynamicCondition("header")), true);
        addCandidate(ruleStage, "second", 10, List.of(uriCondition(), dynamicCondition("header")), true);

        assertWinner(ruleStage, true, "first");
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void fullFlowStillUsesTheLastEnabledRule(final boolean sortFirst) {
        config.setMatchSortFirst(sortFirst);
        SelectorData selector = selector("selector", List.of(), true);
        selector.setType(SelectorTypeEnum.FULL_FLOW.getCode());
        BaseDataCache.getInstance().cacheSelectData(selector);
        addCandidate(true, "first", 10, List.of(uriCondition()), true);
        addCandidate(true, "last-enabled", 20, List.of(), true);
        addCandidate(true, "disabled", 30, List.of(), false);

        assertWinner(true, false, "last-enabled");
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void sortFirstUsesRulesFromTheSelectedSelector(final boolean cacheEnabled) {
        config.setMatchSortFirst(true);
        config.getRuleMatchCache().getCache().setEnabled(cacheEnabled);
        SelectorData fallback = selector("fallback", List.of(uriCondition()), true);
        fallback.setSort(20);
        SelectorData special = selector("special", List.of(dynamicCondition("header")), true);
        special.setMatchMode(MatchModeEnum.OR.getCode());
        special.setSort(10);
        BaseDataCache.getInstance().cacheSelectData(fallback);
        BaseDataCache.getInstance().cacheSelectData(special);
        RuleData fallbackRule = rule("fallback-rule", List.of(uriCondition()));
        fallbackRule.setSelectorId(fallback.getId());
        RuleData specialRule = rule("special-rule", List.of(uriCondition()));
        specialRule.setSelectorId(special.getId());
        BaseDataCache.getInstance().cacheRuleData(fallbackRule);
        BaseDataCache.getInstance().cacheRuleData(specialRule);

        assertWinner(true, false, "fallback-rule");
        assertWinner(true, true, "special-rule");
        assertWinner(true, false, "fallback-rule");
    }

    @ParameterizedTest
    @CsvSource({"false,false", "false,true", "true,false", "true,true"})
    void sortUpdatesUseTheCurrentPriorityWithOrWithoutCaching(final boolean ruleStage, final boolean cacheEnabled) {
        config.setMatchSortFirst(true);
        config.getSelectorMatchCache().getCache().setEnabled(cacheEnabled);
        config.getRuleMatchCache().getCache().setEnabled(cacheEnabled);
        prepareStage(ruleStage);
        ConditionData anyPath = condition("uri", "/", "/**");
        anyPath.setOperator("match");
        List<ConditionData> specificConditions = List.of(uriCondition(), anyPath);
        addCandidate(ruleStage, "generic", 10, List.of(uriCondition()), true);
        addCandidate(ruleStage, "specific", 20, specificConditions, true);
        assertWinner(ruleStage, false, "generic");
        assertWinner(ruleStage, false, "generic");

        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(), config.getSelectorMatchCache(), config.getRuleMatchCache());
        if (ruleStage) {
            RuleData updated = rule("specific", specificConditions);
            updated.setSort(5);
            subscriber.onRuleSubscribe(updated);
        } else {
            SelectorData updated = selector("specific", specificConditions, false);
            updated.setSort(5);
            subscriber.onSelectorSubscribe(updated);
        }
        assertWinner(ruleStage, false, "specific");
    }

    @Test
    void selectorSortUpdateInvalidatesWarmedCache() {
        config.setMatchSortFirst(true);
        config.getSelectorMatchCache().getCache().setEnabled(true);
        List<ConditionData> conditions = List.of(uriCondition());
        SelectorData original = selector("selector", conditions, false);
        original.setSort(10);
        BaseDataCache.getInstance().cacheSelectData(original);
        MatchDataCache cache = MatchDataCache.getInstance();

        execute(false);
        assertSame(original, cache.obtainSelectorData(PLUGIN, selectorCacheKey()));

        SelectorData updated = selector(original.getId(), conditions, false);
        updated.setSort(5);
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(), config.getSelectorMatchCache(), config.getRuleMatchCache());
        subscriber.onSelectorSubscribe(updated);
        assertNull(cache.obtainSelectorData(PLUGIN, selectorCacheKey()));

        execute(false);
        assertSame(updated, plugin.selector);
        assertSame(updated, cache.obtainSelectorData(PLUGIN, selectorCacheKey()));
    }

    @Test
    void ruleSortUpdateInvalidatesWarmedCache() {
        config.setMatchSortFirst(true);
        config.getRuleMatchCache().getCache().setEnabled(true);
        List<ConditionData> conditions = List.of(uriCondition());
        BaseDataCache.getInstance().cacheSelectData(selector("selector", conditions, true));
        RuleData original = rule("rule", conditions);
        original.setSort(10);
        BaseDataCache.getInstance().cacheRuleData(original);
        MatchDataCache cache = MatchDataCache.getInstance();

        execute(false);
        assertSame(original, cache.obtainRuleData(PLUGIN, "selector", ruleCacheKey()));

        RuleData updated = rule(original.getId(), conditions);
        updated.setSort(5);
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(), config.getSelectorMatchCache(), config.getRuleMatchCache());
        subscriber.onRuleSubscribe(updated);
        assertNull(cache.obtainRuleData(PLUGIN, "selector", ruleCacheKey()));

        execute(false);
        assertSame(updated, plugin.rule);
        assertSame(updated, cache.obtainRuleData(PLUGIN, "selector", ruleCacheKey()));
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void retriesInitializationWhenEitherCacheConfigurationWasMissing(final boolean selectorCacheMissing) {
        ShenyuConfig.SelectorMatchCache selectorConfig = config.getSelectorMatchCache();
        ShenyuConfig.RuleMatchCache ruleConfig = config.getRuleMatchCache();
        config.setSelectorMatchCache(selectorCacheMissing ? null : selectorConfig);
        config.setRuleMatchCache(selectorCacheMissing ? ruleConfig : null);
        BaseDataCache cache = BaseDataCache.getInstance();
        // Initialize while the plugin is disabled so the first execution does not use the caches.
        cache.cachePluginData(PluginData.builder().name(PLUGIN).enabled(false).build());
        execute(false);

        config.setSelectorMatchCache(selectorConfig);
        config.setRuleMatchCache(ruleConfig);
        cache.cachePluginData(PluginData.builder().name(PLUGIN).enabled(true).build());
        SelectorData selector = selector("selector", List.of(uriCondition()), true);
        RuleData rule = rule("rule", List.of(uriCondition()));
        cache.cacheSelectData(selector);
        cache.cacheRuleData(rule);

        execute(false);
        assertSame(selector, plugin.selector);
        assertSame(rule, plugin.rule);
    }

    private void prepareStage(final boolean ruleStage) {
        if (ruleStage) {
            BaseDataCache.getInstance().cacheSelectData(selector("selector", List.of(uriCondition()), true));
        }
    }

    private void addCandidate(final boolean ruleStage, final String id, final int sort, final List<ConditionData> conditions, final boolean enabled) {
        if (ruleStage) {
            RuleData candidate = rule(id, conditions);
            candidate.setSort(sort);
            candidate.setEnabled(enabled);
            BaseDataCache.getInstance().cacheRuleData(candidate);
        } else {
            SelectorData candidate = selector(id, conditions, false);
            candidate.setSort(sort);
            candidate.setEnabled(enabled);
            BaseDataCache.getInstance().cacheSelectData(candidate);
        }
    }

    private void assertWinner(final boolean ruleStage, final boolean special, final String expected) {
        execute(special);
        assertEquals(expected, ruleStage ? plugin.rule.getId() : plugin.selector.getId());
    }

    @ParameterizedTest
    @CsvSource({"TimeAfter,false", "TimeAfter,true", "TimeBefore,false", "TimeBefore,true"})
    void uriTimePredicatesMustNotMakePositiveResultsReusable(final String operator, final boolean continued) {
        LocalDateTime boundary = LocalDateTime.of(2026, 1, 1, 12, 0);
        ConditionData timed = condition("uri", "", "2026-01-01 12:00:00");
        timed.setOperator(operator);
        SelectorData genericSelector = selector("selector", List.of(uriCondition()), continued);
        BaseDataCache.getInstance().cacheSelectData(genericSelector);
        if (continued) {
            BaseDataCache.getInstance().cacheRuleData(rule("generic", List.of(uriCondition())));
            BaseDataCache.getInstance().cacheRuleData(rule("special", List.of(uriCondition(), timed)));
        } else {
            BaseDataCache.getInstance().cacheSelectData(selector("special", List.of(uriCondition(), timed), false));
        }
        try (MockedStatic<LocalDateTime> time = mockStatic(LocalDateTime.class, CALLS_REAL_METHODS)) {
            time.when(LocalDateTime::now).thenReturn("TimeAfter".equals(operator) ? boundary.minusSeconds(1) : boundary.plusSeconds(1));
            execute(false);
            assertEquals(continued ? "generic" : "selector", continued ? plugin.rule.getId() : plugin.selector.getId());
            time.when(LocalDateTime::now).thenReturn("TimeAfter".equals(operator) ? boundary.plusSeconds(1) : boundary.minusSeconds(1));
            execute(false);
            assertEquals("special", continued ? plugin.rule.getId() : plugin.selector.getId());
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void pathCacheMustUseTheSameRewrittenUriAsMatching(final boolean continued) {
        ConditionData first = condition("uri", "/", "/rewritten/a");
        ConditionData second = condition("uri", "/", "/rewritten/b");
        if (continued) {
            ConditionData either = condition("uri", "/", "/rewritten/**");
            either.setOperator("match");
            BaseDataCache.getInstance().cacheSelectData(selector("selector", List.of(either), true));
            BaseDataCache.getInstance().cacheRuleData(rule("first", List.of(first)));
            BaseDataCache.getInstance().cacheRuleData(rule("second", List.of(second)));
        } else {
            BaseDataCache.getInstance().cacheSelectData(selector("first", List.of(first), false));
            BaseDataCache.getInstance().cacheSelectData(selector("second", List.of(second), false));
        }
        executeRewritten("/a");
        assertEquals("first", continued ? plugin.rule.getId() : plugin.selector.getId());
        executeRewritten("/b");
        assertEquals("second", continued ? plugin.rule.getId() : plugin.selector.getId());
        executeRewritten("/a");
        assertEquals("first", continued ? plugin.rule.getId() : plugin.selector.getId());
    }

    private void executeRewritten(final String realUrl) {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/entry"));
        ShenyuContext context = new ShenyuContext();
        context.setRealUrl(realUrl);
        exchange.getAttributes().put(Constants.CONTEXT, context);
        exchange.getAttributes().put(Constants.CONTEXT_PATH, "/rewritten");
        plugin.execute(exchange, next -> Mono.empty()).block();
    }

    private void execute(final boolean special) {
        plugin.execute(MockServerWebExchange.from(MockServerHttpRequest.method(special ? HttpMethod.POST : HttpMethod.GET,
                special ? "/x?tenant=a" : "/x?tenant=b").header("X-Tenant", special ? "a" : "b")), exchange -> Mono.empty()).block();
    }

    private SelectorData selector(final String id, final List<ConditionData> conditions, final boolean continued) {
        return SelectorData.builder().id(id).pluginName(PLUGIN).enabled(true).logged(false).matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode()).matchMode(0).sort(0).continued(continued).conditionList(conditions).build();
    }

    private RuleData rule(final String id, final List<ConditionData> conditions) {
        return RuleData.builder().id(id).selectorId("selector").pluginName(PLUGIN).enabled(true).logged(false)
                .matchRestful(false).matchMode(0).sort(0).conditionDataList(conditions).build();
    }

    private ConditionData uriCondition() {
        return condition("uri", "/", "/x");
    }

    private ConditionData dynamicCondition(final String type) {
        return condition(type, "header".equals(type) ? "X-Tenant" : "tenant", "req_method".equals(type) ? "POST" : "a");
    }

    private ConditionData condition(final String type, final String name, final String value) {
        ConditionData condition = new ConditionData();
        condition.setParamType(type);
        condition.setParamName(name);
        condition.setOperator("=");
        condition.setParamValue(value);
        return condition;
    }

    private void clearCaches() {
        BaseDataCache.getInstance().cleanPluginData();
        BaseDataCache.getInstance().cleanSelectorData();
        BaseDataCache.getInstance().cleanRuleData();
        MatchDataCache.getInstance().cleanSelectorData();
        MatchDataCache.getInstance().cleanRuleDataData();
    }

    /**
     * The match cache key of the selector, which carries the configuration generation.
     *
     * @return the cache key
     */
    private String selectorCacheKey() {
        return BaseDataCache.getInstance().getVersion() + ":/x";
    }

    /**
     * The path part of the match cache key of a rule, which carries the configuration
     * generation. The selector id is added by the cache itself, so the path part is
     * the same as the selector key.
     *
     * @return the path part of the cache key
     */
    private String ruleCacheKey() {
        return selectorCacheKey();
    }

    private static final class RecordingPlugin extends AbstractShenyuPlugin {

        private SelectorData selector;

        private RuleData rule;

        private int executions;

        @Override
        protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selectorData, final RuleData ruleData) {
            selector = selectorData;
            rule = ruleData;
            executions++;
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
    }
}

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

package org.apache.shenyu.plugin.base.match;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.MatchDataCache;
import org.apache.shenyu.plugin.base.match.SelectorRuleMatchObservation.CacheResolution;
import org.apache.shenyu.plugin.base.match.SelectorRuleMatchObservation.Decision;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvFileSource;
import org.springframework.context.ApplicationContext;
import org.springframework.context.support.StaticApplicationContext;
import org.springframework.http.HttpCookie;
import org.springframework.http.HttpMethod;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;
import reactor.test.publisher.PublisherProbe;

import java.net.URI;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Compares the observed decision with the actual plugin dispatch for the shared orders requests.
 */
final class RequestMatchingCorpusTest {

    private static final String PLUGIN = "divide";

    private static final String NAMESPACE = "orders-dev";

    private static final String SELECTOR = "orders";

    private final ShenyuConfig config = new ShenyuConfig();

    private final StaticApplicationContext context = new StaticApplicationContext();

    private final RecordingPlugin plugin = new RecordingPlugin();

    private final List<SelectorRuleMatchObservation> observations = new ArrayList<>();

    private ApplicationContext previousContext;

    private SelectorRuleMatchObserver previousObserver;

    @BeforeEach
    void setUp() {
        previousContext = SpringBeanUtils.getInstance().getApplicationContext();
        previousObserver = SelectorRuleMatchObserverHolder.get();
        context.getBeanFactory().registerSingleton("shenyuConfig", config);
        SpringBeanUtils.getInstance().setApplicationContext(context);
        SelectorRuleMatchObserverHolder.register(observations::add);
        clearOrdersData();
    }

    @AfterEach
    void tearDown() {
        clearOrdersData();
        if (Objects.isNull(previousObserver)) {
            SelectorRuleMatchObserverHolder.unregister();
        } else {
            SelectorRuleMatchObserverHolder.register(previousObserver);
        }
        SpringBeanUtils.getInstance().setApplicationContext(previousContext);
        context.close();
    }

    @ParameterizedTest(name = "{0}")
    @CsvFileSource(resources = "/matching/orders-requests.csv", nullValues = "null")
    void matchesOrdersRequest(final String scenario, final String method, final String rawPath, final String region,
                              final String version, final String mode, final boolean sortFirst, final Decision decision,
                              final String selectorId, final String ruleId) {
        config.setMatchSortFirst(sortFirst);
        config.getSelectorMatchCache().getCache().setEnabled(false);
        config.getRuleMatchCache().getCache().setEnabled(false);
        publishOrders(scenario);

        SelectorRuleMatchObservation event = execute(request(method, rawPath, region, version, mode), selectorId, ruleId);
        assertEquals(decision, event.getDecision());
        assertEquals(Constants.DEFAULT_RULE.equals(ruleId), event.isDefaultRule());
        assertEquals(CacheResolution.NOT_CONSULTED, event.getSelectorCache());
        assertEquals(CacheResolution.NOT_CONSULTED, event.getRuleCache());
    }

    @Test
    void rechecksRuleConditionsWhenReusingSelector() {
        config.setMatchSortFirst(false);
        config.getSelectorMatchCache().getCache().setEnabled(true);
        config.getRuleMatchCache().getCache().setEnabled(true);
        publishOrders("regional");

        assertOrderRule("eu", "v2", "beta", "regional", CacheResolution.EVALUATED);
        assertOrderRule("us", "v2", "beta", "fallback", CacheResolution.POSITIVE_HIT);
        assertOrderRule("eu", "v1", "beta", "fallback", CacheResolution.POSITIVE_HIT);
        assertOrderRule("eu", "v2", "stable", "fallback", CacheResolution.POSITIVE_HIT);
        assertOrderRule("eu", "v2", "beta", "regional", CacheResolution.POSITIVE_HIT);
    }

    private void assertOrderRule(final String region, final String version, final String mode,
                                 final String ruleId, final CacheResolution selectorCache) {
        SelectorRuleMatchObservation event = execute(request("GET", "/orders/42", region, version, mode), SELECTOR, ruleId);
        assertEquals(Decision.SELECTED, event.getDecision());
        assertEquals(selectorCache, event.getSelectorCache());
        assertEquals(CacheResolution.EVALUATED, event.getRuleCache());
    }

    private SelectorRuleMatchObservation execute(final MockServerHttpRequest request, final String selectorId, final String ruleId) {
        observations.clear();
        plugin.selections.clear();
        PublisherProbe<Void> next = PublisherProbe.empty();
        StepVerifier.create(plugin.execute(MockServerWebExchange.from(request), exchange -> next.mono())).verifyComplete();

        assertEquals(1, observations.size());
        SelectorRuleMatchObservation event = observations.get(0);
        assertEquals(selectorId, event.getSelectorId());
        assertEquals(ruleId, event.getRuleId());
        assertEquals(Objects.isNull(ruleId), next.wasSubscribed());
        assertEquals(Objects.isNull(ruleId) ? List.of() : List.of(new Selection(selectorId, ruleId)), plugin.selections);
        return event;
    }

    private MockServerHttpRequest request(final String method, final String rawPath, final String region, final String version, final String mode) {
        // The URI overload preserves the encoded slash and matrix parameter in the raw path.
        URI uri = URI.create("http://localhost" + rawPath + "?version=" + version);
        return MockServerHttpRequest.method(HttpMethod.valueOf(method), uri)
                .header("X-Region", region).cookie(new HttpCookie("mode", mode)).build();
    }

    private void publishOrders(final String scenario) {
        boolean continued = !"default-rule".equals(scenario);
        boolean rulesEnabled = !"all-disabled".equals(scenario);
        SelectorTypeEnum type = "full-flow".equals(scenario) || !rulesEnabled ? SelectorTypeEnum.FULL_FLOW : SelectorTypeEnum.CUSTOM_FLOW;
        BaseDataCache cache = BaseDataCache.getInstance();
        cache.cachePluginData(PluginData.builder().namespaceId(NAMESPACE).name(PLUGIN).enabled(true).build());
        cache.cacheSelectData(SelectorData.builder().namespaceId(NAMESPACE).pluginName(PLUGIN).id(SELECTOR)
                .enabled(true).matchRestful(false).logged(false).type(type.getCode()).continued(continued)
                .matchMode(MatchModeEnum.AND.getCode()).sort(1)
                .conditionList(List.of(condition("uri", "/", "pathPattern", continued ? "/orders/{id}" : "/status"))).build());
        cache.cacheRuleData(rule("fallback", 1, rulesEnabled, MatchModeEnum.AND, condition("req_method", "", "=", "GET")));
        cache.cacheRuleData(rule("regional", 2, rulesEnabled, MatchModeEnum.AND, condition("req_method", "", "=", "GET"),
                condition("header", "X-Region", "=", "eu"), condition("query", "version", "=", "v2"), condition("cookie", "mode", "=", "beta")));
        cache.cacheRuleData(rule("write", 3, rulesEnabled, MatchModeEnum.OR,
                condition("req_method", "", "=", "POST"), condition("req_method", "", "=", "PUT")));
        cache.cacheRuleData(rule("disabled", 4, false, MatchModeEnum.AND, condition("req_method", "", "=", "GET")));
    }

    private RuleData rule(final String id, final int sort, final boolean enabled, final MatchModeEnum mode, final ConditionData... conditions) {
        return RuleData.builder().namespaceId(NAMESPACE).pluginName(PLUGIN).selectorId(SELECTOR).id(id)
                .enabled(enabled).logged(false).matchRestful(false).matchMode(mode.getCode()).sort(sort)
                .conditionDataList(List.of(conditions)).build();
    }

    private ConditionData condition(final String source, final String name, final String operator, final String value) {
        ConditionData condition = new ConditionData();
        condition.setParamType(source);
        condition.setParamName(name);
        condition.setOperator(operator);
        condition.setParamValue(value);
        return condition;
    }

    private void clearOrdersData() {
        BaseDataCache.getInstance().removePluginDataByPluginName(PLUGIN);
        BaseDataCache.getInstance().removeSelectDataByPluginName(PLUGIN);
        BaseDataCache.getInstance().removeRuleDataBySelectorId(SELECTOR);
        MatchDataCache.getInstance().removeSelectorData(PLUGIN);
        MatchDataCache.getInstance().removeRuleData(PLUGIN);
    }

    private record Selection(String selectorId, String ruleId) {
    }

    private static final class RecordingPlugin extends AbstractShenyuPlugin {

        private final List<Selection> selections = new ArrayList<>();

        @Override
        protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain,
                                       final SelectorData selector, final RuleData rule) {
            selections.add(new Selection(selector.getId(), rule.getId()));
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

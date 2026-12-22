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

package org.apache.shenyu.plugin.waf;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.WafHandle;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.waf.handler.WafPluginDataHandler;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link WafPlugin}.
 */
public final class WafPluginTest {

    private WafPlugin wafPluginUnderTest;

    private ServerWebExchange exchange;

    private ShenyuPluginChain chain;

    private SelectorData selectorData;

    private RuleData ruleData;

    @BeforeEach
    public void setUp() {
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        when(context.getBean(ShenyuConfig.class)).thenReturn(new ShenyuConfig());
        SpringBeanUtils springBeanUtils = SpringBeanUtils.getInstance();
        springBeanUtils.setApplicationContext(context);

        final PluginData pluginData =
                new PluginData("pluginId", "pluginName", "{\"model\":\"mix\"}", "0", false, null);
        WafPluginDataHandler wafPluginDataHandler = new WafPluginDataHandler();
        wafPluginDataHandler.handlerPlugin(pluginData);

        exchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost").build());
        chain = mock(ShenyuPluginChain.class);
        when(this.chain.execute(exchange)).thenReturn(Mono.empty());
        selectorData = mock(SelectorData.class);
        ruleData = mock(RuleData.class);
        wafPluginUnderTest = new WafPlugin();
    }

    @Test
    public void testNamed() {
        final String result = wafPluginUnderTest.named();
        assertEquals(PluginEnum.WAF.getName(), result);
    }

    @Test
    public void testGetOrder() {
        final int result = wafPluginUnderTest.getOrder();
        assertEquals(PluginEnum.WAF.getCode(), result);
    }

    @Test
    public void testWafPluginBlackWafModel() {
        final PluginData pluginData =
                new PluginData("pluginId", "pluginName", "{\"model\":\"black\"}", "0", false, null);
        WafPluginDataHandler wafPluginDataHandler = new WafPluginDataHandler();
        wafPluginDataHandler.handlerPlugin(pluginData);
        Mono<Void> execute = wafPluginUnderTest.doExecute(exchange, chain, null, null);
        StepVerifier.create(execute).expectSubscription().verifyComplete();
    }

    @Test
    public void testWafPluginForbidden() {
        Mono<Void> execute = wafPluginUnderTest.doExecute(exchange, chain, null, null);
        StepVerifier.create(execute).expectSubscription().verifyComplete();
    }

    @Test
    public void testWafPluginNotConfiguration() {
        Mono<Void> execute = wafPluginUnderTest.doExecute(exchange, chain, selectorData, ruleData);
        StepVerifier.create(execute).expectSubscription().verifyComplete();
    }

    @Test
    public void testWafPluginReject() {
        ruleData.setId("waf");
        ruleData.setSelectorId("waf");
        WafHandle handle = GsonUtils.getGson().fromJson("{\"permission\":\"reject\",\"statusCode\":\"403\"}", WafHandle.class);
        WafPluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(ruleData), handle);
        Mono<Void> execute = wafPluginUnderTest.doExecute(exchange, chain, selectorData, ruleData);
        StepVerifier.create(execute).expectSubscription().verifyComplete();
        assertEquals(403, exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testWafPluginRejectWithCustomStatusCode() {
        ruleData.setId("waf");
        ruleData.setSelectorId("waf");
        WafHandle handle = GsonUtils.getGson().fromJson("{\"permission\":\"reject\",\"statusCode\":\"404\"}", WafHandle.class);
        WafPluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(ruleData), handle);
        Mono<Void> execute = wafPluginUnderTest.doExecute(exchange, chain, selectorData, ruleData);
        StepVerifier.create(execute).expectSubscription().verifyComplete();
        assertEquals(404, exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testWafPluginRejectWithMalformedStatusCodeFallsBackToForbidden() {
        // stub distinct ids: setId on the mock is a no-op, and the shared "null_null" cache key
        // would leak this handle into the other tests that run against the same key
        when(ruleData.getSelectorId()).thenReturn("waf");
        when(ruleData.getId()).thenReturn("waf-bad-status");
        WafHandle handle = GsonUtils.getGson().fromJson("{\"permission\":\"reject\",\"statusCode\":\"forbidden\"}", WafHandle.class);
        WafPluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(ruleData), handle);
        Mono<Void> execute = wafPluginUnderTest.doExecute(exchange, chain, selectorData, ruleData);
        StepVerifier.create(execute).expectSubscription().verifyComplete();
        assertEquals(403, exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testWafPluginRejectWithoutStatusCodeFallsBackToForbidden() {
        // stub distinct ids: setId on the mock is a no-op, and the shared "null_null" cache key
        // would leak this handle into the other tests that run against the same key
        when(ruleData.getSelectorId()).thenReturn("waf");
        when(ruleData.getId()).thenReturn("waf-no-status");
        WafHandle handle = GsonUtils.getGson().fromJson("{\"permission\":\"reject\"}", WafHandle.class);
        WafPluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(ruleData), handle);
        Mono<Void> execute = wafPluginUnderTest.doExecute(exchange, chain, selectorData, ruleData);
        StepVerifier.create(execute).expectSubscription().verifyComplete();
        assertEquals(403, exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testWafPluginAllow() {
        ruleData.setId("waf");
        ruleData.setSelectorId("waf");
        WafHandle handle = GsonUtils.getGson().fromJson("{\"permission\":\"allow\",\"statusCode\":\"0\"}", WafHandle.class);
        WafPluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(ruleData), handle);
        Mono<Void> execute = wafPluginUnderTest.doExecute(exchange, chain, selectorData, ruleData);
        StepVerifier.create(execute).expectSubscription().verifyComplete();
    }

    @Test
    public void testCheckAllowsWhenWafPluginDisabled() {
        BaseDataCache.getInstance().cachePluginData(PluginData.builder().name(PluginEnum.WAF.getName()).enabled(false).build());
        try {
            final ServerWebExchange checkExchange = MockServerWebExchange.from(MockServerHttpRequest.get("http://localhost/original").build());
            StepVerifier.create(wafPluginUnderTest.check(checkExchange, "/candidate")).expectNext(true).verifyComplete();
            assertEquals("/original", checkExchange.getRequest().getURI().getRawPath());
        } finally {
            BaseDataCache.getInstance().removePluginDataByPluginName(PluginEnum.WAF.getName());
        }
    }

    @Test
    public void testCheckDeniesWhenWafRejectsWithoutSelectorOrRule() {
        new WafPluginDataHandler().handlerPlugin(new PluginData("pluginId", PluginEnum.WAF.getName(), "{\"model\":\"mix\"}", "0", true, null));
        BaseDataCache cache = BaseDataCache.getInstance();
        cache.cachePluginData(PluginData.builder().name(PluginEnum.WAF.getName()).enabled(true).build());
        cache.removeSelectDataByPluginName(PluginEnum.WAF.getName());
        try {
            final ServerWebExchange checkExchange = MockServerWebExchange.from(MockServerHttpRequest.get("http://localhost/original").build());
            StepVerifier.create(wafPluginUnderTest.check(checkExchange, "/candidate")).expectNext(false).verifyComplete();
            assertEquals(403, checkExchange.getResponse().getRawStatusCode());
        } finally {
            cache.removePluginDataByPluginName(PluginEnum.WAF.getName());
        }
    }

    @Test
    public void testCheckUsesCandidatePathForSelectorRuleMatching() {
        final String pluginName = PluginEnum.WAF.getName();
        final String selectorId = "waf-check-selector";
        final String ruleId = "waf-check-rule";
        new WafPluginDataHandler().handlerPlugin(new PluginData("pluginId", pluginName, "{\"model\":\"black\"}", "0", true, null));
        ConditionData uriCondition = new ConditionData();
        uriCondition.setParamType("uri");
        uriCondition.setOperator("=");
        uriCondition.setParamValue("/blocked");
        SelectorData selector = SelectorData.builder().id(selectorId).pluginName(pluginName).enabled(true).continued(true)
                .logged(false).sort(0).type(SelectorTypeEnum.CUSTOM_FLOW.getCode()).matchMode(MatchModeEnum.AND.getCode())
                .conditionList(List.of(uriCondition)).build();
        RuleData rule = RuleData.builder().id(ruleId).pluginName(pluginName).selectorId(selectorId).enabled(true)
                .logged(false).sort(0).matchMode(MatchModeEnum.AND.getCode()).conditionDataList(List.of()).build();
        WafHandle handle = GsonUtils.getGson().fromJson("{\"permission\":\"reject\",\"statusCode\":\"403\"}", WafHandle.class);
        WafPluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(rule), handle);
        BaseDataCache cache = BaseDataCache.getInstance();
        cache.cachePluginData(PluginData.builder().name(pluginName).enabled(true).build());
        cache.cacheSelectData(selector);
        cache.cacheRuleData(rule);
        try {
            final ServerWebExchange blocked = MockServerWebExchange.from(MockServerHttpRequest.get("http://localhost/original").build());
            StepVerifier.create(wafPluginUnderTest.check(blocked, "/blocked")).expectNext(false).verifyComplete();
            final ServerWebExchange allowed = MockServerWebExchange.from(MockServerHttpRequest.get("http://localhost/original").build());
            StepVerifier.create(wafPluginUnderTest.check(allowed, "/other")).expectNext(true).verifyComplete();
        } finally {
            cache.removePluginDataByPluginName(pluginName);
            cache.removeSelectData(selector);
            cache.removeRuleData(rule);
        }
    }
}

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

package org.apache.shenyu.plugin.redirect;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.RedirectHandle;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.DefaultShenyuResult;
import org.apache.shenyu.plugin.api.result.ShenyuResult;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.MatchDataCache;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.waf.handler.WafPluginDataHandler;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.reactive.DispatcherHandler;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.util.List;
import java.util.Objects;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link PostRedirectWafPlugin}.
 */
public final class PostRedirectWafPluginTest {

    private static final String ORIGINAL_PATH = "/original";

    private static final String TARGET_PATH = "/redirected/path";

    private static final String REWRITE_URI = "/rewritten";

    private static final String EXTERNAL_REDIRECT_URI = "https://example.com/target";

    private static final int REJECT_STATUS_CODE = 451;

    private static final String ALLOW_HANDLE = "{\"permission\":\"allow\",\"statusCode\":\"200\"}";

    private static final String REJECT_HANDLE = "{\"permission\":\"reject\",\"statusCode\":\"451\"}";

    private PostRedirectWafPlugin postRedirectWafPlugin;

    private ShenyuPluginChain chain;

    private PluginData previousWafPluginData;

    private SelectorData targetSelector;

    private RuleData targetRule;

    @BeforeEach
    public void setUp() {
        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        when(context.getBean(ShenyuConfig.class)).thenReturn(new ShenyuConfig());
        when(context.getBean(ShenyuResult.class)).thenReturn(new DefaultShenyuResult());
        SpringBeanUtils.getInstance().setApplicationContext(context);

        previousWafPluginData = BaseDataCache.getInstance().obtainPluginData(PluginEnum.WAF.getName());
        PluginData wafPluginData = PluginData.builder()
                .name(PluginEnum.WAF.getName())
                .config("{\"model\":\"mix\"}")
                .enabled(true)
                .build();
        new WafPluginDataHandler().handlerPlugin(wafPluginData);
        BaseDataCache.getInstance().cachePluginData(wafPluginData);

        postRedirectWafPlugin = new PostRedirectWafPlugin();
        chain = mock(ShenyuPluginChain.class);
        when(chain.execute(any())).thenReturn(Mono.empty());
    }

    @AfterEach
    public void tearDown() {
        BaseDataCache cache = BaseDataCache.getInstance();
        removeRule(targetRule);
        if (Objects.nonNull(targetSelector)) {
            cache.removeSelectData(targetSelector);
        }
        MatchDataCache.getInstance().removeSelectorData(PluginEnum.WAF.getName());
        MatchDataCache.getInstance().removeRuleData(PluginEnum.WAF.getName());
        cache.removePluginDataByPluginName(PluginEnum.WAF.getName());
        if (Objects.nonNull(previousWafPluginData)) {
            cache.cachePluginData(previousWafPluginData);
        }
    }

    @Test
    public void testNamedAndGetOrder() {
        assertEquals(PluginEnum.POST_REDIRECT_WAF.getName(), postRedirectWafPlugin.named());
        assertEquals(PluginEnum.POST_REDIRECT_WAF.getCode(), postRedirectWafPlugin.getOrder());
    }

    @Test
    public void testSortAnchors() {
        assertEquals(Set.of(PluginEnum.REDIRECT.getName()), postRedirectWafPlugin.sortAfter());
        assertEquals(Set.of(PluginEnum.REDIRECT_DISPATCHER.getName(), PluginEnum.REQUEST.getName(), PluginEnum.HYSTRIX.getName(),
                PluginEnum.SENTINEL.getName(), PluginEnum.GENERAL_CONTEXT.getName(), PluginEnum.DIVIDE.getName(),
                PluginEnum.SPRING_CLOUD.getName()), postRedirectWafPlugin.sortBefore());
    }

    @Test
    public void testSkipsWhenRedirectHandleIsMissing() {
        ServerWebExchange exchange = exchange();
        exchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        exchange.getAttributes().put(Constants.REWRITE_URI, REWRITE_URI);

        StepVerifier.create(postRedirectWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain).execute(exchange);
        assertNull(exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testSkipsWhenRedirectUriIsNotRootPath() {
        // a reject rule is cached, so a WAF match would answer 451, the check must not run at all
        cacheWafRule(REJECT_HANDLE);
        ServerWebExchange exchange = exchangeWithEffectivePathAndRedirectHandle(EXTERNAL_REDIRECT_URI);

        StepVerifier.create(postRedirectWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain).execute(exchange);
        assertNotNull(exchange.getAttribute(Constants.REDIRECT_HANDLE));
        assertNull(exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testSkipsWhenRedirectUriIsBlank() {
        cacheWafRule(REJECT_HANDLE);
        ServerWebExchange exchange = exchangeWithEffectivePathAndRedirectHandle(null);

        StepVerifier.create(postRedirectWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain).execute(exchange);
        assertNull(exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testRejectsWhenNoSelectorOrRuleMatchesInMixModel() {
        ServerWebExchange exchange = exchangeWithEffectivePathAndRedirectHandle(TARGET_PATH);

        StepVerifier.create(postRedirectWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain, never()).execute(any());
        assertEquals(403, exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testAllowsWhenBlackModelAndNoSelectorOrRuleMatches() {
        new WafPluginDataHandler().handlerPlugin(PluginData.builder()
                .name(PluginEnum.WAF.getName())
                .config("{\"model\":\"black\"}")
                .enabled(true)
                .build());
        ServerWebExchange exchange = exchangeWithEffectivePathAndRedirectHandle(TARGET_PATH);

        StepVerifier.create(postRedirectWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain).execute(exchange);
        assertNull(exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testRechecksEffectiveRedirectUriAgainstWafRules() {
        cacheWafRule(REJECT_HANDLE);

        ServerWebExchange exchange = exchangeWithEffectivePathAndRedirectHandle(TARGET_PATH);

        StepVerifier.create(postRedirectWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain, never()).execute(any());
        assertEquals(REJECT_STATUS_CODE, exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testContinuesWhenEffectiveRedirectUriIsAllowed() {
        cacheWafRule(ALLOW_HANDLE);

        ServerWebExchange exchange = exchangeWithEffectivePathAndRedirectHandle(TARGET_PATH);

        StepVerifier.create(postRedirectWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain).execute(exchange);
        assertNull(exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testHandleRemainsForRedirectDispatcherAfterWafRecheck() {
        cacheWafRule(ALLOW_HANDLE);
        ServerWebExchange exchange = exchangeWithEffectivePathAndRedirectHandle(TARGET_PATH);
        DispatcherHandler dispatcherHandler = mock(DispatcherHandler.class);
        when(dispatcherHandler.handle(any())).thenReturn(Mono.empty());
        RedirectDispatcherPlugin dispatcherPlugin = new RedirectDispatcherPlugin(dispatcherHandler);

        StepVerifier.create(postRedirectWafPlugin.execute(exchange, nextExchange -> dispatcherPlugin.execute(nextExchange, chain))).verifyComplete();

        verify(dispatcherHandler).handle(any());
        verify(chain, never()).execute(any());
        assertNull(exchange.getAttribute(Constants.REDIRECT_HANDLE));
        assertNull(exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testGetRawPathReturnsRootRedirectUriAndKeepsHandle() {
        ServerWebExchange exchange = exchangeWithRedirectHandle(TARGET_PATH);
        Object redirectHandle = exchange.getAttribute(Constants.REDIRECT_HANDLE);

        assertEquals(TARGET_PATH, postRedirectWafPlugin.getRawPath(exchange));
        assertSame(redirectHandle, exchange.getAttribute(Constants.REDIRECT_HANDLE));
    }

    @Test
    public void testGetRawPathFallsBackWhenRedirectUriIsBlank() {
        ServerWebExchange exchange = exchangeWithRedirectHandle(null);
        exchange.getAttributes().put(Constants.REWRITE_URI, REWRITE_URI);
        Object redirectHandle = exchange.getAttribute(Constants.REDIRECT_HANDLE);

        assertEquals(REWRITE_URI, postRedirectWafPlugin.getRawPath(exchange));
        assertSame(redirectHandle, exchange.getAttribute(Constants.REDIRECT_HANDLE));
    }

    @Test
    public void testGetRawPathFallsBackWhenRedirectUriIsNotRootPath() {
        ServerWebExchange exchange = exchangeWithRedirectHandle(EXTERNAL_REDIRECT_URI);
        Object redirectHandle = exchange.getAttribute(Constants.REDIRECT_HANDLE);

        assertEquals(ORIGINAL_PATH, postRedirectWafPlugin.getRawPath(exchange));
        assertSame(redirectHandle, exchange.getAttribute(Constants.REDIRECT_HANDLE));
    }

    @Test
    public void testGetRawPathFallsBackWhenRedirectHandleIsMissing() {
        assertEquals(ORIGINAL_PATH, postRedirectWafPlugin.getRawPath(exchange()));
    }

    private void cacheWafRule(final String handle) {
        targetSelector = wafSelector("waf-redirect-target-selector", TARGET_PATH, 1);
        targetRule = wafRule("waf-redirect-target-rule", targetSelector, TARGET_PATH, handle);
        WafPluginDataHandler handler = new WafPluginDataHandler();
        handler.handlerRule(targetRule);
        BaseDataCache cache = BaseDataCache.getInstance();
        cache.cacheSelectData(targetSelector);
        cache.cacheRuleData(targetRule);
    }

    private SelectorData wafSelector(final String selectorId, final String path, final int sort) {
        return SelectorData.builder()
                .id(selectorId)
                .pluginName(PluginEnum.WAF.getName())
                .enabled(true)
                .matchMode(MatchModeEnum.AND.getCode())
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .sort(sort)
                .continued(true)
                .logged(true)
                .matchRestful(false)
                .conditionList(List.of(uriCondition(path)))
                .build();
    }

    private RuleData wafRule(final String ruleId, final SelectorData selector, final String path, final String handle) {
        return RuleData.builder()
                .id(ruleId)
                .pluginName(PluginEnum.WAF.getName())
                .selectorId(selector.getId())
                .enabled(true)
                .matchMode(MatchModeEnum.AND.getCode())
                .sort(1)
                .logged(true)
                .matchRestful(false)
                .handle(handle)
                .conditionDataList(List.of(uriCondition(path)))
                .build();
    }

    private ConditionData uriCondition(final String path) {
        ConditionData condition = new ConditionData();
        condition.setParamType(ParamTypeEnum.URI.getName());
        condition.setOperator(OperatorEnum.EQ.getAlias());
        condition.setParamValue(path);
        return condition;
    }

    private void removeRule(final RuleData rule) {
        if (Objects.isNull(rule)) {
            return;
        }
        BaseDataCache.getInstance().removeRuleData(rule);
        WafPluginDataHandler.CACHED_HANDLE.get().removeHandle(CacheKeyUtils.INST.getKey(rule));
    }

    private ServerWebExchange exchangeWithRedirectHandle(final String redirectUri) {
        ServerWebExchange exchange = exchange();
        RedirectHandle redirectHandle = new RedirectHandle();
        redirectHandle.setRedirectURI(redirectUri);
        exchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        exchange.getAttributes().put(Constants.REDIRECT_HANDLE, redirectHandle);
        return exchange;
    }

    private ServerWebExchange exchangeWithEffectivePathAndRedirectHandle(final String redirectUri) {
        ServerWebExchange exchange = exchangeWithRedirectHandle(redirectUri);
        exchange.getAttributes().put(Constants.REWRITE_URI, TARGET_PATH);
        return exchange;
    }

    private ServerWebExchange exchange() {
        return MockServerWebExchange.from(MockServerHttpRequest.get(ORIGINAL_PATH).build());
    }
}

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

package org.apache.shenyu.plugin.rewrite;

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
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.util.List;
import java.util.Objects;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link PostRewriteWafPlugin}.
 */
public final class PostRewriteWafPluginTest {

    private static final String REWRITE_CONTEXT_PATH = "/http";

    private static final String REWRITE_URI = "/test/waf/deny";

    private static final String ORIGINAL_PATH = "/original";

    private static final String TARGET_CONTEXT_PATH = "/replaced";

    private static final String TARGET_URI = "/path";

    private static final String TARGET_PATH = TARGET_CONTEXT_PATH + TARGET_URI;

    private static final String URI_ONLY_TARGET_PATH = "/admin";

    private static final String CONTEXT_ONLY_PREFIX = "/ctx";

    private static final String CONTEXT_ONLY_TARGET_PATH = CONTEXT_ONLY_PREFIX + URI_ONLY_TARGET_PATH;

    private static final int REJECT_STATUS_CODE = 451;

    private static final String ALLOW_HANDLE = "{\"permission\":\"allow\",\"statusCode\":\"200\"}";

    private static final String REJECT_HANDLE = "{\"permission\":\"reject\",\"statusCode\":\"451\"}";

    private PostRewriteWafPlugin postRewriteWafPlugin;

    private ShenyuPluginChain chain;

    private PluginData previousWafPluginData;

    private SelectorData originalSelector;

    private SelectorData targetSelector;

    private RuleData originalRule;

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

        postRewriteWafPlugin = new PostRewriteWafPlugin();
        chain = mock(ShenyuPluginChain.class);
        when(chain.execute(any())).thenReturn(Mono.empty());
    }

    @AfterEach
    public void tearDown() {
        BaseDataCache cache = BaseDataCache.getInstance();
        removeRule(originalRule);
        removeRule(targetRule);
        if (Objects.nonNull(originalSelector)) {
            cache.removeSelectData(originalSelector);
        }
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
        assertEquals(PluginEnum.POST_REWRITE_WAF.getName(), postRewriteWafPlugin.named());
        assertEquals(PluginEnum.POST_REWRITE_WAF.getCode(), postRewriteWafPlugin.getOrder());
    }

    @Test
    public void testSortAnchors() {
        assertEquals(Set.of(PluginEnum.REWRITE.getName()), postRewriteWafPlugin.sortAfter());
        assertEquals(Set.of(PluginEnum.REQUEST.getName(), PluginEnum.HYSTRIX.getName(), PluginEnum.SENTINEL.getName(),
                PluginEnum.GENERAL_CONTEXT.getName(), PluginEnum.DIVIDE.getName(), PluginEnum.SPRING_CLOUD.getName()),
                postRewriteWafPlugin.sortBefore());
    }

    @Test
    public void testSkipsWhenContextIsMissing() {
        ServerWebExchange exchange = exchange();
        exchange.getAttributes().put(Constants.REWRITE_URI, REWRITE_URI);
        exchange.getAttributes().put(Constants.REWRITE_CONTEXT_PATH, REWRITE_CONTEXT_PATH);

        StepVerifier.create(postRewriteWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain).execute(exchange);
        assertNull(exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testSkipsWhenRewriteAttributesAreMissing() {
        ServerWebExchange exchange = exchange();
        exchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());

        StepVerifier.create(postRewriteWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain).execute(exchange);
        assertNull(exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testSkipsWhenOnlyRedirectHandleIsPresent() {
        ServerWebExchange exchange = exchange();
        ShenyuContext context = new ShenyuContext();
        context.setRealUrl(URI_ONLY_TARGET_PATH);
        exchange.getAttributes().put(Constants.CONTEXT, context);
        exchange.getAttributes().put(Constants.CONTEXT_PATH, CONTEXT_ONLY_PREFIX);
        exchange.getAttributes().put(Constants.REDIRECT_HANDLE, new RedirectHandle());

        StepVerifier.create(postRewriteWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain).execute(exchange);
        assertNull(exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testDelegatesToSuperWhenBothRewriteAttributesArePresent() {
        ServerWebExchange exchange = exchange();
        exchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        exchange.getAttributes().put(Constants.REWRITE_CONTEXT_PATH, REWRITE_CONTEXT_PATH);
        exchange.getAttributes().put(Constants.REWRITE_URI, REWRITE_URI);

        StepVerifier.create(postRewriteWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain, never()).execute(any());
        assertEquals(403, exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testRechecksRewrittenRawPathAgainstWafRules() {
        originalSelector = wafSelector("waf-original-selector", ORIGINAL_PATH, 1);
        targetSelector = wafSelector("waf-target-selector", TARGET_PATH, 2);
        originalRule = wafRule("waf-original-rule", originalSelector, ORIGINAL_PATH, ALLOW_HANDLE);
        targetRule = wafRule("waf-target-rule", targetSelector, TARGET_PATH, REJECT_HANDLE);
        WafPluginDataHandler handler = new WafPluginDataHandler();
        handler.handlerRule(originalRule);
        handler.handlerRule(targetRule);
        BaseDataCache cache = BaseDataCache.getInstance();
        cache.cacheSelectData(originalSelector);
        cache.cacheSelectData(targetSelector);
        cache.cacheRuleData(originalRule);
        cache.cacheRuleData(targetRule);

        ServerWebExchange exchange = exchange();
        exchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        exchange.getAttributes().put(Constants.REWRITE_CONTEXT_PATH, TARGET_CONTEXT_PATH);
        exchange.getAttributes().put(Constants.REWRITE_URI, TARGET_URI);

        StepVerifier.create(postRewriteWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain, never()).execute(any());
        assertEquals(REJECT_STATUS_CODE, exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testContinuesWhenRewrittenRawPathIsAllowed() {
        targetSelector = wafSelector("waf-allowed-target-selector", TARGET_PATH, 1);
        targetRule = wafRule("waf-allowed-target-rule", targetSelector, TARGET_PATH, ALLOW_HANDLE);
        WafPluginDataHandler handler = new WafPluginDataHandler();
        handler.handlerRule(targetRule);
        BaseDataCache cache = BaseDataCache.getInstance();
        cache.cacheSelectData(targetSelector);
        cache.cacheRuleData(targetRule);

        ServerWebExchange exchange = exchange();
        exchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        exchange.getAttributes().put(Constants.REWRITE_CONTEXT_PATH, TARGET_CONTEXT_PATH);
        exchange.getAttributes().put(Constants.REWRITE_URI, TARGET_URI);

        StepVerifier.create(postRewriteWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain).execute(exchange);
        assertNull(exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testRechecksRewriteUriWithoutContextPath() {
        originalSelector = wafSelector("waf-uri-only-original-selector", ORIGINAL_PATH, 1);
        targetSelector = wafSelector("waf-uri-only-target-selector", URI_ONLY_TARGET_PATH, 2);
        originalRule = wafRule("waf-uri-only-original-rule", originalSelector, ORIGINAL_PATH, ALLOW_HANDLE);
        targetRule = wafRule("waf-uri-only-target-rule", targetSelector, URI_ONLY_TARGET_PATH, REJECT_HANDLE);
        WafPluginDataHandler handler = new WafPluginDataHandler();
        handler.handlerRule(originalRule);
        handler.handlerRule(targetRule);
        BaseDataCache cache = BaseDataCache.getInstance();
        cache.cacheSelectData(originalSelector);
        cache.cacheSelectData(targetSelector);
        cache.cacheRuleData(originalRule);
        cache.cacheRuleData(targetRule);

        ServerWebExchange exchange = exchange();
        ShenyuContext context = new ShenyuContext();
        context.setRealUrl(ORIGINAL_PATH);
        exchange.getAttributes().put(Constants.CONTEXT, context);
        exchange.getAttributes().put(Constants.REWRITE_URI, URI_ONLY_TARGET_PATH);

        StepVerifier.create(postRewriteWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain, never()).execute(any());
        assertEquals(REJECT_STATUS_CODE, exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testContinuesWhenRewriteUriOnlyIsAllowed() {
        targetSelector = wafSelector("waf-uri-only-allowed-selector", URI_ONLY_TARGET_PATH, 1);
        targetRule = wafRule("waf-uri-only-allowed-rule", targetSelector, URI_ONLY_TARGET_PATH, ALLOW_HANDLE);
        WafPluginDataHandler handler = new WafPluginDataHandler();
        handler.handlerRule(targetRule);
        BaseDataCache cache = BaseDataCache.getInstance();
        cache.cacheSelectData(targetSelector);
        cache.cacheRuleData(targetRule);

        ServerWebExchange exchange = exchange();
        ShenyuContext context = new ShenyuContext();
        context.setRealUrl(ORIGINAL_PATH);
        exchange.getAttributes().put(Constants.CONTEXT, context);
        exchange.getAttributes().put(Constants.REWRITE_URI, URI_ONLY_TARGET_PATH);

        StepVerifier.create(postRewriteWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain).execute(exchange);
        assertNull(exchange.getResponse().getRawStatusCode());
    }

    @Test
    public void testRechecksRewriteContextPathWithoutRewriteUri() {
        targetSelector = wafSelector("waf-context-only-target-selector", CONTEXT_ONLY_TARGET_PATH, 1);
        targetRule = wafRule("waf-context-only-target-rule", targetSelector, CONTEXT_ONLY_TARGET_PATH, REJECT_HANDLE);
        WafPluginDataHandler handler = new WafPluginDataHandler();
        handler.handlerRule(targetRule);
        BaseDataCache cache = BaseDataCache.getInstance();
        cache.cacheSelectData(targetSelector);
        cache.cacheRuleData(targetRule);

        ServerWebExchange exchange = exchange();
        ShenyuContext context = new ShenyuContext();
        context.setRealUrl(URI_ONLY_TARGET_PATH);
        exchange.getAttributes().put(Constants.CONTEXT, context);
        exchange.getAttributes().put(Constants.REWRITE_CONTEXT_PATH, CONTEXT_ONLY_PREFIX);

        StepVerifier.create(postRewriteWafPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain, never()).execute(any());
        assertEquals(REJECT_STATUS_CODE, exchange.getResponse().getRawStatusCode());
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

    private ServerWebExchange exchange() {
        return MockServerWebExchange.from(MockServerHttpRequest.get(ORIGINAL_PATH).build());
    }
}

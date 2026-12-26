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

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.RedirectHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.redirect.handler.RedirectPluginDataHandler;
import org.hamcrest.Matchers;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.is;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * test case for {@link RedirectPlugin}.
 */
@ExtendWith(MockitoExtension.class)
public final class RedirectPluginTest {

    private RedirectPlugin redirectPlugin;

    private ServerWebExchange exchange;

    @Mock
    private ShenyuPluginChain chain;

    @BeforeEach
    public void setUp() {
        exchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost").build());
        redirectPlugin = new RedirectPlugin();
    }

    @Test
    public void testRedirectPluginWithoutHandle() {
        RuleData ruleData = RuleData.builder().selectorId("selector-missing").id("rule-missing").build();
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        StepVerifier.create(redirectPlugin.doExecute(exchange, chain, mock(SelectorData.class), ruleData))
                .verifyComplete();
        verify(chain).execute(exchange);
    }

    @Test
    public void testRootRedirectStashesHandle() {
        RuleData ruleData = RuleData.builder().selectorId("selector-root").id("rule-root")
                .handle("{\"redirectURI\":\"" + Constants.URI_ROOT_PATH_PREFIX + "test\"}").build();
        RedirectHandle redirectHandle = new RedirectHandle();
        redirectHandle.setRedirectURI(Constants.URI_ROOT_PATH_PREFIX + "test");
        RedirectPluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(ruleData), redirectHandle);
        when(chain.execute(exchange)).thenReturn(Mono.empty());

        StepVerifier.create(redirectPlugin.doExecute(exchange, chain, mock(SelectorData.class), ruleData))
                .verifyComplete();

        assertSame(redirectHandle, exchange.getAttribute(Constants.REDIRECT_HANDLE));
        assertFalse(exchange.getResponse().isCommitted());
        assertNull(exchange.getResponse().getHeaders().getFirst(HttpHeaders.LOCATION));
        verify(chain).execute(exchange);
    }

    @Test
    public void testExternalRedirectWritesResponse() {
        RuleData ruleData = RuleData.builder().selectorId("selector-external").id("rule-external")
                .handle("{\"redirectURI\":\"http://test.com/test\"}").build();
        RedirectHandle redirectHandle = new RedirectHandle();
        redirectHandle.setRedirectURI("http://test.com/test");
        RedirectPluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(ruleData), redirectHandle);

        StepVerifier.create(redirectPlugin.doExecute(exchange, chain, mock(SelectorData.class), ruleData))
                .verifyComplete();

        assertThat(exchange.getResponse().getRawStatusCode(), is(HttpStatus.FOUND.value()));
        assertThat(exchange.getResponse().getHeaders().getFirst(HttpHeaders.LOCATION), is("http://test.com/test"));
        assertNull(exchange.getAttribute(Constants.REDIRECT_HANDLE));
        verify(chain, never()).execute(exchange);
    }

    @Test
    public void testGetOrder() {
        final int result = redirectPlugin.getOrder();
        assertThat(PluginEnum.REDIRECT.getCode(), Matchers.is(result));
    }

    @Test
    public void testNamed() {
        final String result = redirectPlugin.named();
        assertThat(PluginEnum.REDIRECT.getName(), Matchers.is(result));
    }

    @Test
    public void testRemoveRuleWithoutHandle() {
        RuleData ruleData = RuleData.builder().selectorId("selector").id("rule")
                .handle("{\"redirectURI\":\"" + Constants.URI_ROOT_PATH_PREFIX + "test\"}").build();
        RedirectPluginDataHandler handler = new RedirectPluginDataHandler();
        handler.handlerRule(ruleData);
        ruleData.setHandle(null);

        handler.removeRule(ruleData);

        assertNull(RedirectPluginDataHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(ruleData)));
    }

}

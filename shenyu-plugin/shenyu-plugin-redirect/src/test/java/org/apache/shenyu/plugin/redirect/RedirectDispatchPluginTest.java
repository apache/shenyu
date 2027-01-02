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
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.reactive.DispatcherHandler;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.net.URI;
import java.util.Set;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.is;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * test case for {@link RedirectDispatcherPlugin}.
 */
@ExtendWith(MockitoExtension.class)
public final class RedirectDispatchPluginTest {

    private RedirectDispatcherPlugin redirectDispatcherPlugin;

    private ServerWebExchange exchange;

    @Mock
    private ShenyuPluginChain chain;

    @Mock
    private DispatcherHandler dispatcherHandler;

    @BeforeEach
    public void setUp() {
        exchange = MockServerWebExchange.from(MockServerHttpRequest.get("http://localhost/original").build());
        redirectDispatcherPlugin = new RedirectDispatcherPlugin(dispatcherHandler);
    }

    @Test
    public void testNoStashedHandlePassesThrough() {
        when(chain.execute(exchange)).thenReturn(Mono.empty());

        StepVerifier.create(redirectDispatcherPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain).execute(exchange);
        verifyNoInteractions(dispatcherHandler);
    }

    @Test
    public void testStashedRootRedirectDispatchesMutatedRequest() {
        RedirectHandle redirectHandle = new RedirectHandle();
        redirectHandle.setRedirectURI(Constants.URI_ROOT_PATH_PREFIX + "test?key=value");
        exchange.getAttributes().put(Constants.REDIRECT_HANDLE, redirectHandle);
        when(dispatcherHandler.handle(any())).thenReturn(Mono.empty());

        StepVerifier.create(redirectDispatcherPlugin.execute(exchange, chain)).verifyComplete();

        ArgumentCaptor<ServerWebExchange> captor = ArgumentCaptor.forClass(ServerWebExchange.class);
        verify(dispatcherHandler).handle(captor.capture());
        assertThat(captor.getValue().getRequest().getURI(),
                is(URI.create(Constants.URI_ROOT_PATH_PREFIX + "test?key=value")));
        assertFalse(exchange.getAttributes().containsKey(Constants.REDIRECT_HANDLE));
        verify(chain, never()).execute(exchange);
    }

    @Test
    public void testStashedNonRootRedirectPassesThrough() {
        RedirectHandle redirectHandle = new RedirectHandle();
        redirectHandle.setRedirectURI("https://example.com/test");
        exchange.getAttributes().put(Constants.REDIRECT_HANDLE, redirectHandle);
        when(chain.execute(exchange)).thenReturn(Mono.empty());

        StepVerifier.create(redirectDispatcherPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain).execute(exchange);
        verifyNoInteractions(dispatcherHandler);
        assertFalse(exchange.getAttributes().containsKey(Constants.REDIRECT_HANDLE));
    }

    @Test
    public void testStashedBlankRedirectPassesThrough() {
        RedirectHandle redirectHandle = new RedirectHandle();
        redirectHandle.setRedirectURI(" ");
        exchange.getAttributes().put(Constants.REDIRECT_HANDLE, redirectHandle);
        when(chain.execute(exchange)).thenReturn(Mono.empty());

        StepVerifier.create(redirectDispatcherPlugin.execute(exchange, chain)).verifyComplete();

        verify(chain).execute(exchange);
        verifyNoInteractions(dispatcherHandler);
    }

    @Test
    public void testRedirectStashIsConsumedByDispatcherOnSameExchange() {
        RuleData ruleData = RuleData.builder().selectorId("selector-flow").id("rule-flow").build();
        RedirectHandle redirectHandle = new RedirectHandle();
        redirectHandle.setRedirectURI(Constants.URI_ROOT_PATH_PREFIX + "target?key=value");
        RedirectPluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(ruleData), redirectHandle);
        ShenyuPluginChain downstream = mock(ShenyuPluginChain.class);
        when(chain.execute(exchange)).thenAnswer(invocation -> redirectDispatcherPlugin.execute(exchange, downstream));
        when(dispatcherHandler.handle(any())).thenReturn(Mono.empty());

        RedirectPlugin redirectPlugin = new RedirectPlugin();
        StepVerifier.create(redirectPlugin.doExecute(exchange, chain, mock(SelectorData.class), ruleData))
                .verifyComplete();

        ArgumentCaptor<ServerWebExchange> captor = ArgumentCaptor.forClass(ServerWebExchange.class);
        verify(dispatcherHandler).handle(captor.capture());
        assertThat(captor.getValue().getRequest().getURI(),
                is(URI.create(Constants.URI_ROOT_PATH_PREFIX + "target?key=value")));
        assertFalse(exchange.getAttributes().containsKey(Constants.REDIRECT_HANDLE));
        verifyNoInteractions(downstream);
        new RedirectPluginDataHandler().removeRule(ruleData);
    }

    @Test
    public void testOrderingMetadata() {
        assertEquals(PluginEnum.REDIRECT_DISPATCHER.getName(), redirectDispatcherPlugin.named());
        assertEquals(PluginEnum.REDIRECT_DISPATCHER.getCode(), redirectDispatcherPlugin.getOrder());
        assertEquals(Set.of(PluginEnum.REDIRECT.getName()), redirectDispatcherPlugin.sortAfter());
        assertEquals(Set.of(PluginEnum.REQUEST.getName(), PluginEnum.HYSTRIX.getName(), PluginEnum.SENTINEL.getName(),
                PluginEnum.GENERAL_CONTEXT.getName(), PluginEnum.DIVIDE.getName(), PluginEnum.SPRING_CLOUD.getName()),
                redirectDispatcherPlugin.sortBefore());
    }

    @Test
    public void testSetOrderUpdatesOrder() {
        int resolvedOrder = PluginEnum.REDIRECT_DISPATCHER.getCode() + 60;

        int previous = redirectDispatcherPlugin.setOrder(resolvedOrder);

        assertEquals(PluginEnum.REDIRECT_DISPATCHER.getCode(), previous);
        assertEquals(resolvedOrder, redirectDispatcherPlugin.getOrder());
    }
}

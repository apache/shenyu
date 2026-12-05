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

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.RewriteHandle;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.base.cache.MetaDataCache;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.rewrite.handler.RewritePluginDataHandler;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.time.Duration;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTimeoutPreemptively;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * RewritePluginTest.
 */
@ExtendWith(MockitoExtension.class)
public final class RewritePluginTest {

    private RewritePlugin rewritePlugin;

    private ServerWebExchange exchange;

    @Mock
    private ShenyuPluginChain chain;

    @BeforeEach
    public void setUp() {
        exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/shenyu/test").build());
        exchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        rewritePlugin = new RewritePlugin();
    }

    @Test
    public void testRewritePlugin() {
        RuleData data = new RuleData();
        data.setHandle("{\"regex\":\"\",\"replace\":\"\"}");
        RewriteHandle rewriteHandle = GsonUtils.getGson().fromJson(data.getHandle(), RewriteHandle.class);
        RewritePluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(data), rewriteHandle);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        SelectorData selectorData = mock(SelectorData.class);
        StepVerifier.create(rewritePlugin.doExecute(exchange, chain, selectorData, data)).expectSubscription().verifyComplete();
        assertTrue(StringUtils.isBlank((String) exchange.getAttributes().get(Constants.REWRITE_URI)));
    }

    @Test
    public void shouldReturnNewURIForRewritePlugin() {
        RuleData data = new RuleData();
        data.setHandle("{\"regex\":\"test\",\"replace\":\"rewrite\"}");
        RewriteHandle rewriteHandle = GsonUtils.getGson().fromJson(data.getHandle(), RewriteHandle.class);
        RewritePluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(data), rewriteHandle);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        SelectorData selectorData = mock(SelectorData.class);
        StepVerifier.create(rewritePlugin.doExecute(exchange, chain, selectorData, data)).expectSubscription().verifyComplete();
        assertEquals("/shenyu/rewrite", exchange.getAttributes().get(Constants.REWRITE_URI));
    }

    @Test
    public void shouldLookUpMetaDataWithoutContextPath() {
        RuleData data = new RuleData();
        data.setHandle("{\"regex\":\"/shenyu/{id}\",\"replace\":\"/target/{id}\",\"rewriteMetaData\":true}");
        RewriteHandle rewriteHandle = GsonUtils.getGson().fromJson(data.getHandle(), RewriteHandle.class);
        RewritePluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(data), rewriteHandle);

        // no context-path plugin in play: neither rewrite nor global context path attribute is set
        final ServerWebExchange rewriteExchange = MockServerWebExchange.from(MockServerHttpRequest.get("/shenyu/123").build());
        rewriteExchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        final MetaData metaData = MetaData.builder().id("meta-1").path("/target/123").rpcType("dubbo").enabled(true).build();
        MetaDataCache.getInstance().initCache("/target/123", metaData, "/target/123");

        when(chain.execute(rewriteExchange)).thenReturn(Mono.empty());
        SelectorData selectorData = mock(SelectorData.class);
        StepVerifier.create(rewritePlugin.doExecute(rewriteExchange, chain, selectorData, data)).expectSubscription().verifyComplete();

        final ShenyuContext context = (ShenyuContext) rewriteExchange.getAttributes().get(Constants.CONTEXT);
        assertEquals("dubbo", context.getRpcType(), "metadata lookup must use the bare rewritten path when no context path exists");
        MetaDataCache.getInstance().clean();
    }

    @Test
    public void shouldRewritePathVariableWithCompleteValue() {
        RuleData data = new RuleData();
        data.setHandle("{\"regex\":\"/shenyu/{id}\",\"replace\":\"/shenyu/{id}\"}");
        RewriteHandle rewriteHandle = GsonUtils.getGson().fromJson(data.getHandle(), RewriteHandle.class);
        RewritePluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(data), rewriteHandle);
        ServerWebExchange rewriteExchange = MockServerWebExchange.from(MockServerHttpRequest.get("/shenyu/123").build());
        rewriteExchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        when(chain.execute(rewriteExchange)).thenReturn(Mono.empty());
        SelectorData selectorData = mock(SelectorData.class);
        StepVerifier.create(rewritePlugin.doExecute(rewriteExchange, chain, selectorData, data)).expectSubscription().verifyComplete();
        assertEquals("/shenyu/123", rewriteExchange.getAttributes().get(Constants.REWRITE_URI));
    }

    @Test
    public void shouldRewriteBoundedNamedCaptureGroup() {
        RuleData data = new RuleData();
        data.setHandle("{\"regex\":\"^/orders/(?<id>[0-9]{4})$\",\"replace\":\"/items/${id}\"}");
        new RewritePluginDataHandler().handlerRule(data);
        ServerWebExchange order = MockServerWebExchange.from(MockServerHttpRequest.get("/orders/1234").build());
        when(chain.execute(order)).thenReturn(Mono.empty());

        StepVerifier.create(rewritePlugin.doExecute(order, chain, new SelectorData(), data)).verifyComplete();

        assertEquals("/items/1234", order.getAttribute(Constants.REWRITE_URI));
    }

    @Test
    public void shouldLeaveUpstreamPathUnsetWhenBoundedNamedGroupDoesNotMatch() {
        RuleData data = new RuleData();
        data.setHandle("{\"regex\":\"^/orders/(?<id>[0-9]{4})$\",\"replace\":\"/items/${id}\"}");
        new RewritePluginDataHandler().handlerRule(data);
        ServerWebExchange order = MockServerWebExchange.from(MockServerHttpRequest.get("/orders/123").build());
        when(chain.execute(order)).thenReturn(Mono.empty());

        StepVerifier.create(rewritePlugin.doExecute(order, chain, new SelectorData(), data)).verifyComplete();

        assertNull(order.getAttribute(Constants.REWRITE_URI));
    }

    @Test
    public void shouldNotRetryTheDownstreamChainWhenBoundedNamedGroupDoesNotMatch() {
        RuleData data = new RuleData();
        data.setHandle("{\"regex\":\"^/orders/(?<id>[0-9]{4})$\",\"replace\":\"/items/${id}\"}");
        new RewritePluginDataHandler().handlerRule(data);
        ServerWebExchange order = MockServerWebExchange.from(MockServerHttpRequest.get("/orders/123").build());
        when(chain.execute(order)).thenThrow(new IllegalArgumentException("downstream"));

        assertThrows(IllegalArgumentException.class, () -> rewritePlugin.doExecute(order, chain, new SelectorData(), data));

        verify(chain).execute(order);
    }

    @Test
    public void shouldKeepLiteralDollarBeforePathVariable() {
        RuleData data = new RuleData();
        data.setHandle("{\"regex\":\"/orders/{id}\",\"replace\":\"/items/${id}\"}");
        new RewritePluginDataHandler().handlerRule(data);
        ServerWebExchange order = MockServerWebExchange.from(MockServerHttpRequest.get("/orders/1234").build());
        when(chain.execute(order)).thenReturn(Mono.empty());

        StepVerifier.create(rewritePlugin.doExecute(order, chain, new SelectorData(), data)).verifyComplete();

        assertEquals("/items/$1234", order.getAttribute(Constants.REWRITE_URI));
    }

    @Test
    public void shouldNotThrowWhenOnlyReplaceContainsPlaceholder() {
        RuleData data = new RuleData();
        data.setHandle("{\"regex\":\"/shenyu/.*\",\"replace\":\"/new/{id}\"}");
        RewriteHandle rewriteHandle = GsonUtils.getGson().fromJson(data.getHandle(), RewriteHandle.class);
        RewritePluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(data), rewriteHandle);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        SelectorData selectorData = mock(SelectorData.class);
        StepVerifier.create(rewritePlugin.doExecute(exchange, chain, selectorData, data)).expectSubscription().verifyComplete();
        assertEquals("/new/{id}", exchange.getAttributes().get(Constants.REWRITE_URI));
    }

    @Test
    public void shouldNotThrowWhenReplacementReferencesMissingGroup() {
        RuleData data = new RuleData();
        data.setHandle("{\"regex\":\"test\",\"replace\":\"/new/$1\"}");
        RewriteHandle rewriteHandle = GsonUtils.getGson().fromJson(data.getHandle(), RewriteHandle.class);
        RewritePluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(data), rewriteHandle);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        SelectorData selectorData = mock(SelectorData.class);
        StepVerifier.create(rewritePlugin.doExecute(exchange, chain, selectorData, data)).expectSubscription().verifyComplete();
        assertNull(exchange.getAttributes().get(Constants.REWRITE_URI));
        verify(chain).execute(exchange);
    }

    @Test
    public void shouldNotThrowWhenReplacementContainsBareDollar() {
        RuleData data = new RuleData();
        data.setHandle("{\"regex\":\"test\",\"replace\":\"/v1/$$\"}");
        RewriteHandle rewriteHandle = GsonUtils.getGson().fromJson(data.getHandle(), RewriteHandle.class);
        RewritePluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(data), rewriteHandle);
        when(chain.execute(exchange)).thenReturn(Mono.empty());
        SelectorData selectorData = mock(SelectorData.class);
        StepVerifier.create(rewritePlugin.doExecute(exchange, chain, selectorData, data)).expectSubscription().verifyComplete();
        assertNull(exchange.getAttributes().get(Constants.REWRITE_URI));
        verify(chain).execute(exchange);
    }

    @Test
    public void shouldNotThrowWhenPathVariableRequestIsShorterThanPattern() {
        RuleData data = new RuleData();
        data.setHandle("{\"regex\":\"/shenyu/{id}\",\"replace\":\"/target/{id}\"}");
        RewriteHandle rewriteHandle = GsonUtils.getGson().fromJson(data.getHandle(), RewriteHandle.class);
        RewritePluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(data), rewriteHandle);
        final ServerWebExchange shortExchange = MockServerWebExchange.from(MockServerHttpRequest.get("/a").build());
        shortExchange.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        when(chain.execute(shortExchange)).thenReturn(Mono.empty());
        SelectorData selectorData = mock(SelectorData.class);
        StepVerifier.create(rewritePlugin.doExecute(shortExchange, chain, selectorData, data)).expectSubscription().verifyComplete();
        assertNull(shortExchange.getAttributes().get(Constants.REWRITE_URI));
        verify(chain).execute(shortExchange);
    }

    @Test
    public void testSkip() {
        final boolean result = rewritePlugin.skip(exchange);
        assertFalse(result);
    }

    @Test
    public void testNamed() {
        assertEquals(rewritePlugin.named(), "rewrite");
    }

    @Test
    public void testGetOrder() {
        assertEquals(rewritePlugin.getOrder(), 90);
    }

    @Test
    public void shouldFinishWhenRewriteRegexHasNestedQuantifiers() {
        RuleData data = new RuleData();
        data.setHandle("{\"regex\":\"((a+)+)+b\",\"replace\":\"X\"}");
        RewriteHandle rewriteHandle = GsonUtils.getGson().fromJson(data.getHandle(), RewriteHandle.class);
        RewritePluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(data), rewriteHandle);
        final String path = "/" + "a".repeat(28);
        final ServerWebExchange nested = MockServerWebExchange.from(MockServerHttpRequest.get(path).build());
        nested.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        when(chain.execute(nested)).thenReturn(Mono.empty());
        assertTimeoutPreemptively(Duration.ofSeconds(2), () ->
                StepVerifier.create(rewritePlugin.doExecute(nested, chain, new SelectorData(), data))
                        .expectSubscription()
                        .verifyComplete());
        assertEquals(path, nested.getAttributes().get(Constants.REWRITE_URI));
        verify(chain).execute(nested);
    }

    @Test
    public void shouldRewriteWhenNestedQuantifierRegexMatches() {
        RuleData data = new RuleData();
        data.setHandle("{\"regex\":\"((a+)+)+b\",\"replace\":\"X\"}");
        RewriteHandle rewriteHandle = GsonUtils.getGson().fromJson(data.getHandle(), RewriteHandle.class);
        RewritePluginDataHandler.CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(data), rewriteHandle);
        final String path = "/" + "a".repeat(28) + "b";
        final ServerWebExchange nested = MockServerWebExchange.from(MockServerHttpRequest.get(path).build());
        nested.getAttributes().put(Constants.CONTEXT, new ShenyuContext());
        when(chain.execute(nested)).thenReturn(Mono.empty());
        assertTimeoutPreemptively(Duration.ofSeconds(2), () ->
                StepVerifier.create(rewritePlugin.doExecute(nested, chain, new SelectorData(), data))
                        .expectSubscription()
                        .verifyComplete());
        assertEquals("/X", nested.getAttributes().get(Constants.REWRITE_URI));
        verify(chain).execute(nested);
    }
}

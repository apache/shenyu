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

package org.apache.shenyu.web.handler;

import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Tests deferred anchor order resolution in {@link ShenyuPluginCatalog}.
 */
class ShenyuPluginCatalogOrderingTest {

    private static final List<String> CACHE_NAMES = List.of("global", "a", "b", "x", "y", "rewrite", "redirect",
            "request", "divide");

    @AfterEach
    void tearDown() {
        CACHE_NAMES.forEach(BaseDataCache.getInstance()::removePluginDataByPluginName);
    }

    @Test
    void testConstructorResolvesDeferredPluginWithInvisibleTarget() {
        cache("a", 20, null, null, "Authentication");
        cache("x", 0, Set.of("a", "global"), Set.of(), "Proxy");
        TestPlugin global = new TestPlugin("global", -1);
        TestPlugin a = new TestPlugin("a", 20);
        TestPlugin x = new TestPlugin("x", 10);
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(List.of(x, a, global), (key, message) -> { });
        assertEquals(List.of("global", "a", "x"), names(catalog.getEnabledPlugins()));
        PluginData cached = BaseDataCache.getInstance().obtainPluginData("x");
        assertEquals(20, cached.getSort());
        assertEquals("Authentication", BaseDataCache.getInstance().obtainPluginData("a").getRole());
        assertEquals(Set.of("a", "global"), cached.getSortAfter());
        assertEquals("ns-1", cached.getNamespaceId());
        assertEquals(20, x.getOrder());
    }

    @Test
    void testAdminComputedOrderIsUsedDirectly() {
        cache("a", 20, null, null, "Proxy");
        cache("b", 30, null, null, "Proxy");
        cache("x", 25, Set.of("a"), Set.of("b"), "Proxy");
        TestPlugin a = new TestPlugin("a", 20);
        TestPlugin b = new TestPlugin("b", 30);
        TestPlugin x = new TestPlugin("x", 10);
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(List.of(x, a, b), (key, message) -> { });
        assertEquals(List.of("a", "x", "b"), names(catalog.getEnabledPlugins()));
        assertEquals(25, BaseDataCache.getInstance().obtainPluginData("x").getSort());
    }

    @Test
    void testAnchorChangeTriggersReResolution() {
        cache("a", 20, null, null, "Proxy");
        cache("b", 40, null, null, "Proxy");
        cache("x", 0, Set.of("a"), Set.of(), "Proxy");
        TestPlugin a = new TestPlugin("a", 20);
        TestPlugin b = new TestPlugin("b", 40);
        TestPlugin x = new TestPlugin("x", 10);
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(List.of(x, a, b), (key, message) -> { });
        assertEquals(List.of("a", "x", "b"), names(catalog.sortEnabledPlugins(null)));
        cache("x", 0, Set.of("b"), Set.of(), "Proxy");
        assertEquals(List.of("a", "b", "x"), names(catalog.sortEnabledPlugins("x")));
    }

    @Test
    void testPluginDeclaredAnchorsForAdminInvisiblePlugin() {
        cache("a", 20, null, null, "Proxy");
        TestPlugin global = new TestPlugin("global", -1, Set.of("a"), Set.of());
        TestPlugin a = new TestPlugin("a", 20);
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(List.of(global, a), (key, message) -> { });
        assertEquals(List.of("a", "global"), names(catalog.getEnabledPlugins()));
        assertEquals(20, global.getOrder());
    }

    @Test
    void testPluginDeclaredAnchorsCycleFailsClosed() {
        TestPlugin a = new TestPlugin("a", 10, Set.of("b"), Set.of());
        TestPlugin b = new TestPlugin("b", 20, Set.of("a"), Set.of());
        assertThrows(IllegalStateException.class, () -> new ShenyuPluginCatalog(List.of(a, b), (key, message) -> { }));
        assertEquals(10, a.getOrder());
        assertEquals(20, b.getOrder());
    }

    @Test
    void testCycleFailsClosed() {
        cache("a", 0, Set.of("b"), Set.of(), "Proxy");
        cache("b", 0, Set.of("a"), Set.of(), "Proxy");
        TestPlugin a = new TestPlugin("a", 10);
        TestPlugin b = new TestPlugin("b", 20);
        assertThrows(IllegalStateException.class, () -> new ShenyuPluginCatalog(List.of(a, b), (key, message) -> { }));
        assertEquals(0, BaseDataCache.getInstance().obtainPluginData("a").getSort());
        assertEquals(10, a.getOrder());
    }

    @Test
    void testMixedSourceCycleFailsClosed() {
        cache("a", 0, Set.of("b"), Set.of(), "Proxy");
        TestPlugin a = new TestPlugin("a", 10);
        TestPlugin b = new TestPlugin("b", 20, Set.of("a"), Set.of());
        assertThrows(IllegalStateException.class, () -> new ShenyuPluginCatalog(List.of(a, b), (key, message) -> { }));
        assertEquals(0, BaseDataCache.getInstance().obtainPluginData("a").getSort());
        assertEquals(20, b.getOrder());
    }

    @Test
    void testMixedSourceCompatibleDuplicateEdgeIsSolved() {
        cache("a", 20, null, null, "Proxy");
        TestPlugin a = new TestPlugin("a", 20);
        TestPlugin b = new TestPlugin("b", 10, Set.of("a"), Set.of());
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(List.of(b, a), (key, message) -> { });
        assertEquals(List.of("a", "b"), names(catalog.getEnabledPlugins()));
        assertEquals(20, b.getOrder());
    }

    @Test
    void testDuplicateDefaultPluginNamesDoNotBreakSorting() {
        TestPlugin first = new TestPlugin("", 20);
        TestPlugin second = new TestPlugin("", 10);
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(List.of(first, second), (key, message) -> { });
        assertEquals(List.of("", ""), names(catalog.getEnabledPlugins()));
    }

    @Test
    void testPostRewriteWafFollowsCustomRewriteSort() {
        cache("rewrite", 200, null, null, "HttpProcess");
        TestPlugin rewrite = new TestPlugin("rewrite", 90);
        TestPlugin postRewriteWaf = new TestPlugin("postRewriteWaf", 91, Set.of("rewrite"), Set.of());
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(List.of(postRewriteWaf, rewrite), (key, message) -> { });

        assertEquals(List.of("rewrite", "postRewriteWaf"), names(catalog.getEnabledPlugins()));
        assertEquals(200, postRewriteWaf.getOrder());
    }

    @Test
    void testRedirectDispatcherFollowsCustomRedirectSort() {
        cache("redirect", 200, null, null, "HttpProcess");
        TestPlugin redirect = new TestPlugin("redirect", 110);
        TestPlugin dispatcher = new TestPlugin("redirectDispatcher", PluginEnum.REDIRECT_DISPATCHER.getCode(),
                Set.of("redirect"), Set.of());
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(List.of(dispatcher, redirect), (key, message) -> { });

        assertEquals(List.of("redirect", "redirectDispatcher"), names(catalog.getEnabledPlugins()));
        assertEquals(200, dispatcher.getOrder());
    }

    @Test
    void testRedirectDispatcherPrecedesPluginWithSameRedirectSort() {
        cache("redirect", 200, null, null, "HttpProcess");
        cache("divide", 200, null, null, "Proxy");
        TestPlugin redirect = new TestPlugin("redirect", PluginEnum.REDIRECT.getCode());
        TestPlugin divide = new TestPlugin("divide", PluginEnum.DIVIDE.getCode());
        TestPlugin dispatcher = new TestPlugin("redirectDispatcher", PluginEnum.REDIRECT_DISPATCHER.getCode(),
                Set.of(PluginEnum.REDIRECT.getName()),
                Set.of(PluginEnum.REQUEST.getName(), PluginEnum.HYSTRIX.getName(), PluginEnum.SENTINEL.getName(),
                        PluginEnum.GENERAL_CONTEXT.getName(), PluginEnum.DIVIDE.getName(),
                        PluginEnum.SPRING_CLOUD.getName()));
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(List.of(dispatcher, divide, redirect),
                (key, message) -> { });

        assertEquals(List.of("redirect", "redirectDispatcher", "divide"), names(catalog.getEnabledPlugins()));
        assertEquals(200, dispatcher.getOrder());
        assertEquals(List.of("redirect", "redirectDispatcher", "divide"),
                names(catalog.sortEnabledPlugins("redirect")));
        assertEquals(List.of("redirect", "redirectDispatcher", "divide"), names(catalog.getEnabledPlugins()));
    }

    @Test
    void testRedirectDispatcherContradictorySortBeforeFailsClosed() {
        cache("redirect", 200, null, null, "HttpProcess");
        cache("request", 120, null, null, "HttpProcess");
        TestPlugin redirect = new TestPlugin("redirect", PluginEnum.REDIRECT.getCode());
        TestPlugin request = new TestPlugin("request", PluginEnum.REQUEST.getCode());
        TestPlugin dispatcher = new TestPlugin("redirectDispatcher", PluginEnum.REDIRECT_DISPATCHER.getCode(),
                Set.of(PluginEnum.REDIRECT.getName()), Set.of(PluginEnum.REQUEST.getName()));
        assertThrows(IllegalStateException.class,
                () -> new ShenyuPluginCatalog(List.of(dispatcher, request, redirect), (key, message) -> { }));
    }

    @Test
    void testFixedAnchoredPluginsWithEqualSortKeepConstraintOrder() {
        cache("a", 100, null, Set.of("b"), "Proxy");
        cache("b", 100, Set.of("a"), null, "Proxy");
        TestPlugin a = new TestPlugin("a", 90);
        TestPlugin b = new TestPlugin("b", 80);
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(List.of(b, a), (key, message) -> { });
        assertEquals(List.of("a", "b"), names(catalog.getEnabledPlugins()));
    }

    @Test
    void testPluginBetweenRedirectAndDispatcherRetainsAnchorOrder() {
        cache("redirect", 110, null, null, "HttpProcess");
        TestPlugin redirect = new TestPlugin("redirect", 110);
        TestPlugin middle = new TestPlugin("middle", 111, Set.of("redirect"), Set.of("redirectDispatcher"));
        TestPlugin dispatcher = new TestPlugin("redirectDispatcher", PluginEnum.REDIRECT_DISPATCHER.getCode(),
                Set.of("redirect", "middle"), Set.of());
        ShenyuPluginCatalog catalog = new ShenyuPluginCatalog(List.of(middle, dispatcher, redirect), (key, message) -> { });

        assertEquals(List.of("redirect", "middle", "redirectDispatcher"), names(catalog.getEnabledPlugins()));
        assertEquals(110, middle.getOrder());
        assertEquals(110, dispatcher.getOrder());
    }

    private void cache(final String name, final int sort, final Set<String> after, final Set<String> before, final String role) {
        BaseDataCache.getInstance().cachePluginData(PluginData.builder()
                .id("id-" + name).name(name).sort(sort).enabled(true).role(role)
                .sortAfter(after).sortBefore(before).namespaceId("ns-1").build());
    }

    private List<String> names(final List<ShenyuPlugin> plugins) {
        return plugins.stream().map(ShenyuPlugin::named).collect(Collectors.toList());
    }

    private static final class TestPlugin implements ShenyuPlugin {

        private final String name;

        private volatile int order;

        private final Set<String> sortAfter;

        private final Set<String> sortBefore;

        private TestPlugin(final String name, final int order) {
            this(name, order, Set.of(), Set.of());
        }

        private TestPlugin(final String name, final int order, final Set<String> sortAfter, final Set<String> sortBefore) {
            this.name = name;
            this.order = order;
            this.sortAfter = sortAfter;
            this.sortBefore = sortBefore;
        }

        @Override
        public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
            return chain.execute(exchange);
        }

        @Override
        public int getOrder() {
            return order;
        }

        @Override
        public int setOrder(final int newOrder) {
            int previous = order;
            this.order = newOrder;
            return previous;
        }

        @Override
        public Set<String> sortAfter() {
            return sortAfter;
        }

        @Override
        public Set<String> sortBefore() {
            return sortBefore;
        }

        @Override
        public String named() {
            return name;
        }
    }
}

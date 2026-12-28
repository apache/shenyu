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

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.PluginHandlerEventEnum;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.utils.HttpToolDispatchGuard;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.PluginHandlerEvent;
import org.apache.shenyu.plugin.base.revision.NamespaceRevisionRegistry;
import org.apache.shenyu.web.loader.ShenyuLoaderService;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.slf4j.LoggerFactory;
import org.springframework.http.HttpStatus;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.test.StepVerifier;

import java.lang.reflect.Modifier;
import java.lang.reflect.Proxy;
import java.net.InetSocketAddress;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.Callable;
import java.util.concurrent.CyclicBarrier;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.stream.Collectors;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * test for ShenyuWebHandler.
 *
 */
@ExtendWith(MockitoExtension.class)
public final class ShenyuWebHandlerTest {

    private static final String TRACE_ID = "4bf92f3577b34da6a3ce929d0e0e4736";

    @Mock
    private ShenyuWebHandler shenyuWebHandler;

    private ShenyuLoaderService shenyuLoaderService;

    private final List<ShenyuPlugin> listPlugins = new ArrayList<>();

    private final ShenyuPlugin plugin1 = new TestPlugin1();

    private final ShenyuPlugin plugin2 = new TestPlugin2();

    @BeforeEach
    public void setUp() {
        listPlugins.add(plugin1);
        listPlugins.add(plugin2);
        shenyuLoaderService = mock(ShenyuLoaderService.class);
        shenyuWebHandler = new ShenyuWebHandler(listPlugins, shenyuLoaderService, new ShenyuConfig());
    }

    @Test
    public void handle() {
        final ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost")
                .remoteAddress(new InetSocketAddress(8090))
                .build());
        exchange.getAttributes().put(Constants.CONTEXT, mock(ShenyuContext.class));
        exchange.getAttributes().put(Constants.PARAM_TRANSFORM, "{key:value}");
        Mono<Void> handle = shenyuWebHandler.handle(exchange);
        StepVerifier.create(handle).expectSubscription().verifyComplete();

    }

    @Test
    public void guardedForkRestoresItsConstraintAfterAPluginReplacesTheReactorContext() {
        var parent = MockServerWebExchange.from(MockServerHttpRequest.get("/mcp"));
        var child = MockServerWebExchange.from(MockServerHttpRequest.get("/orders"));
        var guard = mock(HttpToolDispatchGuard.class);
        ShenyuPlugin entry = new TestPlugin1() {
            @Override
            public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
                return exchange == parent ? chain.fork(guard).execute(child)
                        : chain.execute(exchange).contextWrite(ignored -> reactor.util.context.Context.empty());
            }
        };
        ShenyuPlugin transport = new TestPlugin3() {
            @Override
            public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
                return Mono.deferContextual(context -> {
                    assertEquals(child, exchange);
                    assertEquals(guard, context.get(HttpToolDispatchGuard.class));
                    return Mono.empty();
                });
            }
        };
        var handler = new ShenyuWebHandler(List.of(entry, transport), shenyuLoaderService, new ShenyuConfig());
        StepVerifier.create(handler.handle(parent)).verifyComplete();
        verify(guard, times(2)).checkRoute(child);
    }

    @Test
    public void handleRunsTheChainTimingWithTheTerminalSignal() {
        final ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost")
                .remoteAddress(new InetSocketAddress(8090))
                .build());
        exchange.getAttributes().put(Constants.CONTEXT, mock(ShenyuContext.class));
        Mono<Void> handle = shenyuWebHandler.handle(exchange);
        // the chain only runs once it is subscribed, the tracing span is created at that point, so
        // the chain timing is not read while the chain is assembled.
        assertNull(exchange.getAttributes().get(Constants.CHAIN_START_TIME));
        StepVerifier.create(handle).expectSubscription().verifyComplete();
        assertNull(exchange.getAttributes().get(Constants.CHAIN_START_TIME));
    }

    @Test
    public void handleLogsTheSpanTraceIdOnceTheRequestIsSubscribed() {
        List<ShenyuPlugin> plugins = new ArrayList<>();
        plugins.add(new TestTracingPlugin());
        plugins.add(plugin1);
        ShenyuWebHandler handler = new ShenyuWebHandler(plugins, shenyuLoaderService, new ShenyuConfig());
        final ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost")
                .remoteAddress(new InetSocketAddress(8090))
                .build());
        exchange.getAttributes().put(Constants.CONTEXT, mock(ShenyuContext.class));
        // the plugin timing log is written through the logger of ShenyuPlugin, so the appender is
        // attached to the root logger to capture both messages.
        Logger root = (Logger) LoggerFactory.getLogger(Logger.ROOT_LOGGER_NAME);
        ListAppender<ILoggingEvent> appender = new ListAppender<>();
        appender.start();
        Level level = root.getLevel();
        root.setLevel(Level.DEBUG);
        root.addAppender(appender);
        try {
            StepVerifier.create(handler.handle(exchange)).expectSubscription().verifyComplete();
        } finally {
            root.detachAppender(appender);
            root.setLevel(level);
        }
        List<String> messages = appender.list.stream()
                .map(ILoggingEvent::getFormattedMessage)
                .collect(Collectors.toList());
        assertTrue(messages.stream().anyMatch(message -> message.startsWith("shenyu chain handle") && message.contains(TRACE_ID)),
                "the chain timing log has to carry the span trace id: " + messages);
        assertTrue(messages.stream().anyMatch(message -> message.startsWith("shenyu traceId:") && message.contains(TRACE_ID)),
                "the plugin timing log has to carry the span trace id: " + messages);
    }

    @Test
    public void handleReportsEachSubscription() {
        final ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost")
                .remoteAddress(new InetSocketAddress(8090))
                .build());
        exchange.getAttributes().put(Constants.CONTEXT, mock(ShenyuContext.class));
        Logger root = (Logger) LoggerFactory.getLogger(Logger.ROOT_LOGGER_NAME);
        ListAppender<ILoggingEvent> appender = new ListAppender<>();
        appender.start();
        Level level = root.getLevel();
        root.setLevel(Level.DEBUG);
        root.addAppender(appender);
        Mono<Void> handle = shenyuWebHandler.handle(exchange);
        try {
            StepVerifier.create(handle).expectSubscription().verifyComplete();
            StepVerifier.create(handle).expectSubscription().verifyComplete();
        } finally {
            root.detachAppender(appender);
            root.setLevel(level);
        }
        long reported = appender.list.stream()
                .map(ILoggingEvent::getFormattedMessage)
                .filter(message -> message.startsWith("shenyu chain handle"))
                .count();
        assertEquals(2, reported, "each subscription must have its own chain timing");
    }

    @Test
    public void warnsOnceWhenRequestsArriveBeforeTheFirstRevision() throws Exception {
        NamespaceRevisionRegistry revisions = new NamespaceRevisionRegistry();
        shenyuWebHandler.setNamespaceRevisionRegistry(revisions);
        String namespace = "waiting-for-first-revision";
        Logger logger = (Logger) LoggerFactory.getLogger(NamespaceRevisionRegistry.class);
        ListAppender<ILoggingEvent> appender = new ListAppender<>();
        appender.start();
        logger.addAppender(appender);
        int callers = 4;
        ExecutorService pool = Executors.newFixedThreadPool(callers);
        try {
            MockServerWebExchange legacy = MockServerWebExchange.from(MockServerHttpRequest.get("/"));
            StepVerifier.create(shenyuWebHandler.handle(legacy)).verifyComplete();
            revisions.expectNamespaceRevision(namespace);
            assertTrue(appender.list.isEmpty());

            CyclicBarrier start = new CyclicBarrier(callers);
            Callable<Void> request = () -> {
                start.await(10, TimeUnit.SECONDS);
                assertRequestUnavailable();
                return null;
            };
            for (Future<Void> result : pool.invokeAll(Collections.nCopies(callers, request), 15, TimeUnit.SECONDS)) {
                result.get();
            }
            revisions.expectNamespaceRevision(namespace);
            assertRequestUnavailable();
            assertEquals(1, appender.list.size());
            ILoggingEvent warning = appender.list.get(0);
            assertEquals(Level.WARN, warning.getLevel());
            String message = warning.getFormattedMessage();
            assertTrue(message.contains(namespace));
            assertTrue(message.contains("503"));
            assertTrue(message.contains("first valid configuration revision"));
        } finally {
            pool.shutdownNow();
            logger.detachAppender(appender);
            appender.stop();
        }
    }

    private void assertRequestUnavailable() {
        MockServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/"));
        StepVerifier.create(shenyuWebHandler.handle(exchange)).verifyComplete();
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, exchange.getResponse().getStatusCode());
    }

    @Test
    public void putExtPlugins() {
        shenyuWebHandler.putExtPlugins(Collections.emptyList());
        shenyuWebHandler.putExtPlugins(Collections.singletonList(new TestPlugin2()));
        shenyuWebHandler.putExtPlugins(Collections.singletonList(new TestPlugin3()));
    }

    @Test
    public void putExtPluginsIsSynchronized() throws NoSuchMethodException {
        assertTrue(Modifier.isSynchronized(ShenyuWebHandler.class.getMethod("putExtPlugins", List.class).getModifiers()));
    }

    @Test
    public void removeExtPlugins() {
        shenyuWebHandler.removeExtPlugins(Collections.emptySet());
        shenyuWebHandler.removeExtPlugins(Set.of(plugin1.named()));
        assertEquals(Collections.singletonList(plugin2), shenyuWebHandler.getPlugins());
    }

    @Test
    public void removeExtPluginsRestoresConfiguredCacheOrder() {
        assertExtensionRemovalRestoresCacheOrder(false, false);
    }

    @Test
    public void removeExtPluginsByClassLoaderRestoresConfiguredCacheOrder() {
        assertExtensionRemovalRestoresCacheOrder(true, false);
    }

    @Test
    public void removeExtPluginsRestoresOrderWhenConfiguredSortsTie() {
        assertExtensionRemovalRestoresCacheOrder(false, true);
    }

    @Test
    public void removeExtPluginsByClassLoaderRestoresOrderWhenConfiguredSortsTie() {
        assertExtensionRemovalRestoresCacheOrder(true, true);
    }

    private void assertExtensionRemovalRestoresCacheOrder(final boolean byClassLoader, final boolean equalSort) {
        String extensionName = "test-auth-extension";
        int cacheSort = PluginEnum.CACHE.getCode();
        int rewriteSort = equalSort ? cacheSort : PluginEnum.REWRITE.getCode();
        BaseDataCache dataCache = BaseDataCache.getInstance();
        Map<String, PluginData> previous = new HashMap<>();
        for (String name : List.of("cache", "rewrite", extensionName)) {
            previous.put(name, dataCache.obtainPluginData(name));
            dataCache.removePluginDataByPluginName(name);
        }
        try {
            dataCache.cachePluginData(PluginData.builder().name("cache").sort(cacheSort).enabled(true).build());
            dataCache.cachePluginData(PluginData.builder().name("rewrite").sort(rewriteSort).enabled(true).build());
            PluginData extensionData = PluginData.builder().name(extensionName).role("Authentication")
                    .sort(PluginEnum.KEY_AUTH.getCode()).enabled(true).build();
            dataCache.cachePluginData(extensionData);
            List<String> executions = new ArrayList<>();
            ShenyuPlugin cache = recordingPlugin("cache", PluginEnum.CACHE.getCode(), executions);
            ShenyuPlugin rewrite = recordingPlugin("rewrite", PluginEnum.REWRITE.getCode(), executions);
            ShenyuPlugin delegate = recordingPlugin(extensionName, PluginEnum.KEY_AUTH.getCode(), executions);
            ClassLoader extensionLoader = new ClassLoader(ShenyuPlugin.class.getClassLoader()) { };
            ShenyuPlugin extension = (ShenyuPlugin) Proxy.newProxyInstance(extensionLoader, new Class<?>[] {ShenyuPlugin.class},
                    (proxy, method, args) -> method.invoke(delegate, args));
            ShenyuConfig config = new ShenyuConfig();
            config.getScheduler().setEnabled(false);
            ShenyuWebHandler handler = new ShenyuWebHandler(List.of(cache, rewrite), shenyuLoaderService, config);
            handler.putExtPlugins(List.of(extension));
            List<ShenyuPlugin> previousOrder = handler.getPlugins();
            assertEquals(List.of(rewrite, extension, cache), previousOrder);
            StepVerifier.create(handler.handle(MockServerWebExchange.from(MockServerHttpRequest.get("/original"))))
                    .expectComplete().verify(Duration.ofSeconds(2));
            assertEquals(List.of("rewrite:/original", extensionName + ":/rewritten", "cache:/rewritten"), executions);
            if (byClassLoader) {
                handler.removeExtPluginsByClassLoader(extensionLoader);
            } else {
                handler.removeExtPlugins(Set.of(extensionName));
            }
            assertEquals(List.of(cache, rewrite), handler.getPlugins());
            assertEquals(List.of(rewrite, extension, cache), previousOrder);
            executions.clear();
            StepVerifier.create(handler.handle(MockServerWebExchange.from(MockServerHttpRequest.get("/original"))))
                    .expectComplete().verify(Duration.ofSeconds(2));
            assertEquals(List.of("cache:/original", "rewrite:/original"), executions);
            handler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.ENABLED, extensionData));
            assertEquals(List.of(cache, rewrite), handler.getPlugins());
        } finally {
            previous.forEach((name, data) -> {
                dataCache.removePluginDataByPluginName(name);
                dataCache.cachePluginData(data);
            });
        }
    }

    private ShenyuPlugin recordingPlugin(final String name, final int order, final List<String> executions) {
        ShenyuPlugin plugin = mock(ShenyuPlugin.class, name);
        when(plugin.named()).thenReturn(name);
        when(plugin.getOrder()).thenReturn(order);
        when(plugin.execute(any(), any())).thenAnswer(invocation -> {
            ServerWebExchange exchange = invocation.getArgument(0);
            ShenyuPluginChain chain = invocation.getArgument(1);
            executions.add(name + ":" + exchange.getRequest().getPath().value());
            if ("rewrite".equals(name)) {
                exchange = exchange.mutate().request(exchange.getRequest().mutate().path("/rewritten").build()).build();
            }
            return chain.execute(exchange);
        });
        return plugin;
    }

    @Test
    public void scheduledEnableTest() {
        final ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("localhost")
                .remoteAddress(new InetSocketAddress(8090))
                .build());
        ShenyuConfig shenyuConfig = new ShenyuConfig();
        shenyuConfig.getScheduler().setEnabled(true);
        ShenyuWebHandler shenyuWebHandler1 = new ShenyuWebHandler(listPlugins, shenyuLoaderService, shenyuConfig);
        Mono<Void> handle = shenyuWebHandler1.handle(exchange);
        assertNotNull(handle);
        shenyuConfig.getScheduler().setType("elastic");
        ShenyuWebHandler shenyuWebHandler2 = new ShenyuWebHandler(listPlugins, shenyuLoaderService, shenyuConfig);
        Mono<Void> handle2 = shenyuWebHandler2.handle(exchange);
        assertNotNull(handle2);
    }

    @Test
    public void testOnApplicationEvent() {
        PluginData pluginData1 = PluginData.builder().id("1")
                .name("test-plugin1")
                .enabled(true)
                .config("config")
                .role("test")
                .sort(50)
                .build();
        PluginData pluginData2 = PluginData.builder().id("2")
                .name("test-plugin2")
                .enabled(false)
                .config("config")
                .role("test")
                .sort(60)
                .build();
        shenyuWebHandler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.ENABLED, pluginData1));
        shenyuWebHandler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.DISABLED, pluginData2));
        List<ShenyuPlugin> plugins = (List<ShenyuPlugin>) ReflectionTestUtils.getField(shenyuWebHandler, "plugins");
        assertNotNull(plugins);
        assertTrue(plugins.contains(plugin1) && !plugins.contains(plugin2));

        shenyuWebHandler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.ENABLED, pluginData1));
        shenyuWebHandler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.DELETE, pluginData2));
        List<ShenyuPlugin> pluginDelete = (List<ShenyuPlugin>) ReflectionTestUtils.getField(shenyuWebHandler, "plugins");
        assertNotNull(pluginDelete);
        assertTrue(pluginDelete.contains(plugin1) && !pluginDelete.contains(plugin2));

        pluginData1.setSort(70);
        pluginData2.setEnabled(true);
        BaseDataCache.getInstance().cachePluginData(pluginData1);
        BaseDataCache.getInstance().cachePluginData(pluginData2);
        shenyuWebHandler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.ENABLED, pluginData1));
        shenyuWebHandler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.ENABLED, pluginData2));
        List<ShenyuPlugin> pluginDataSorted = (List<ShenyuPlugin>) ReflectionTestUtils.getField(shenyuWebHandler, "plugins");
        assertNotNull(pluginDataSorted);
        assertEquals(pluginDataSorted.get(0), plugin2);
        assertEquals(pluginDataSorted.get(1), plugin1);

        shenyuWebHandler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.SORTED, pluginData1));
        assertEquals(pluginDataSorted.get(0), plugin2);
    }

    static class TestPlugin1 implements ShenyuPlugin {

        @Override
        public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
            return chain.execute(exchange);
        }

        @Override
        public int getOrder() {
            return 1;
        }

        @Override
        public String named() {
            return "test-plugin1";
        }

        @Override
        public boolean skip(final ServerWebExchange exchange) {
            return ShenyuPlugin.super.skip(exchange);
        }
    }

    static class TestPlugin2 implements ShenyuPlugin {

        @Override
        public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
            return chain.execute(exchange);
        }

        @Override
        public int getOrder() {
            return 2;
        }

        @Override
        public String named() {
            return "test-plugin2";
        }

        @Override
        public boolean skip(final ServerWebExchange exchange) {
            return true;
        }
    }

    static class TestPlugin3 implements ShenyuPlugin {

        @Override
        public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
            return chain.execute(exchange);
        }

        @Override
        public int getOrder() {
            return 3;
        }

        @Override
        public String named() {
            return "test-plugin3";
        }

        @Override
        public boolean skip(final ServerWebExchange exchange) {
            return ShenyuPlugin.super.skip(exchange);
        }
    }

    /**
     * A plugin which exposes a trace id while the request is subscribed, the way the tracing plugin
     * does, so that the timing logs of the plugins behind it can be verified.
     */
    static class TestTracingPlugin implements ShenyuPlugin {

        @Override
        public Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
            return Mono.defer(() -> {
                exchange.getAttributes().put(Constants.SHENYU_AGENT_TRACE_ID, TRACE_ID);
                return chain.execute(exchange);
            });
        }

        @Override
        public int getOrder() {
            return 0;
        }

        @Override
        public String named() {
            return "test-tracing-plugin";
        }
    }
}

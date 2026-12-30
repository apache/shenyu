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

import net.bytebuddy.ByteBuddy;
import net.bytebuddy.implementation.FixedValue;
import net.bytebuddy.implementation.MethodDelegation;
import net.bytebuddy.implementation.StubMethod;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.PluginHandlerEventEnum;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.base.cache.PluginHandlerEvent;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.web.loader.ShenyuLoaderService;
import org.apache.shenyu.web.loader.ShenyuPluginClassLoader;
import org.apache.shenyu.web.loader.ShenyuPluginClassLoaderHolder;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.context.support.GenericApplicationContext;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.test.StepVerifier;

import java.io.IOException;
import java.io.OutputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.AbstractList;
import java.util.ArrayList;
import java.util.Iterator;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Properties;
import java.util.Set;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;

import static net.bytebuddy.matcher.ElementMatchers.named;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Tests shared plugin catalog lifecycle boundaries, handler reconciliation,
 * compile-failure isolation, mandatory dependencies, and in-flight class loader leases.
 */
public final class ShenyuPluginCatalogLifecycleTest {

    private static final String BUILT_IN_NAME = "built-in-legacy";

    private static final String REQUIRED_PLUGIN = "required-ext";

    private static final String LIVE_CACHE_PLUGIN = "live-cache-plugin";

    private static final String FIRST_EXT_PLUGIN = "lease-first-ext";

    private static final String SECOND_EXT_PLUGIN = "lease-second-ext";

    @TempDir
    private Path tempDir;

    @AfterEach
    public void tearDown() {
        BaseDataCache.getInstance().removePluginDataByPluginName(BUILT_IN_NAME);
        BaseDataCache.getInstance().removePluginDataByPluginName(REQUIRED_PLUGIN);
        BaseDataCache.getInstance().removePluginDataByPluginName(LIVE_CACHE_PLUGIN);
        BlockingDelegate.reset();
    }

    @Test
    public void sharedCatalogBroadcastsLifecycleEventsAndEnforcesMandatoryDependencies() {
        ShenyuPlugin builtIn = simplePlugin(BUILT_IN_NAME, 1);
        ShenyuPlugin required = simplePlugin(REQUIRED_PLUGIN, 2);
        ShenyuConfig config = new ShenyuConfig();
        config.getScheduler().setEnabled(false);
        ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(builtIn, required), mock(ShenyuLoaderService.class), config);
        ShenyuPluginCatalog catalog = webHandler.getPluginCatalog();

        List<PluginLifecycleEvent> observed = new ArrayList<>();
        AtomicBoolean graphReady = new AtomicBoolean(true);
        try (PluginExecutionLease registration = catalog.registerListener(event -> {
            observed.add(event);
            graphReady.set(catalog.areRequiredPluginsAvailable(Set.of(REQUIRED_PLUGIN)));
        })) {
            assertTrue(catalog.areRequiredPluginsAvailable(Set.of(REQUIRED_PLUGIN)));
            assertEquals(2, webHandler.getInstalledPlugins().size());
            assertEquals(2, webHandler.getPlugins().size());

            PluginData disabled = PluginData.builder().name(REQUIRED_PLUGIN).enabled(false).sort(2).build();
            webHandler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.DISABLED, disabled));

            assertFalse(graphReady.get(), "GRAPH mandatory dependency must fail closed after disable");
            assertFalse(catalog.areRequiredPluginsAvailable(Set.of(REQUIRED_PLUGIN)));
            assertEquals(2, webHandler.getInstalledPlugins().size(), "disabled plugin remains in installed catalog");
            assertEquals(List.of(builtIn), webHandler.getPlugins(), "unrelated LEGACY plugin remains active");

            StepVerifier.create(webHandler.handle(MockServerWebExchange.from(MockServerHttpRequest.get("/legacy"))))
                    .expectComplete().verify(Duration.ofSeconds(2));

            PluginData enabled = PluginData.builder().name(REQUIRED_PLUGIN).enabled(true).sort(2).build();
            webHandler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.ENABLED, enabled));

            assertTrue(graphReady.get(), "re-enabling mandatory dependency restores GRAPH availability");
            assertEquals(2, webHandler.getPlugins().size());

            webHandler.removeExtPlugins(Set.of(REQUIRED_PLUGIN));
            assertFalse(graphReady.get(), "removing mandatory plugin fails closed for new GRAPH requests");
            assertEquals(1, webHandler.getInstalledPlugins().size());
            assertEquals(List.of(builtIn), webHandler.getPlugins());

            assertEquals(3, observed.size());
            assertEquals(PluginLifecycleEvent.Type.DISABLED, observed.get(0).getType());
            assertEquals(PluginLifecycleEvent.Type.ENABLED, observed.get(1).getType());
            assertEquals(PluginLifecycleEvent.Type.EXTENSION_REMOVED, observed.get(2).getType());
            assertTrue(observed.get(0).getVersion() < observed.get(1).getVersion());
            assertTrue(observed.get(1).getVersion() < observed.get(2).getVersion());
        }
    }

    @Test
    @SuppressWarnings("unchecked")
    public void extensionReplacementWithNewHandlerAndWithoutHandlerReconcilesThroughSharedCatalog() throws IOException {
        try (GenericApplicationContext context = new GenericApplicationContext()) {
            context.refresh();
            SpringBeanUtils.getInstance().setApplicationContext(context);
            ShenyuConfig config = new ShenyuConfig();
            config.getExtPlugin().setEnabled(false);
            config.getExtPlugin().setPath(tempDir.toString());
            ShenyuPlugin builtIn = simplePlugin(BUILT_IN_NAME, 1);
            ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(builtIn), null, config);
            CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(),
                    mock(ApplicationEventPublisher.class), config.getSelectorMatchCache(), config.getRuleMatchCache());
            ShenyuLoaderService service = new ShenyuLoaderService(webHandler, subscriber, config);
            Map<String, PluginDataHandler> handlers = (Map<String, PluginDataHandler>) ReflectionTestUtils.getField(subscriber, "handlerMap");
            List<PluginLifecycleEvent.Type> eventTypes = new ArrayList<>();
            webHandler.getPluginCatalog().registerListener(event -> eventTypes.add(event.getType()));

            Path jar = tempDir.resolve("ext-handler.jar");
            try {
                writeExtensionJar(jar, "1.0", REQUIRED_PLUGIN, true, false);
                service.loadExtOrUploadPlugins(null);
                ShenyuPlugin pluginV1 = webHandler.getPluginCatalog().findInstalledPlugin(REQUIRED_PLUGIN).orElseThrow();
                final PluginDataHandler handlerV1 = handlers.get(REQUIRED_PLUGIN);
                assertTrue(eventTypes.contains(PluginLifecycleEvent.Type.EXTENSION_UPDATED));
                assertTrue(eventTypes.contains(PluginLifecycleEvent.Type.HANDLERS_RECONCILED));
                assertSame(pluginV1, webHandler.getPluginCatalog().findInstalledPlugin(REQUIRED_PLUGIN).orElseThrow());

                eventTypes.clear();
                writeExtensionJar(jar, "2.0", REQUIRED_PLUGIN, true, false);
                service.loadExtOrUploadPlugins(null);
                ShenyuPlugin pluginV2 = webHandler.getPluginCatalog().findInstalledPlugin(REQUIRED_PLUGIN).orElseThrow();
                PluginDataHandler handlerV2 = handlers.get(REQUIRED_PLUGIN);
                assertNotSame(pluginV1, pluginV2);
                assertNotSame(handlerV1, handlerV2);
                assertEquals(List.of(PluginLifecycleEvent.Type.EXTENSION_UPDATED,
                        PluginLifecycleEvent.Type.HANDLERS_RECONCILED,
                        PluginLifecycleEvent.Type.EXTENSION_REMOVED), eventTypes);

                eventTypes.clear();
                writeExtensionJar(jar, "3.0", REQUIRED_PLUGIN, false, false);
                service.loadExtOrUploadPlugins(null);
                ShenyuPlugin pluginV3 = webHandler.getPluginCatalog().findInstalledPlugin(REQUIRED_PLUGIN).orElseThrow();
                assertNotSame(pluginV2, pluginV3);
                assertFalse(handlers.containsKey(REQUIRED_PLUGIN), "previous handler must be detached when replacement omits handler");
                assertTrue(eventTypes.contains(PluginLifecycleEvent.Type.HANDLERS_RECONCILED));
            } finally {
                ShenyuPluginClassLoaderHolder.getSingleton().removePluginClassLoader(jar.toString());
            }
        }
    }

    @Test
    public void activeRequestLeaseDefersClassLoaderRetirementUntilCompletion() throws IOException {
        assertDeferredRetirement(false);
    }

    @Test
    public void activeRequestLeaseDefersClassLoaderRetirementUntilCancellation() throws IOException {
        assertDeferredRetirement(true);
    }

    @Test
    public void acquireExecutionLeaseReleasesEarlierLeasesWhenLaterLoaderIsRetired() throws IOException {
        try (GenericApplicationContext context = new GenericApplicationContext()) {
            context.refresh();
            SpringBeanUtils.getInstance().setApplicationContext(context);
            ShenyuConfig config = new ShenyuConfig();
            ShenyuWebHandler webHandler = newExtWebHandler(config);
            ShenyuLoaderService service = newLoaderService(webHandler, config);
            ShenyuPluginCatalog catalog = webHandler.getPluginCatalog();
            final Path firstJar = tempDir.resolve("lease-a.jar");
            final Path secondJar = tempDir.resolve("lease-b.jar");
            try {
                writeExtensionJar(firstJar, "1.0", FIRST_EXT_PLUGIN, false, false);
                writeExtensionJar(secondJar, "1.0", SECOND_EXT_PLUGIN, false, false);
                service.loadExtOrUploadPlugins(null);
                final List<ShenyuPlugin> initial = webHandler.getPlugins();
                final ShenyuPlugin first = catalog.findInstalledPlugin(FIRST_EXT_PLUGIN).orElseThrow();
                final ShenyuPlugin second = catalog.findInstalledPlugin(SECOND_EXT_PLUGIN).orElseThrow();
                final boolean firstComesFirst = initial.indexOf(first) < initial.indexOf(second);
                final ShenyuPlugin live = firstComesFirst ? first : second;
                final ShenyuPlugin later = firstComesFirst ? second : first;
                final ShenyuPluginClassLoader liveLoader = (ShenyuPluginClassLoader) live.getClass().getClassLoader();
                final ShenyuPluginClassLoader retiredLoader = (ShenyuPluginClassLoader) later.getClass().getClassLoader();

                writeExtensionJar(firstComesFirst ? secondJar : firstJar, "2.0", later.named(), false, false);
                service.loadExtOrUploadPlugins(null);
                assertTrue(retiredLoader.isRetired());
                assertTrue(retiredLoader.isClosed());

                assertThrows(IllegalStateException.class, () -> catalog.acquireExecutionLease(List.of(live, later)));
                assertEquals(0, liveLoader.getActiveLeaseCount(), "earlier lease must be released when a later loader is retired");
                assertFalse(liveLoader.isRetired());
                assertThrows(IllegalStateException.class, () -> catalog.acquireExecutionLease(List.of(later, live)));
                assertEquals(0, liveLoader.getActiveLeaseCount());

                final PluginExecutionLease lease = catalog.acquireExecutionLease(List.of(live));
                assertEquals(1, liveLoader.getActiveLeaseCount());
                lease.close();
                assertEquals(0, liveLoader.getActiveLeaseCount());
            } finally {
                ShenyuPluginClassLoaderHolder.getSingleton().removePluginClassLoader(firstJar.toString());
                ShenyuPluginClassLoaderHolder.getSingleton().removePluginClassLoader(secondJar.toString());
            }
        }
    }

    @Test
    public void handlerRetriesWithFreshSnapshotWhenLoaderRetiresDuringAcquisition() throws IOException {
        try (GenericApplicationContext context = new GenericApplicationContext()) {
            context.refresh();
            SpringBeanUtils.getInstance().setApplicationContext(context);
            ShenyuConfig config = new ShenyuConfig();
            ShenyuWebHandler webHandler = newExtWebHandler(config);
            ShenyuLoaderService service = newLoaderService(webHandler, config);
            final Path jar = tempDir.resolve("retry-ext.jar");
            try {
                writeExtensionJar(jar, "1.0", REQUIRED_PLUGIN, false, false);
                service.loadExtOrUploadPlugins(null);
                final ShenyuPlugin pluginV1 = webHandler.getPluginCatalog().findInstalledPlugin(REQUIRED_PLUGIN).orElseThrow();
                final ShenyuPluginClassLoader loaderV1 = (ShenyuPluginClassLoader) pluginV1.getClass().getClassLoader();
                final List<ShenyuPlugin> stale = webHandler.getPlugins();

                writeExtensionJar(jar, "2.0", REQUIRED_PLUGIN, false, false);
                service.loadExtOrUploadPlugins(null);
                final ShenyuPlugin pluginV2 = webHandler.getPluginCatalog().findInstalledPlugin(REQUIRED_PLUGIN).orElseThrow();
                final ShenyuPluginClassLoader loaderV2 = (ShenyuPluginClassLoader) pluginV2.getClass().getClassLoader();
                final List<ShenyuPlugin> fresh = webHandler.getPlugins();
                assertNotSame(pluginV1, pluginV2);
                assertTrue(loaderV1.isClosed());

                final AtomicInteger reads = new AtomicInteger();
                final List<ShenyuPlugin> staleOnFirstRead = new AbstractList<ShenyuPlugin>() {
                    @Override
                    public ShenyuPlugin get(final int index) {
                        return stale.get(index);
                    }

                    @Override
                    public int size() {
                        return stale.size();
                    }

                    @Override
                    public Iterator<ShenyuPlugin> iterator() {
                        if (reads.getAndIncrement() == 0) {
                            ReflectionTestUtils.setField(webHandler, "plugins", fresh);
                        }
                        return stale.iterator();
                    }
                };
                ReflectionTestUtils.setField(webHandler, "plugins", staleOnFirstRead);

                StepVerifier.create(webHandler.handle(MockServerWebExchange.from(MockServerHttpRequest.get("/retry"))))
                        .expectComplete().verify(Duration.ofSeconds(2));

                assertEquals(1, reads.get(), "the request must retry with the freshly published snapshot");
                assertSame(fresh, webHandler.getPlugins());
                assertEquals(0, loaderV1.getActiveLeaseCount());
                assertEquals(0, loaderV2.getActiveLeaseCount());
            } finally {
                ShenyuPluginClassLoaderHolder.getSingleton().removePluginClassLoader(jar.toString());
            }
        }
    }

    @Test
    public void handlerStopsAfterRetryAttemptsAndReleasesPartialLeases() throws IOException {
        try (GenericApplicationContext context = new GenericApplicationContext()) {
            context.refresh();
            SpringBeanUtils.getInstance().setApplicationContext(context);
            ShenyuConfig config = new ShenyuConfig();
            ShenyuWebHandler webHandler = newExtWebHandler(config);
            ShenyuLoaderService service = newLoaderService(webHandler, config);
            ShenyuPluginCatalog catalog = webHandler.getPluginCatalog();
            final Path firstJar = tempDir.resolve("retry-a.jar");
            final Path secondJar = tempDir.resolve("retry-b.jar");
            try {
                writeExtensionJar(firstJar, "1.0", FIRST_EXT_PLUGIN, false, false);
                writeExtensionJar(secondJar, "1.0", SECOND_EXT_PLUGIN, false, false);
                service.loadExtOrUploadPlugins(null);
                final List<ShenyuPlugin> stale = webHandler.getPlugins();
                final ShenyuPlugin first = catalog.findInstalledPlugin(FIRST_EXT_PLUGIN).orElseThrow();
                final ShenyuPlugin second = catalog.findInstalledPlugin(SECOND_EXT_PLUGIN).orElseThrow();
                assertTrue(stale.contains(first));
                assertTrue(stale.contains(second));
                final boolean firstComesFirst = stale.indexOf(first) < stale.indexOf(second);
                final ShenyuPlugin live = firstComesFirst ? first : second;
                final ShenyuPlugin later = firstComesFirst ? second : first;
                final ShenyuPluginClassLoader liveLoader = (ShenyuPluginClassLoader) live.getClass().getClassLoader();

                writeExtensionJar(firstComesFirst ? secondJar : firstJar, "2.0", later.named(), false, false);
                service.loadExtOrUploadPlugins(null);
                assertTrue(((ShenyuPluginClassLoader) later.getClass().getClassLoader()).isRetired());

                final AtomicInteger attempts = new AtomicInteger();
                final List<ShenyuPlugin> staleOnEveryRead = new AbstractList<ShenyuPlugin>() {
                    @Override
                    public ShenyuPlugin get(final int index) {
                        return stale.get(index);
                    }

                    @Override
                    public int size() {
                        return stale.size();
                    }

                    @Override
                    public Iterator<ShenyuPlugin> iterator() {
                        attempts.incrementAndGet();
                        return stale.iterator();
                    }
                };
                ReflectionTestUtils.setField(webHandler, "plugins", staleOnEveryRead);

                StepVerifier.create(webHandler.handle(MockServerWebExchange.from(MockServerHttpRequest.get("/stale"))))
                        .expectError(IllegalStateException.class).verify(Duration.ofSeconds(2));

                assertEquals(8, attempts.get(), "the handler must stop after LEASE_RETRY_ATTEMPTS");
                assertEquals(0, liveLoader.getActiveLeaseCount(), "each failed attempt must release the lease acquired for the live loader");
                assertFalse(liveLoader.isRetired());
                assertFalse(liveLoader.isClosed());
            } finally {
                ShenyuPluginClassLoaderHolder.getSingleton().removePluginClassLoader(firstJar.toString());
                ShenyuPluginClassLoaderHolder.getSingleton().removePluginClassLoader(secondJar.toString());
            }
        }
    }

    private ShenyuWebHandler newExtWebHandler(final ShenyuConfig config) {
        config.getExtPlugin().setEnabled(false);
        config.getExtPlugin().setPath(tempDir.toString());
        return new ShenyuWebHandler(List.of(simplePlugin(BUILT_IN_NAME, 1)), null, config);
    }

    private ShenyuLoaderService newLoaderService(final ShenyuWebHandler webHandler, final ShenyuConfig config) {
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(),
                mock(ApplicationEventPublisher.class), config.getSelectorMatchCache(), config.getRuleMatchCache());
        return new ShenyuLoaderService(webHandler, subscriber, config);
    }

    @Test
    public void compileFailureInSecondaryListenerIsIsolatedFromLegacyAndPeers() {
        ShenyuPlugin builtIn = simplePlugin(BUILT_IN_NAME, 1);
        ShenyuConfig config = new ShenyuConfig();
        config.getScheduler().setEnabled(false);
        ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(builtIn), mock(ShenyuLoaderService.class), config);
        ShenyuPluginCatalog catalog = webHandler.getPluginCatalog();

        AtomicBoolean graphFailedClosed = new AtomicBoolean();
        AtomicReference<PluginLifecycleEvent> peerObserved = new AtomicReference<>();
        catalog.registerListener(event -> {
            graphFailedClosed.set(true);
            throw new IllegalStateException("simulated graph compile failure");
        });
        catalog.registerListener(peerObserved::set);

        ShenyuPlugin replacement = simplePlugin(REQUIRED_PLUGIN, 2);
        webHandler.putExtPlugins(List.of(replacement));

        assertTrue(graphFailedClosed.get());
        assertEquals(PluginLifecycleEvent.Type.EXTENSION_UPDATED, peerObserved.get().getType());
        assertTrue(webHandler.getPlugins().contains(replacement), "LEGACY chain update must not be blocked by GRAPH compile failure");
        StepVerifier.create(webHandler.handle(MockServerWebExchange.from(MockServerHttpRequest.get("/ok"))))
                .expectComplete().verify(Duration.ofSeconds(2));
    }

    @Test
    public void catalogSnapshotDoesNotFreezeLiveBusinessCaches() {
        ShenyuPlugin plugin = simplePlugin(LIVE_CACHE_PLUGIN, 1);
        ShenyuConfig config = new ShenyuConfig();
        config.getScheduler().setEnabled(false);
        ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(plugin), mock(ShenyuLoaderService.class), config);
        PluginData initial = PluginData.builder().name(LIVE_CACHE_PLUGIN).enabled(true).config("{\"v\":1}").sort(1).build();
        BaseDataCache.getInstance().cachePluginData(initial);

        AtomicReference<PluginLifecycleEvent> captured = new AtomicReference<>();
        webHandler.getPluginCatalog().registerListener(captured::set);
        webHandler.onApplicationEvent(new PluginHandlerEvent(PluginHandlerEventEnum.SORTED, initial));

        PluginData updated = PluginData.builder().name(LIVE_CACHE_PLUGIN).enabled(true).config("{\"v\":2}").sort(1).build();
        BaseDataCache.getInstance().cachePluginData(updated);

        assertSame(plugin, captured.get().getInstalledPlugins().get(LIVE_CACHE_PLUGIN));
        assertEquals("{\"v\":2}", BaseDataCache.getInstance().obtainPluginData(LIVE_CACHE_PLUGIN).getConfig());
    }

    private void assertDeferredRetirement(final boolean cancelInFlight) throws IOException {
        try (GenericApplicationContext context = new GenericApplicationContext()) {
            context.refresh();
            SpringBeanUtils.getInstance().setApplicationContext(context);
            ShenyuConfig config = new ShenyuConfig();
            config.getExtPlugin().setEnabled(false);
            config.getExtPlugin().setPath(tempDir.toString());
            ShenyuPlugin builtIn = simplePlugin(BUILT_IN_NAME, 1);
            ShenyuWebHandler webHandler = new ShenyuWebHandler(List.of(builtIn), null, config);
            CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(),
                    config.getSelectorMatchCache(), config.getRuleMatchCache());
            ShenyuLoaderService service = new ShenyuLoaderService(webHandler, subscriber, config);
            Path jar = tempDir.resolve("lease-ext.jar");
            try {
                writeExtensionJar(jar, "1.0", REQUIRED_PLUGIN, false, true);
                service.loadExtOrUploadPlugins(null);
                ShenyuPlugin pluginV1 = webHandler.getPluginCatalog().findInstalledPlugin(REQUIRED_PLUGIN).orElseThrow();
                ShenyuPluginClassLoader loaderV1 = (ShenyuPluginClassLoader) pluginV1.getClass().getClassLoader();
                final String beanV1 = findBeanName(context, pluginV1);

                Sinks.Empty<Void> pending = Sinks.empty();
                BlockingDelegate.setPending(pending);
                Disposable subscription = webHandler.handle(
                        MockServerWebExchange.from(MockServerHttpRequest.get("/in-flight"))).subscribe();
                assertEquals(1, loaderV1.getActiveLeaseCount());

                // Replace jar while request on v1 is still in flight.
                writeExtensionJar(jar, "2.0", REQUIRED_PLUGIN, false, false);
                service.loadExtOrUploadPlugins(null);

                ShenyuPlugin pluginV2 = webHandler.getPluginCatalog().findInstalledPlugin(REQUIRED_PLUGIN).orElseThrow();
                assertNotSame(pluginV1, pluginV2);
                assertTrue(loaderV1.isRetired(), "displaced loader must be marked retired");
                assertFalse(loaderV1.isClosed(), "displaced loader must not close while in-flight lease is held");
                assertTrue(context.containsBean(beanV1), "Spring bean of displaced loader must survive while request is active");

                // New requests immediately execute v2 without waiting for v1 to finish.
                StepVerifier.create(webHandler.handle(MockServerWebExchange.from(MockServerHttpRequest.get("/new-request"))))
                        .expectComplete().verify(Duration.ofSeconds(2));

                if (cancelInFlight) {
                    subscription.dispose();
                } else {
                    pending.tryEmitEmpty();
                }

                assertEquals(0, loaderV1.getActiveLeaseCount());
                assertTrue(loaderV1.isClosed(), "displaced loader must close once final active lease releases");
                assertFalse(context.containsBean(beanV1), "Spring bean of displaced loader must be destroyed after lease release");
            } finally {
                ShenyuPluginClassLoaderHolder.getSingleton().removePluginClassLoader(jar.toString());
            }
        }
    }

    private String findBeanName(final GenericApplicationContext context, final ShenyuPlugin target) {
        for (String name : context.getBeanDefinitionNames()) {
            if (context.getBean(name) == target) {
                return name;
            }
        }
        throw new IllegalStateException("Bean not found in context");
    }

    private ShenyuPlugin simplePlugin(final String name, final int order) {
        ShenyuPlugin plugin = mock(ShenyuPlugin.class, name);
        when(plugin.named()).thenReturn(name);
        when(plugin.getOrder()).thenReturn(order);
        when(plugin.execute(any(), any())).thenAnswer(invocation -> {
            ServerWebExchange exchange = invocation.getArgument(0);
            ShenyuPluginChain chain = invocation.getArgument(1);
            return chain.execute(exchange);
        });
        return plugin;
    }

    private void writeExtensionJar(final Path path, final String version, final String pluginName,
                                   final boolean includeHandler, final boolean blockingExecute) throws IOException {
        try (OutputStream output = Files.newOutputStream(path); JarOutputStream jar = new JarOutputStream(output)) {
            jar.putNextEntry(new JarEntry("META-INF/maven/org.apache.shenyu/plugin/pom.properties"));
            Properties properties = new Properties();
            properties.setProperty("groupId", "org.apache.shenyu");
            properties.setProperty("artifactId", "plugin");
            properties.setProperty("version", version);
            properties.store(jar, null);
            jar.closeEntry();

            String pluginClass = "fixture.catalog.ExtPlugin";
            byte[] pluginBytes = new ByteBuddy().subclass(Object.class).name(pluginClass).implement(ShenyuPlugin.class)
                    .method(named("named")).intercept(FixedValue.value(pluginName))
                    .method(named("getOrder")).intercept(FixedValue.value(10))
                    .method(named("execute")).intercept(blockingExecute
                            ? MethodDelegation.to(BlockingDelegate.class)
                            : MethodDelegation.to(PassThroughDelegate.class))
                    .make().getBytes();
            addClass(jar, pluginClass, pluginBytes);

            if (includeHandler) {
                String handlerClass = "fixture.catalog.ExtHandler";
                byte[] handlerBytes = new ByteBuddy().subclass(Object.class).name(handlerClass).implement(PluginDataHandler.class)
                        .method(named("pluginNamed")).intercept(FixedValue.value(pluginName))
                        .method(named("handlerPlugin")).intercept(StubMethod.INSTANCE)
                        .make().getBytes();
                addClass(jar, handlerClass, handlerBytes);
            }
        }
    }

    private void addClass(final JarOutputStream jar, final String className, final byte[] bytes) throws IOException {
        jar.putNextEntry(new JarEntry(className.replace('.', '/') + ".class"));
        jar.write(bytes);
        jar.closeEntry();
    }

    /**
     * ByteBuddy delegate for pass-through extension plugins.
     */
    public static final class PassThroughDelegate {

        /**
         * Forward directly to the next plugin in chain.
         *
         * @param exchange exchange
         * @param chain    chain
         * @return completion mono
         */
        public static Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
            return chain.execute(exchange);
        }
    }

    /**
     * ByteBuddy delegate holding an extension execution open until test release.
     */
    public static final class BlockingDelegate {

        private static final AtomicReference<Sinks.Empty<Void>> PENDING = new AtomicReference<>();

        static void setPending(final Sinks.Empty<Void> sink) {
            PENDING.set(sink);
        }

        static void reset() {
            PENDING.set(null);
        }

        /**
         * Suspend request completion on the test sink.
         *
         * @param exchange exchange
         * @param chain    chain
         * @return pending mono
         */
        public static Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
            Sinks.Empty<Void> sink = PENDING.get();
            return Objects.isNull(sink) ? chain.execute(exchange) : sink.asMono();
        }
    }
}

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

package org.apache.shenyu.sync.data.zookeeper;

import org.apache.curator.framework.recipes.cache.ChildData;
import org.apache.curator.framework.recipes.cache.CuratorCacheListener;
import org.apache.curator.test.TestingServer;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.constant.DefaultPathConstants;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.infra.zookeeper.client.ZookeeperClient;
import org.apache.shenyu.infra.zookeeper.config.ZookeeperConfig;
import org.apache.shenyu.sync.data.api.AuthDataSubscriber;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamDataSubscriber;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamKey;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.apache.shenyu.sync.data.api.ProxySelectorDataSubscriber;
import org.apache.zookeeper.CreateMode;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.TimeUnit;
import java.util.function.BooleanSupplier;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.verifyNoMoreInteractions;
import static org.mockito.Mockito.when;

/**
 * Unit tests for {@link ZookeeperSyncDataService}.
 */
public final class ZookeeperSyncDataServiceTest {

    private static final String NAMESPACE_PATH = Constants.PATH_SEPARATOR + Constants.SYS_DEFAULT_NAMESPACE_ID;

    @Test
    public void testDiscoveryUpstreamDeleteUsesOldNodeWithoutPayload() {
        ZookeeperClient zkClient = mock(ZookeeperClient.class);
        Map<String, CuratorCacheListener> listeners = new HashMap<>();
        doAnswer(invocation -> {
            CuratorCacheListener registered = invocation.getArgument(1);
            listeners.put(invocation.getArgument(0), registered);
            return null;
        }).when(zkClient).addCuratorCache(any(), any(CuratorCacheListener[].class));
        ShenyuConfig config = mock(ShenyuConfig.class);
        when(config.getNamespace()).thenReturn(Constants.SYS_DEFAULT_NAMESPACE_ID);
        DiscoveryUpstreamDataSubscriber subscriber = mock(DiscoveryUpstreamDataSubscriber.class);
        new ZookeeperSyncDataService(config, zkClient, mock(PluginDataSubscriber.class), Collections.emptyList(),
                Collections.emptyList(), Collections.emptyList(), Collections.singletonList(subscriber));

        String registerPath = NAMESPACE_PATH + DefaultPathConstants.DISCOVERY_UPSTREAM;
        ChildData oldData = mock(ChildData.class);
        when(oldData.getPath()).thenReturn(registerPath + "/divide/selector-id");
        listeners.get(registerPath).event(CuratorCacheListener.Type.NODE_DELETED, oldData, null);

        verify(subscriber).unSubscribe(argThat(key -> "divide".equals(key.pluginName())
                && "selector-id".equals(key.selectorId())));
        verify(subscriber, never()).onSubscribe(any());
    }

    @Test
    public void testDeletedNodeUsesOldData() {
        ZookeeperClient zkClient = mock(ZookeeperClient.class);
        PluginDataSubscriber pluginDataSubscriber = mock(PluginDataSubscriber.class);
        ShenyuConfig shenyuConfig = mock(ShenyuConfig.class);
        when(shenyuConfig.getNamespace()).thenReturn(Constants.SYS_DEFAULT_NAMESPACE_ID);
        new ZookeeperSyncDataService(shenyuConfig, zkClient, pluginDataSubscriber, Collections.emptyList(),
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList());
        ArgumentCaptor<CuratorCacheListener> listenerCaptor = ArgumentCaptor.forClass(CuratorCacheListener.class);
        verify(zkClient, times(7)).addCuratorCache(anyString(), listenerCaptor.capture());

        String pluginPath = NAMESPACE_PATH + "/shenyu/plugin/divide";
        ChildData oldData = new ChildData(pluginPath, null, "{}".getBytes(StandardCharsets.UTF_8));
        listenerCaptor.getAllValues().forEach(listener ->
                listener.event(CuratorCacheListener.Type.NODE_DELETED, oldData, null));

        verify(pluginDataSubscriber).unSubscribe(argThat(pluginData -> "divide".equals(pluginData.getName())));
    }

    @Test
    public void testWatcherDataRegistersAllSevenPathCachesAndClose() {
        Fixture fixture = createFixture();

        Set<String> expectedPaths = Set.of(
                NAMESPACE_PATH + DefaultPathConstants.PLUGIN_PARENT,
                NAMESPACE_PATH + DefaultPathConstants.SELECTOR_PARENT,
                NAMESPACE_PATH + DefaultPathConstants.RULE_PARENT,
                NAMESPACE_PATH + DefaultPathConstants.PROXY_SELECTOR,
                NAMESPACE_PATH + DefaultPathConstants.DISCOVERY_UPSTREAM,
                NAMESPACE_PATH + DefaultPathConstants.APP_AUTH_PARENT,
                NAMESPACE_PATH + DefaultPathConstants.META_DATA);
        assertEquals(expectedPaths, fixture.listeners.keySet());

        fixture.service.close();
        verify(fixture.zkClient).close();
    }

    @Test
    public void testNodeCreatedAndChangedDispatchPutEventsForAllDataTypes() {
        Fixture fixture = createFixture();

        dispatchPutEvents(fixture, CuratorCacheListener.Type.NODE_CREATED, "created");
        dispatchPutEvents(fixture, CuratorCacheListener.Type.NODE_CHANGED, "changed");

        verify(fixture.pluginDataSubscriber).onSubscribe(argThat(p -> "created".equals(p.getName())));
        verify(fixture.pluginDataSubscriber).onSubscribe(argThat(p -> "changed".equals(p.getName())));
        verify(fixture.pluginDataSubscriber).onSelectorSubscribe(argThat(s -> "created".equals(s.getName())));
        verify(fixture.pluginDataSubscriber).onSelectorSubscribe(argThat(s -> "changed".equals(s.getName())));
        verify(fixture.pluginDataSubscriber).onRuleSubscribe(argThat(r -> "created".equals(r.getName())));
        verify(fixture.pluginDataSubscriber).onRuleSubscribe(argThat(r -> "changed".equals(r.getName())));
        verify(fixture.proxySelectorDataSubscriber).onSubscribe(argThat(ps -> "ps-1".equals(ps.getId())
                && "tcp".equals(ps.getPluginName()) && "created".equals(ps.getName())));
        verify(fixture.proxySelectorDataSubscriber).onSubscribe(argThat(ps -> "ps-1".equals(ps.getId())
                && "tcp".equals(ps.getPluginName()) && "changed".equals(ps.getName())));
        verify(fixture.discoveryUpstreamDataSubscriber).onSubscribe(argThat(ds -> "created".equals(ds.getSelectorName())));
        verify(fixture.discoveryUpstreamDataSubscriber).onSubscribe(argThat(ds -> "changed".equals(ds.getSelectorName())));
        verify(fixture.authDataSubscriber).onSubscribe(argThat(a -> "created".equals(a.getAppKey())));
        verify(fixture.authDataSubscriber).onSubscribe(argThat(a -> "changed".equals(a.getAppKey())));
        verify(fixture.metaDataSubscriber).onSubscribe(argThat(m -> "created".equals(m.getId())));
        verify(fixture.metaDataSubscriber).onSubscribe(argThat(m -> "changed".equals(m.getId())));
        verifyNoMoreInteractions(fixture.pluginDataSubscriber, fixture.metaDataSubscriber,
                fixture.authDataSubscriber, fixture.proxySelectorDataSubscriber, fixture.discoveryUpstreamDataSubscriber);
    }

    @Test
    public void testNodeDeletedDispatchesDeleteEventsForRemainingPathTypes() {
        Fixture fixture = createFixture();

        String selectorPath = NAMESPACE_PATH + DefaultPathConstants.SELECTOR_PARENT + "/divide/sel-1";
        fixture.listeners.get(NAMESPACE_PATH + DefaultPathConstants.SELECTOR_PARENT)
                .event(CuratorCacheListener.Type.NODE_DELETED, childData(selectorPath, null), null);
        verify(fixture.pluginDataSubscriber).unSelectorSubscribe(argThat(s ->
                "divide".equals(s.getPluginName()) && "sel-1".equals(s.getId())));

        String rulePath = NAMESPACE_PATH + DefaultPathConstants.RULE_PARENT + "/divide/selector1-rule1";
        fixture.listeners.get(NAMESPACE_PATH + DefaultPathConstants.RULE_PARENT)
                .event(CuratorCacheListener.Type.NODE_DELETED, childData(rulePath, null), null);
        verify(fixture.pluginDataSubscriber).unRuleSubscribe(argThat(r ->
                "divide".equals(r.getPluginName()) && "selector1".equals(r.getSelectorId()) && "rule1".equals(r.getId())));

        String proxyPath = NAMESPACE_PATH + DefaultPathConstants.PROXY_SELECTOR + "/tcp/ps-1";
        fixture.listeners.get(NAMESPACE_PATH + DefaultPathConstants.PROXY_SELECTOR)
                .event(CuratorCacheListener.Type.NODE_DELETED, childData(proxyPath, null), null);
        verify(fixture.proxySelectorDataSubscriber).unSubscribe(argThat(ps ->
                "tcp".equals(ps.getPluginName()) && "ps-1".equals(ps.getId())));

        String authPath = NAMESPACE_PATH + DefaultPathConstants.APP_AUTH_PARENT + "/app-key-1";
        fixture.listeners.get(NAMESPACE_PATH + DefaultPathConstants.APP_AUTH_PARENT)
                .event(CuratorCacheListener.Type.NODE_DELETED, childData(authPath, null), null);
        verify(fixture.authDataSubscriber).unSubscribe(argThat(a -> "app-key-1".equals(a.getAppKey())));

        String metaPath = NAMESPACE_PATH + DefaultPathConstants.META_DATA + "/%2Fhttp%2Ftest%2FfindById";
        fixture.listeners.get(NAMESPACE_PATH + DefaultPathConstants.META_DATA)
                .event(CuratorCacheListener.Type.NODE_DELETED, childData(metaPath, null), null);
        ArgumentCaptor<MetaData> metaCaptor = ArgumentCaptor.forClass(MetaData.class);
        verify(fixture.metaDataSubscriber).unSubscribe(metaCaptor.capture());
        assertEquals("/http/test/findById", metaCaptor.getValue().getPath());

        String discoveryPath = NAMESPACE_PATH + DefaultPathConstants.DISCOVERY_UPSTREAM + "/divide/sel-2";
        fixture.listeners.get(NAMESPACE_PATH + DefaultPathConstants.DISCOVERY_UPSTREAM)
                .event(CuratorCacheListener.Type.NODE_DELETED, childData(discoveryPath, null), null);
        verify(fixture.discoveryUpstreamDataSubscriber).unSubscribe(new DiscoveryUpstreamKey("divide", "sel-2", null));
    }

    @Test
    public void testHandleEventIgnoresInvalidNullAndMismatchedPathsAndTypes() {
        Fixture fixture = createFixture();
        ChildData nullPathData = mock(ChildData.class);
        when(nullPathData.getData()).thenReturn("{}".getBytes(StandardCharsets.UTF_8));
        when(nullPathData.getPath()).thenReturn(null);
        ChildData emptyPathData = mock(ChildData.class);
        when(emptyPathData.getData()).thenReturn("{}".getBytes(StandardCharsets.UTF_8));
        when(emptyPathData.getPath()).thenReturn("");

        String pluginParent = NAMESPACE_PATH + DefaultPathConstants.PLUGIN_PARENT;
        CuratorCacheListener pluginListener = fixture.listeners.get(pluginParent);
        String validPluginPath = pluginParent + "/divide";
        pluginListener.event(CuratorCacheListener.Type.NODE_CREATED, null, null);
        pluginListener.event(CuratorCacheListener.Type.NODE_CREATED, null, childData(validPluginPath, null));
        pluginListener.event(CuratorCacheListener.Type.NODE_CHANGED, null, null);
        pluginListener.event(CuratorCacheListener.Type.NODE_CHANGED, null, childData(validPluginPath, null));
        pluginListener.event(CuratorCacheListener.Type.NODE_DELETED, null, null);
        pluginListener.event(CuratorCacheListener.Type.NODE_CREATED, null, nullPathData);
        pluginListener.event(CuratorCacheListener.Type.NODE_CREATED, null, emptyPathData);
        pluginListener.event(CuratorCacheListener.Type.NODE_CREATED, null, childData(NAMESPACE_PATH + "/shenyu/other/divide", "{}"));
        pluginListener.event(CuratorCacheListener.Type.NODE_CREATED, null, childData("/other-ns/shenyu/plugin/divide", "{}"));

        verifyNoInteractions(fixture.pluginDataSubscriber, fixture.metaDataSubscriber,
                fixture.authDataSubscriber, fixture.proxySelectorDataSubscriber, fixture.discoveryUpstreamDataSubscriber);
    }

    private void dispatchPutEvents(final Fixture fixture, final CuratorCacheListener.Type type, final String marker) {
        String pluginPath = NAMESPACE_PATH + DefaultPathConstants.PLUGIN_PARENT + "/divide";
        fixture.listeners.get(NAMESPACE_PATH + DefaultPathConstants.PLUGIN_PARENT)
                .event(type, null, childData(pluginPath, "{\"name\":\"" + marker + "\"}"));

        String selectorPath = NAMESPACE_PATH + DefaultPathConstants.SELECTOR_PARENT + "/divide/sel-1";
        fixture.listeners.get(NAMESPACE_PATH + DefaultPathConstants.SELECTOR_PARENT)
                .event(type, null, childData(selectorPath, "{\"id\":\"sel-1\",\"name\":\"" + marker + "\"}"));

        String rulePath = NAMESPACE_PATH + DefaultPathConstants.RULE_PARENT + "/divide/sel-1-rule-1";
        fixture.listeners.get(NAMESPACE_PATH + DefaultPathConstants.RULE_PARENT)
                .event(type, null, childData(rulePath, "{\"id\":\"rule-1\",\"name\":\"" + marker + "\"}"));

        String proxyPath = NAMESPACE_PATH + DefaultPathConstants.PROXY_SELECTOR + "/tcp/ps-1";
        fixture.listeners.get(NAMESPACE_PATH + DefaultPathConstants.PROXY_SELECTOR)
                .event(type, null, childData(proxyPath, "{\"name\":\"" + marker + "\"}"));

        String discoveryPath = NAMESPACE_PATH + DefaultPathConstants.DISCOVERY_UPSTREAM + "/divide/sel-1";
        fixture.listeners.get(NAMESPACE_PATH + DefaultPathConstants.DISCOVERY_UPSTREAM)
                .event(type, null, childData(discoveryPath, "{\"pluginName\":\"divide\",\"selectorId\":\"sel-1\",\"selectorName\":\"" + marker + "\"}"));

        String authPath = NAMESPACE_PATH + DefaultPathConstants.APP_AUTH_PARENT + "/" + marker;
        fixture.listeners.get(NAMESPACE_PATH + DefaultPathConstants.APP_AUTH_PARENT)
                .event(type, null, childData(authPath, "{\"appKey\":\"" + marker + "\"}"));

        String metaPath = NAMESPACE_PATH + DefaultPathConstants.META_DATA + "/" + marker;
        fixture.listeners.get(NAMESPACE_PATH + DefaultPathConstants.META_DATA)
                .event(type, null, childData(metaPath, "{\"id\":\"" + marker + "\"}"));
    }

    private static ChildData childData(final String path, final String payload) {
        byte[] bytes = Objects.isNull(payload) ? null : payload.getBytes(StandardCharsets.UTF_8);
        return new ChildData(path, null, bytes);
    }

    private Fixture createFixture() {
        ZookeeperClient zkClient = mock(ZookeeperClient.class);
        Map<String, CuratorCacheListener> listeners = new HashMap<>();
        doAnswer(invocation -> {
            listeners.put(invocation.getArgument(0), invocation.getArgument(1));
            return null;
        }).when(zkClient).addCuratorCache(any(), any(CuratorCacheListener[].class));

        ShenyuConfig config = new ShenyuConfig();
        config.setNamespace(Constants.SYS_DEFAULT_NAMESPACE_ID);
        PluginDataSubscriber pluginDataSubscriber = mock(PluginDataSubscriber.class);
        MetaDataSubscriber metaDataSubscriber = mock(MetaDataSubscriber.class);
        AuthDataSubscriber authDataSubscriber = mock(AuthDataSubscriber.class);
        ProxySelectorDataSubscriber proxySelectorDataSubscriber = mock(ProxySelectorDataSubscriber.class);
        DiscoveryUpstreamDataSubscriber discoveryUpstreamDataSubscriber = mock(DiscoveryUpstreamDataSubscriber.class);

        ZookeeperSyncDataService service = new ZookeeperSyncDataService(
                config,
                zkClient,
                pluginDataSubscriber,
                List.of(metaDataSubscriber),
                List.of(authDataSubscriber),
                List.of(proxySelectorDataSubscriber),
                List.of(discoveryUpstreamDataSubscriber));

        return new Fixture(service, zkClient, listeners, pluginDataSubscriber, metaDataSubscriber,
                authDataSubscriber, proxySelectorDataSubscriber, discoveryUpstreamDataSubscriber);
    }

    @Test
    public void testNestedMetadataStaysCachedWhenItsParentIsDeleted() throws Exception {
        try (TestingServer server = new TestingServer()) {
            ZookeeperConfig zkConfig = ZookeeperConfig.builder().url(server.getConnectString())
                    .baseSleepTimeMilliseconds(1000).maxSleepTimeMilliseconds(3000).maxRetries(3)
                    .connectionTimeoutMilliseconds(3000).sessionTimeoutMilliseconds(3000).build();
            try (ZookeeperClient admin = new ZookeeperClient(zkConfig); ZookeeperClient gateway = new ZookeeperClient(zkConfig)) {
                admin.start();
                gateway.start();
                Map<String, MetaData> cached = new ConcurrentHashMap<>();
                startGateway(gateway, cached);
                String order = DefaultPathConstants.buildMetaDataPath(Constants.SYS_DEFAULT_NAMESPACE_ID, "/order");
                String findById = DefaultPathConstants.buildMetaDataPath(Constants.SYS_DEFAULT_NAMESPACE_ID, "/order/findById");
                admin.createOrUpdate(order, MetaData.builder().id("1").path("/order").build(), CreateMode.PERSISTENT);
                admin.createOrUpdate(findById, MetaData.builder().id("2").path("/order/findById").build(), CreateMode.PERSISTENT);
                assertTrue(await(() -> cached.size() == 2), "the gateway caches both records: " + cached.keySet());

                admin.deleteKeepingChildren(order);
                // written last, so the gateway has handled the deletion when it caches this record
                String last = DefaultPathConstants.buildMetaDataPath(Constants.SYS_DEFAULT_NAMESPACE_ID, "/last");
                admin.createOrUpdate(last, MetaData.builder().id("3").path("/last").build(), CreateMode.PERSISTENT);

                assertTrue(await(() -> cached.keySet().equals(Set.of("/order/findById", "/last"))), "the gateway caches " + cached.keySet());
            }
        }
    }

    private static void startGateway(final ZookeeperClient zkClient, final Map<String, MetaData> cached) {
        MetaDataSubscriber subscriber = new MetaDataSubscriber() {
            @Override
            public void onSubscribe(final MetaData metaData) {
                cached.put(metaData.getPath(), metaData);
            }

            @Override
            public void unSubscribe(final MetaData metaData) {
                cached.remove(metaData.getPath());
            }
        };
        ShenyuConfig config = mock(ShenyuConfig.class);
        when(config.getNamespace()).thenReturn(Constants.SYS_DEFAULT_NAMESPACE_ID);
        new ZookeeperSyncDataService(config, zkClient, mock(PluginDataSubscriber.class), Collections.singletonList(subscriber),
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList());
    }

    private static boolean await(final BooleanSupplier condition) throws InterruptedException {
        long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(10);
        while (!condition.getAsBoolean() && System.nanoTime() < deadline) {
            TimeUnit.MILLISECONDS.sleep(50);
        }
        return condition.getAsBoolean();
    }

    private static final class Fixture {

        private final ZookeeperSyncDataService service;

        private final ZookeeperClient zkClient;

        private final Map<String, CuratorCacheListener> listeners;

        private final PluginDataSubscriber pluginDataSubscriber;

        private final MetaDataSubscriber metaDataSubscriber;

        private final AuthDataSubscriber authDataSubscriber;

        private final ProxySelectorDataSubscriber proxySelectorDataSubscriber;

        private final DiscoveryUpstreamDataSubscriber discoveryUpstreamDataSubscriber;

        private Fixture(final ZookeeperSyncDataService service,
                        final ZookeeperClient zkClient,
                        final Map<String, CuratorCacheListener> listeners,
                        final PluginDataSubscriber pluginDataSubscriber,
                        final MetaDataSubscriber metaDataSubscriber,
                        final AuthDataSubscriber authDataSubscriber,
                        final ProxySelectorDataSubscriber proxySelectorDataSubscriber,
                        final DiscoveryUpstreamDataSubscriber discoveryUpstreamDataSubscriber) {
            this.service = service;
            this.zkClient = zkClient;
            this.listeners = listeners;
            this.pluginDataSubscriber = pluginDataSubscriber;
            this.metaDataSubscriber = metaDataSubscriber;
            this.authDataSubscriber = authDataSubscriber;
            this.proxySelectorDataSubscriber = proxySelectorDataSubscriber;
            this.discoveryUpstreamDataSubscriber = discoveryUpstreamDataSubscriber;
        }
    }
}

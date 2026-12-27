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

package org.apache.shenyu.sync.data.nacos;

import com.alibaba.nacos.api.config.ConfigService;
import com.alibaba.nacos.api.config.listener.Listener;
import com.alibaba.nacos.api.exception.NacosException;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.NacosPathConstants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.sync.data.api.AuthDataSubscriber;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamDataSubscriber;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamKey;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.apache.shenyu.sync.data.api.ProxySelectorDataSubscriber;
import org.apache.shenyu.sync.data.nacos.handler.NacosMockConfigService;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;

import java.util.Collections;
import java.util.HashMap;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Consumer;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyLong;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoMoreInteractions;
import static org.mockito.Mockito.when;

/**
 * Unit tests for {@link NacosSyncDataService}.
 */
public final class NacosSyncDataServiceTest {

    private static final String NAMESPACE = "ns-test";

    private static final long TIMEOUT_MS = 3000L;

    private static final String PLUGIN_LIST_KEY = NAMESPACE + ".plugin.list";

    private static final String PLUGIN_KEY = NAMESPACE + ".plugin.divide";

    private static final String SELECTOR_LIST_KEY = NAMESPACE + ".selector.divide.list";

    private static final String SELECTOR_KEY = NAMESPACE + ".selector.divide.sel-1";

    private static final String RULE_LIST_KEY = NAMESPACE + ".rule.divide.sel-1.list";

    private static final String RULE_KEY = NAMESPACE + ".rule.divide.sel-1.rule-1";

    private static final String PROXY_LIST_KEY = NAMESPACE + ".proxy.selector.divide.list";

    private static final String PROXY_KEY = NAMESPACE + ".proxy.selector.divide.ps-1";

    private static final String DISCOVERY_LIST_KEY = NAMESPACE + ".discovery.divide.list";

    private static final String DISCOVERY_KEY = NAMESPACE + ".discovery.divide.sel-1";

    private static final String AUTH_LIST_KEY = NAMESPACE + ".auth.list";

    private static final String AUTH_KEY = NAMESPACE + ".auth.app-1";

    private static final String META_LIST_KEY = NAMESPACE + ".meta.list";

    private static final String META_KEY = NAMESPACE + ".meta.meta-1";

    @Test
    public void testCloseWithMockConfigService() {
        NacosSyncDataService service = new NacosSyncDataService(new NacosMockConfigService(), null,
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList(),
                Collections.emptyList(), shenyuConfig());
        assertDoesNotThrow(service::close);
    }

    @Test
    public void testStartWatchCascadesAndNotifiesAllSubscribers() throws NacosException {
        Fixture fixture = createPopulatedFixture();

        assertEquals(14, fixture.listeners.size());
        fixture.listeners.values().forEach(listener -> assertNull(listener.getExecutor()));

        verify(fixture.pluginDataSubscriber).onSubscribe(argThat(plugin -> "divide".equals(plugin.getName())));
        verify(fixture.pluginDataSubscriber).onSelectorSubscribe(argThat(selector -> "sel-1".equals(selector.getId())));
        verify(fixture.pluginDataSubscriber).onRuleSubscribe(argThat(rule -> "rule-1".equals(rule.getId())));
        verify(fixture.proxySelectorDataSubscriber).onSubscribe(argThat(ps -> "ps-1".equals(ps.getId())));
        verify(fixture.discoveryUpstreamDataSubscriber).onSubscribe(argThat(ds -> "sel-1".equals(ds.getSelectorId())));
        verify(fixture.authDataSubscriber).onSubscribe(argThat(auth -> "app-1".equals(auth.getAppKey())));
        verify(fixture.metaDataSubscriber).onSubscribe(argThat(meta -> "meta-1".equals(meta.getId())));
        verifyNoMoreInteractions(fixture.pluginDataSubscriber, fixture.metaDataSubscriber,
                fixture.authDataSubscriber, fixture.proxySelectorDataSubscriber, fixture.discoveryUpstreamDataSubscriber);
    }

    @Test
    public void testListenerReceiveConfigInfoHandlesUpdatesDeletesAndBlankListPayloads() throws NacosException {
        Fixture fixture = createPopulatedFixture();

        fixture.listeners.get(PLUGIN_KEY).receiveConfigInfo("{\"name\":\"divide\",\"enabled\":false}");
        verify(fixture.pluginDataSubscriber).onSubscribe(argThat(p -> "divide".equals(p.getName()) && !p.getEnabled()));

        fixture.listeners.get(SELECTOR_KEY).receiveConfigInfo("{\"id\":\"sel-1\",\"pluginName\":\"divide\",\"name\":\"updated\"}");
        verify(fixture.pluginDataSubscriber).onSelectorSubscribe(argThat(s -> "updated".equals(s.getName())));

        fixture.listeners.get(RULE_KEY).receiveConfigInfo("{\"id\":\"rule-1\",\"selectorId\":\"sel-1\",\"pluginName\":\"divide\",\"name\":\"r-updated\"}");
        verify(fixture.pluginDataSubscriber).onRuleSubscribe(argThat(r -> "r-updated".equals(r.getName())));

        fixture.listeners.get(AUTH_KEY).receiveConfigInfo("{\"appKey\":\"app-1\",\"appSecret\":\"sec\"}");
        verify(fixture.authDataSubscriber).onSubscribe(argThat(a -> "sec".equals(a.getAppSecret())));

        fixture.listeners.get(META_KEY).receiveConfigInfo("{\"id\":\"meta-1\",\"path\":\"/updated\"}");
        verify(fixture.metaDataSubscriber).onSubscribe(argThat(m -> "/updated".equals(m.getPath())));

        fixture.listeners.get(PROXY_KEY).receiveConfigInfo("{\"id\":\"ps-1\",\"pluginName\":\"divide\",\"name\":\"ps-updated\"}");
        verify(fixture.proxySelectorDataSubscriber).onSubscribe(argThat(ps -> "ps-updated".equals(ps.getName())));

        fixture.listeners.get(DISCOVERY_KEY).receiveConfigInfo("{\"pluginName\":\"divide\",\"selectorId\":\"sel-1\",\"selectorName\":\"ds-updated\"}");
        verify(fixture.discoveryUpstreamDataSubscriber).onSubscribe(argThat(ds -> "ds-updated".equals(ds.getSelectorName())));

        // Blank payload on a list key (deleteHandler == null) falls through to updateHandler without error.
        assertDoesNotThrow(() -> fixture.listeners.get(PLUGIN_LIST_KEY).receiveConfigInfo("   "));

        // Blank payload on entity keys dispatches to deleteHandler and removes listeners.
        fixture.listeners.get(AUTH_KEY).receiveConfigInfo("");
        verify(fixture.authDataSubscriber).unSubscribe(argThat(a -> "app-1".equals(a.getAppKey())));
        verify(fixture.configService).removeListener(AUTH_KEY, NacosPathConstants.GROUP, fixture.listeners.get(AUTH_KEY));

        fixture.listeners.get(META_KEY).receiveConfigInfo(" ");
        verify(fixture.metaDataSubscriber).unSubscribe(argThat(m -> "meta-1".equals(m.getId())));
        verify(fixture.configService).removeListener(META_KEY, NacosPathConstants.GROUP, fixture.listeners.get(META_KEY));

        fixture.listeners.get(PROXY_KEY).receiveConfigInfo(null);
        verify(fixture.proxySelectorDataSubscriber).unSubscribe(argThat(ps -> "divide".equals(ps.getPluginName()) && "ps-1".equals(ps.getId())));
        verify(fixture.configService).removeListener(PROXY_KEY, NacosPathConstants.GROUP, fixture.listeners.get(PROXY_KEY));

        fixture.listeners.get(DISCOVERY_KEY).receiveConfigInfo("");
        verify(fixture.discoveryUpstreamDataSubscriber).unSubscribe(new DiscoveryUpstreamKey("divide", "sel-1", null));
        verify(fixture.configService).removeListener(DISCOVERY_KEY, NacosPathConstants.GROUP, fixture.listeners.get(DISCOVERY_KEY));

        fixture.listeners.get(RULE_KEY).receiveConfigInfo("");
        verify(fixture.pluginDataSubscriber).unRuleSubscribe(argThat(r -> "rule-1".equals(r.getId())));
        verify(fixture.configService).removeListener(RULE_KEY, NacosPathConstants.GROUP, fixture.listeners.get(RULE_KEY));

        fixture.listeners.get(SELECTOR_KEY).receiveConfigInfo("");
        verify(fixture.pluginDataSubscriber).unSelectorSubscribe(argThat(s -> "sel-1".equals(s.getId())));
        verify(fixture.configService).removeListener(SELECTOR_KEY, NacosPathConstants.GROUP, fixture.listeners.get(SELECTOR_KEY));
        verify(fixture.configService).removeListener(RULE_LIST_KEY, NacosPathConstants.GROUP, fixture.listeners.get(RULE_LIST_KEY));

        fixture.listeners.get(PLUGIN_KEY).receiveConfigInfo("");
        verify(fixture.pluginDataSubscriber).unSubscribe(argThat(p -> "divide".equals(p.getName())));
        verify(fixture.configService).removeListener(PLUGIN_KEY, NacosPathConstants.GROUP, fixture.listeners.get(PLUGIN_KEY));
        verify(fixture.configService).removeListener(SELECTOR_LIST_KEY, NacosPathConstants.GROUP, fixture.listeners.get(SELECTOR_LIST_KEY));
        verify(fixture.configService).removeListener(PROXY_LIST_KEY, NacosPathConstants.GROUP, fixture.listeners.get(PROXY_LIST_KEY));
        verify(fixture.configService).removeListener(DISCOVERY_LIST_KEY, NacosPathConstants.GROUP, fixture.listeners.get(DISCOVERY_LIST_KEY));
    }

    @Test
    public void testListenerReceiveConfigInfoSwallowsCallbackExceptions() throws NacosException {
        Fixture fixture = createPopulatedFixture();
        doThrow(new IllegalStateException("callback failure")).when(fixture.pluginDataSubscriber)
                .onSubscribe(any(PluginData.class));

        assertDoesNotThrow(() -> fixture.listeners.get(PLUGIN_KEY).receiveConfigInfo("{\"name\":\"divide\"}"));
    }

    @Test
    public void testGetServiceConfigDeduplicatesCachedKeyAndWrapsNacosException() throws NacosException {
        ConfigService configService = mock(ConfigService.class);
        when(configService.getConfigAndSignListener(anyString(), eq(NacosPathConstants.GROUP), eq(TIMEOUT_MS), any()))
                .thenReturn("[]");
        NacosSyncDataService service = new NacosSyncDataService(configService, mock(PluginDataSubscriber.class),
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList(),
                Collections.emptyList(), shenyuConfig());

        verify(configService, times(3)).getConfigAndSignListener(anyString(), eq(NacosPathConstants.GROUP), eq(TIMEOUT_MS), any());

        AtomicInteger updates = new AtomicInteger();
        String cachedResult = service.getServiceConfig(PLUGIN_LIST_KEY, value -> updates.incrementAndGet(), null);
        assertNull(cachedResult);
        assertEquals(0, updates.get());
        verifyNoMoreInteractions(configService);

        ConfigService failingService = mock(ConfigService.class);
        when(failingService.getConfigAndSignListener(anyString(), eq(NacosPathConstants.GROUP), eq(TIMEOUT_MS), any()))
                .thenThrow(new NacosException(500, "nacos unavailable"));
        ShenyuException ex = assertThrows(ShenyuException.class, () -> new NacosSyncDataService(
                failingService, mock(PluginDataSubscriber.class), Collections.emptyList(), Collections.emptyList(),
                Collections.emptyList(), Collections.emptyList(), shenyuConfig()));
        ShenyuException inner = assertInstanceOf(ShenyuException.class, ex.getCause());
        assertInstanceOf(NacosException.class, inner.getCause());
    }

    @Test
    public void testDoRemoveListenerAndCloseLifecycle() throws NacosException {
        ConfigService configService = mock(ConfigService.class);
        Map<String, Listener> registered = new HashMap<>();
        doAnswer(invocation -> {
            registered.put(invocation.getArgument(0), invocation.getArgument(3));
            return "[]";
        }).when(configService).getConfigAndSignListener(anyString(), eq(NacosPathConstants.GROUP), eq(TIMEOUT_MS), any());

        NacosSyncDataService service = new NacosSyncDataService(configService, mock(PluginDataSubscriber.class),
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList(),
                Collections.emptyList(), shenyuConfig());
        assertEquals(3, registered.size());
        verify(configService, times(3)).getConfigAndSignListener(anyString(), eq(NacosPathConstants.GROUP), eq(TIMEOUT_MS), any());

        service.doRemoveListener(AUTH_LIST_KEY);
        verify(configService).removeListener(AUTH_LIST_KEY, NacosPathConstants.GROUP, registered.get(AUTH_LIST_KEY));

        // Removing an already removed or absent key is a no-op.
        service.doRemoveListener(AUTH_LIST_KEY);
        service.doRemoveListener("nonexistent.key");

        service.close();
        ArgumentCaptor<String> keyCaptor = ArgumentCaptor.forClass(String.class);
        ArgumentCaptor<Listener> listenerCaptor = ArgumentCaptor.forClass(Listener.class);
        verify(configService, times(3)).removeListener(keyCaptor.capture(), eq(NacosPathConstants.GROUP), listenerCaptor.capture());
        assertEquals(3, keyCaptor.getAllValues().size());

        // Closing again does not re-remove already cleared listeners.
        service.close();
        verifyNoMoreInteractions(configService);
    }

    @Test
    public void testNullSubscribersDoNotThrowDuringReceive() throws NacosException {
        ConfigService configService = mock(ConfigService.class);
        Map<String, Listener> listeners = new HashMap<>();
        doAnswer(invocation -> {
            listeners.put(invocation.getArgument(0), invocation.getArgument(3));
            return "[]";
        }).when(configService).getConfigAndSignListener(anyString(), eq(NacosPathConstants.GROUP), eq(TIMEOUT_MS), any());

        Consumer<String> noop = value -> { };
        NacosSyncDataService service = new NacosSyncDataService(configService, null,
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList(),
                Collections.emptyList(), shenyuConfig());

        String result = service.getServiceConfig("custom.key", noop, null);
        assertEquals("[]", result);
        assertDoesNotThrow(() -> listeners.get("custom.key").receiveConfigInfo(""));
        verify(configService, never()).removeListener(anyString(), anyString(), any());
    }

    private Fixture createPopulatedFixture() throws NacosException {
        final ConfigService configService = mock(ConfigService.class);
        Map<String, String> configs = new HashMap<>();
        configs.put(PLUGIN_LIST_KEY, "[\"divide\"]");
        configs.put(PLUGIN_KEY, "{\"name\":\"divide\",\"enabled\":true}");
        configs.put(SELECTOR_LIST_KEY, "[\"sel-1\"]");
        configs.put(SELECTOR_KEY, "{\"id\":\"sel-1\",\"pluginName\":\"divide\",\"name\":\"selector-1\"}");
        configs.put(RULE_LIST_KEY, "[\"rule-1\"]");
        configs.put(RULE_KEY, "{\"id\":\"rule-1\",\"selectorId\":\"sel-1\",\"pluginName\":\"divide\",\"name\":\"rule-one\"}");
        configs.put(PROXY_LIST_KEY, "[\"ps-1\"]");
        configs.put(PROXY_KEY, "{\"id\":\"ps-1\",\"pluginName\":\"divide\",\"name\":\"proxy-1\"}");
        configs.put(DISCOVERY_LIST_KEY, "[\"sel-1\"]");
        configs.put(DISCOVERY_KEY, "{\"pluginName\":\"divide\",\"selectorId\":\"sel-1\",\"selectorName\":\"ds-1\"}");
        configs.put(AUTH_LIST_KEY, "[\"app-1\"]");
        configs.put(AUTH_KEY, "{\"appKey\":\"app-1\",\"appSecret\":\"secret\"}");
        configs.put(META_LIST_KEY, "[\"meta-1\"]");
        configs.put(META_KEY, "{\"id\":\"meta-1\",\"path\":\"/test\"}");

        Map<String, Listener> listeners = new HashMap<>();
        doAnswer(invocation -> {
            String key = invocation.getArgument(0);
            Listener listener = invocation.getArgument(3);
            listeners.put(key, listener);
            return configs.get(key);
        }).when(configService).getConfigAndSignListener(anyString(), eq(NacosPathConstants.GROUP), anyLong(), any(Listener.class));

        PluginDataSubscriber pluginDataSubscriber = mock(PluginDataSubscriber.class);
        MetaDataSubscriber metaDataSubscriber = mock(MetaDataSubscriber.class);
        AuthDataSubscriber authDataSubscriber = mock(AuthDataSubscriber.class);
        ProxySelectorDataSubscriber proxySelectorDataSubscriber = mock(ProxySelectorDataSubscriber.class);
        DiscoveryUpstreamDataSubscriber discoveryUpstreamDataSubscriber = mock(DiscoveryUpstreamDataSubscriber.class);

        NacosSyncDataService service = new NacosSyncDataService(
                configService,
                pluginDataSubscriber,
                Collections.singletonList(metaDataSubscriber),
                Collections.singletonList(authDataSubscriber),
                Collections.singletonList(proxySelectorDataSubscriber),
                Collections.singletonList(discoveryUpstreamDataSubscriber),
                shenyuConfig());

        return new Fixture(service, configService, listeners, pluginDataSubscriber, metaDataSubscriber,
                authDataSubscriber, proxySelectorDataSubscriber, discoveryUpstreamDataSubscriber);
    }

    private ShenyuConfig shenyuConfig() {
        ShenyuConfig config = new ShenyuConfig();
        config.setNamespace(NAMESPACE);
        return config;
    }

    private static final class Fixture {

        private final NacosSyncDataService service;

        private final ConfigService configService;

        private final Map<String, Listener> listeners;

        private final PluginDataSubscriber pluginDataSubscriber;

        private final MetaDataSubscriber metaDataSubscriber;

        private final AuthDataSubscriber authDataSubscriber;

        private final ProxySelectorDataSubscriber proxySelectorDataSubscriber;

        private final DiscoveryUpstreamDataSubscriber discoveryUpstreamDataSubscriber;

        private Fixture(final NacosSyncDataService service,
                        final ConfigService configService,
                        final Map<String, Listener> listeners,
                        final PluginDataSubscriber pluginDataSubscriber,
                        final MetaDataSubscriber metaDataSubscriber,
                        final AuthDataSubscriber authDataSubscriber,
                        final ProxySelectorDataSubscriber proxySelectorDataSubscriber,
                        final DiscoveryUpstreamDataSubscriber discoveryUpstreamDataSubscriber) {
            this.service = service;
            this.configService = configService;
            this.listeners = listeners;
            this.pluginDataSubscriber = pluginDataSubscriber;
            this.metaDataSubscriber = metaDataSubscriber;
            this.authDataSubscriber = authDataSubscriber;
            this.proxySelectorDataSubscriber = proxySelectorDataSubscriber;
            this.discoveryUpstreamDataSubscriber = discoveryUpstreamDataSubscriber;
        }
    }
}

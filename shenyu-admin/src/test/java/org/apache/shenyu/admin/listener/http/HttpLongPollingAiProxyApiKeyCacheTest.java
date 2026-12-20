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

package org.apache.shenyu.admin.listener.http;

import jakarta.servlet.AsyncContext;
import jakarta.servlet.http.HttpServletRequest;
import org.apache.shenyu.admin.config.properties.HttpSyncProperties;
import org.apache.shenyu.admin.listener.ConfigDataCache;
import org.apache.shenyu.admin.service.AiProxyApiKeyService;
import org.apache.shenyu.admin.service.NamespacePluginService;
import org.apache.shenyu.common.constant.InstanceTypeConstants;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.ProxyApiKeyData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.mock.web.MockHttpServletResponse;
import org.springframework.test.util.ReflectionTestUtils;

import java.time.Duration;
import java.util.Collections;
import java.util.Objects;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.timeout;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test cases for AI proxy API key cache refresh in {@link HttpLongPollingDataChangedListener}.
 */
public final class HttpLongPollingAiProxyApiKeyCacheTest {

    private static final String NAMESPACE = "ai-proxy-key-cache-namespace";

    private static final Duration REBUILD_WINDOW = Duration.ofMillis(10);

    private TestListener listener;

    private AiProxyApiKeyService aiProxyApiKeyService;

    private NamespacePluginService namespacePluginService;

    private ProxyApiKeyData oldKey;

    private ProxyApiKeyData newKey;

    @BeforeEach
    public void setUp() {
        aiProxyApiKeyService = mock(AiProxyApiKeyService.class);
        namespacePluginService = mock(NamespacePluginService.class);

        oldKey = ProxyApiKeyData.builder().id("key-1").selectorId("selector-1").namespaceId(NAMESPACE)
                .proxyApiKey("old-proxy-key").realApiKey("old-real-key").enabled(true).build();
        newKey = ProxyApiKeyData.builder().id("key-1").selectorId("selector-1").namespaceId(NAMESPACE)
                .proxyApiKey("new-proxy-key").realApiKey("new-real-key").enabled(true).build();

        when(aiProxyApiKeyService.listAllByNamespaceId(NAMESPACE))
                .thenReturn(Collections.singletonList(oldKey))
                .thenReturn(Collections.singletonList(newKey));
        when(namespacePluginService.listAll(NAMESPACE)).thenReturn(Collections.emptyList());
        listener = createListener(new HttpSyncProperties());
        listener.refreshAiProxyApiKeyCache(NAMESPACE);
        for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
            if (group == ConfigGroupEnum.AI_PROXY_API_KEY) {
                continue;
            }
            TestListener.seedCache(NAMESPACE, group);
        }
    }

    @AfterEach
    public void tearDown() {
        if (Objects.nonNull(listener)) {
            listener.destroy();
        }
        for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
            TestListener.removeCache(NAMESPACE, group);
        }
    }

    @Test
    public void aiProxyApiKeyChangedShouldRefreshHttpLongPollingCache() throws Exception {
        MockHttpServletResponse response = new MockHttpServletResponse();
        AsyncContext client = registerLongPollClient(response);
        ProxyApiKeyData before = cachedKey();

        listener.onAiProxyApiKeyChanged(Collections.singletonList(newKey), DataEventTypeEnum.UPDATE);

        ProxyApiKeyData after = cachedKey();
        assertEquals("new-proxy-key", after.getProxyApiKey(),
                "HTTP long-polling cache was not refreshed by AI_PROXY_API_KEY event: before="
                        + before.getProxyApiKey() + ", after=" + after.getProxyApiKey());
        assertNotified(client, response, "AI_PROXY_API_KEY");
    }

    @Test
    public void aiProxyPluginChangedShouldAlsoRefreshApiKeyCache() throws Exception {
        MockHttpServletResponse response = new MockHttpServletResponse();
        AsyncContext client = registerLongPollClient(response);
        PluginData aiProxyPlugin = aiProxyPlugin();

        listener.onPluginChanged(Collections.singletonList(aiProxyPlugin), DataEventTypeEnum.UPDATE);

        ProxyApiKeyData after = cachedKey();
        assertEquals("new-proxy-key", after.getProxyApiKey(),
                "HTTP long-polling afterPluginChanged did not refresh the AI proxy API key cache: cached="
                        + after.getProxyApiKey());
        assertNotified(client, response, "AI_PROXY_API_KEY", "PLUGIN");
    }

    @Test
    public void aiProxyApiKeyChangedShouldRefreshCacheAndNotifyInCoalescedMode() throws Exception {
        recreateListenerWithCoalescing();
        MockHttpServletResponse response = new MockHttpServletResponse();
        AsyncContext client = registerLongPollClient(response);

        listener.onAiProxyApiKeyChanged(Collections.singletonList(newKey), DataEventTypeEnum.UPDATE);

        assertNotified(client, response, "AI_PROXY_API_KEY");
        assertEquals("new-proxy-key", cachedKey().getProxyApiKey());
    }

    @Test
    public void aiProxyPluginChangedShouldRefreshApiKeyCacheInCoalescedMode() throws Exception {
        recreateListenerWithCoalescing();
        MockHttpServletResponse response = new MockHttpServletResponse();
        AsyncContext client = registerLongPollClient(response);

        listener.onPluginChanged(Collections.singletonList(aiProxyPlugin()), DataEventTypeEnum.UPDATE);

        assertNotified(client, response, "AI_PROXY_API_KEY", "PLUGIN");
        verify(client, times(1)).complete();
        assertEquals("new-proxy-key", cachedKey().getProxyApiKey());
        verify(aiProxyApiKeyService, times(2)).listAllByNamespaceId(NAMESPACE);
        verify(namespacePluginService, times(1)).listAll(NAMESPACE);
    }

    @Test
    public void aiProxyPluginFollowingOtherPluginInSameCoalescingWindowShouldNotifyBothGroups() throws Exception {
        recreateListenerWithCoalescing();
        MockHttpServletResponse response = new MockHttpServletResponse();
        AsyncContext client = registerLongPollClient(response);
        PluginData dividePlugin = PluginData.builder().id("p0").name(PluginEnum.DIVIDE.getName())
                .namespaceId(NAMESPACE).enabled(true).build();

        listener.onPluginChanged(Collections.singletonList(dividePlugin), DataEventTypeEnum.UPDATE);
        listener.onPluginChanged(Collections.singletonList(aiProxyPlugin()), DataEventTypeEnum.UPDATE);

        assertNotified(client, response, "AI_PROXY_API_KEY", "PLUGIN");
        verify(client, times(1)).complete();
        assertEquals("new-proxy-key", cachedKey().getProxyApiKey());
    }

    private TestListener createListener(final HttpSyncProperties properties) {
        TestListener created = new TestListener(properties);
        ReflectionTestUtils.setField(created, "aiProxyApiKeyService", aiProxyApiKeyService);
        ReflectionTestUtils.setField(created, "namespacePluginService", namespacePluginService);
        return created;
    }

    private void recreateListenerWithCoalescing() {
        listener.destroy();
        HttpSyncProperties properties = new HttpSyncProperties();
        properties.setCacheRebuildWindow(REBUILD_WINDOW);
        properties.setCacheRebuildThreads(1);
        listener = createListener(properties);
    }

    private PluginData aiProxyPlugin() {
        return PluginData.builder().id("p1").name(PluginEnum.AI_PROXY.getName())
                .namespaceId(NAMESPACE).enabled(true).build();
    }

    private AsyncContext registerLongPollClient(final MockHttpServletResponse response) throws Exception {
        HttpServletRequest request = mock(HttpServletRequest.class);
        when(request.getParameter("namespaceId")).thenReturn(NAMESPACE);
        for (ConfigGroupEnum group : ConfigGroupEnum.values()) {
            ConfigDataCache cache = TestListener.cacheOf(NAMESPACE, group);
            when(request.getParameter(group.name()))
                    .thenReturn(cache.getMd5() + "," + cache.getLastModifyTime());
        }
        when(request.getHeader("X-Real-PORT")).thenReturn("");
        when(request.getHeader(InstanceTypeConstants.BOOTSTRAP_INSTANCE_INFO)).thenReturn("");
        when(request.getRemoteAddr()).thenReturn("127.0.0.1");
        AsyncContext context = mock(AsyncContext.class);
        when(context.getRequest()).thenReturn(request);
        when(context.getResponse()).thenReturn(response);
        when(request.startAsync()).thenReturn(context);
        listener.doLongPolling(request, response);
        ScheduledExecutorService scheduler =
                (ScheduledExecutorService) ReflectionTestUtils.getField(listener, "scheduler");
        scheduler.submit(() -> { }).get(5, TimeUnit.SECONDS);
        return context;
    }

    private void assertNotified(final AsyncContext client, final MockHttpServletResponse response,
                                final String... expectedGroups) throws Exception {
        verify(client, timeout(5000L)).complete();
        String content = response.getContentAsString();
        for (String expectedGroup : expectedGroups) {
            assertTrue(content.contains("\"" + expectedGroup + "\""),
                    "Long-polling client was not notified for " + expectedGroup + ": " + content);
        }
    }

    private ProxyApiKeyData cachedKey() {
        ConfigData<?> config = listener.fetchConfig(ConfigGroupEnum.AI_PROXY_API_KEY, NAMESPACE);
        return (ProxyApiKeyData) config.getData().get(0);
    }

    private static final class TestListener extends HttpLongPollingDataChangedListener {

        private TestListener(final HttpSyncProperties properties) {
            super(properties);
        }

        private void refreshAiProxyApiKeyCache(final String namespaceId) {
            updateAiProxyApiKeyCache(namespaceId);
        }

        private static ConfigDataCache cacheOf(final String namespaceId, final ConfigGroupEnum group) {
            return CACHE.get(buildCacheKey(namespaceId, group.name()));
        }

        private static void seedCache(final String namespaceId, final ConfigGroupEnum group) {
            String cacheKey = buildCacheKey(namespaceId, group.name());
            CACHE.put(cacheKey, new ConfigDataCache(cacheKey, "[]", "seed-" + group.name(),
                    System.currentTimeMillis(), namespaceId));
        }

        private static void removeCache(final String namespaceId, final ConfigGroupEnum group) {
            CACHE.remove(buildCacheKey(namespaceId, group.name()));
        }
    }
}

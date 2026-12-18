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

package org.apache.shenyu.admin.listener;

import org.apache.shenyu.admin.config.properties.HttpSyncProperties;
import org.apache.shenyu.admin.listener.http.HttpLongPollingDataChangedListener;
import org.apache.shenyu.admin.service.AiProxyApiKeyService;
import org.apache.shenyu.admin.service.NamespacePluginService;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.ProxyApiKeyData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.Collections;
import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Reproduction probe for S03: HTTP long polling never refreshes its AI_PROXY_API_KEY snapshot.
 */
public final class S03AiProxyKeyCacheReproTest {

    private static final String NAMESPACE = "s03-repro-namespace";

    private HttpLongPollingDataChangedListener listener;

    private AiProxyApiKeyService aiProxyApiKeyService;

    private NamespacePluginService namespacePluginService;

    private ProxyApiKeyData oldKey;

    private ProxyApiKeyData newKey;

    @BeforeEach
    public void setUp() {
        listener = new HttpLongPollingDataChangedListener(new HttpSyncProperties());
        aiProxyApiKeyService = mock(AiProxyApiKeyService.class);
        namespacePluginService = mock(NamespacePluginService.class);
        ReflectionTestUtils.setField(listener, "aiProxyApiKeyService", aiProxyApiKeyService);
        ReflectionTestUtils.setField(listener, "namespacePluginService", namespacePluginService);

        oldKey = ProxyApiKeyData.builder().id("key-1").selectorId("selector-1").namespaceId(NAMESPACE)
                .proxyApiKey("old-proxy-key").realApiKey("old-real-key").enabled(true).build();
        newKey = ProxyApiKeyData.builder().id("key-1").selectorId("selector-1").namespaceId(NAMESPACE)
                .proxyApiKey("new-proxy-key").realApiKey("new-real-key").enabled(true).build();

        when(aiProxyApiKeyService.listAllByNamespaceId(NAMESPACE))
                .thenReturn(Collections.singletonList(oldKey))
                .thenReturn(Collections.singletonList(newKey));
        when(namespacePluginService.listAll(NAMESPACE)).thenReturn(Collections.emptyList());
        listener.updateAiProxyApiKeyCache(NAMESPACE);
    }

    @AfterEach
    public void tearDown() {
        if (Objects.nonNull(listener)) {
            listener.destroy();
        }
        AbstractDataChangedListener.CACHE.remove(HttpLongPollingDataChangedListener.buildCacheKey(
                NAMESPACE, ConfigGroupEnum.AI_PROXY_API_KEY.name()));
        AbstractDataChangedListener.CACHE.remove(HttpLongPollingDataChangedListener.buildCacheKey(
                NAMESPACE, ConfigGroupEnum.PLUGIN.name()));
    }

    @Test
    public void aiProxyApiKeyChangedShouldRefreshHttpLongPollingCache() {
        ProxyApiKeyData before = cachedKey();

        listener.onAiProxyApiKeyChanged(Collections.singletonList(newKey), DataEventTypeEnum.UPDATE);

        ProxyApiKeyData after = cachedKey();
        assertEquals("new-proxy-key", after.getProxyApiKey(),
                "HTTP long-polling cache was not refreshed by AI_PROXY_API_KEY event: before="
                        + before.getProxyApiKey() + ", after=" + after.getProxyApiKey());
    }

    @Test
    public void aiProxyPluginChangedShouldAlsoRefreshApiKeyCache() {
        PluginData aiProxyPlugin = PluginData.builder().id("p1").name(PluginEnum.AI_PROXY.getName())
                .namespaceId(NAMESPACE).enabled(true).build();

        listener.onPluginChanged(Collections.singletonList(aiProxyPlugin), DataEventTypeEnum.UPDATE);

        ProxyApiKeyData after = cachedKey();
        assertEquals("new-proxy-key", after.getProxyApiKey(),
                "HTTP long-polling afterPluginChanged did not refresh the AI proxy API key cache: cached="
                        + after.getProxyApiKey());
    }

    private ProxyApiKeyData cachedKey() {
        ConfigData<?> config = listener.fetchConfig(ConfigGroupEnum.AI_PROXY_API_KEY, NAMESPACE);
        return (ProxyApiKeyData) config.getData().get(0);
    }
}

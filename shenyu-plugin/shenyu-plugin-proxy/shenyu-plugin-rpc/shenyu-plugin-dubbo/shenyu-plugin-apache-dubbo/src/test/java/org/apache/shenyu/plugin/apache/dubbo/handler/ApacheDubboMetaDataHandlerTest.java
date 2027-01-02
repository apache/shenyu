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

package org.apache.shenyu.plugin.apache.dubbo.handler;

import com.google.common.cache.LoadingCache;
import org.apache.dubbo.config.ReferenceConfig;
import org.apache.dubbo.rpc.service.GenericService;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.plugin.apache.dubbo.cache.ApacheDubboConfigCache;
import org.apache.shenyu.plugin.base.cache.CommonMetaDataSubscriber;
import org.apache.shenyu.plugin.base.cache.MetaDataCache;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.MockedStatic;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;

/**
 * The Test Case For ApacheDubboMetaDataHandler.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class ApacheDubboMetaDataHandlerTest {

    private ApacheDubboMetaDataHandler apacheDubboMetaDataHandler;

    private MetaData metaData;

    @BeforeEach
    public void setUp() {
        apacheDubboMetaDataHandler = new ApacheDubboMetaDataHandler();
        metaData = new MetaData();
        metaData.setId("1332017966661636096");
        metaData.setAppName("dubbo");
        metaData.setPath("/dubbo/findAll");
        metaData.setServiceName("org.apache.shenyu.test.dubbo.api.service.DubboTestService");
        metaData.setMethodName("findAll");
        metaData.setRpcType(RpcTypeEnum.DUBBO.getName());
        metaData.setRpcExt("{\"group\":\"Group\",\"version\":\"2.7.5\",\"loadbalance\":\"Balance\",\"url\":\"http://192.168.55.113/dubbo\"}");
        metaData.setParameterTypes("parameterTypes");
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    @SuppressWarnings("unchecked")
    public void testMetadataChangeInvalidatesNamespacedReferences(final boolean update) {
        ApacheDubboConfigCache configCache = new ApacheDubboConfigCache();
        LoadingCache<String, ReferenceConfig<GenericService>> references =
                (LoadingCache<String, ReferenceConfig<GenericService>>) ReflectionTestUtils.getField(configCache, "cache");
        List<String> affectedKeys = List.of(metaData.getPath(), "tenant-a:" + metaData.getPath(), "tenant-b:" + metaData.getPath(),
                "|selector|rule|" + metaData.getId() + "|registry|");
        List<String> unrelatedKeys = List.of(metaData.getPath() + "Extra", "tenant-a:" + metaData.getPath() + "Extra",
                "/other:" + metaData.getPath(), "|selector|rule|other-metadata|registry|");
        List<ReferenceConfig<GenericService>> affected = new ArrayList<>();
        ReferenceConfig<GenericService> unrelated = mock(ReferenceConfig.class);
        for (String key : affectedKeys) {
            ReferenceConfig<GenericService> reference = mock(ReferenceConfig.class);
            references.put(key, reference);
            affected.add(reference);
        }
        unrelatedKeys.forEach(key -> references.put(key, unrelated));
        try (MockedStatic<ApacheDubboConfigCache> singleton = mockStatic(ApacheDubboConfigCache.class)) {
            singleton.when(ApacheDubboConfigCache::getInstance).thenReturn(configCache);
            if (update) {
                // No registry is configured: rebuilding cannot hide stale cache entries or open network connections.
                apacheDubboMetaDataHandler.updateReference(metaData);
            } else {
                apacheDubboMetaDataHandler.remove(metaData);
            }
            for (String key : affectedKeys) {
                assertNull(references.getIfPresent(key), key);
            }
            for (String key : unrelatedKeys) {
                assertSame(unrelated, references.getIfPresent(key), key);
            }
            // Repeated removal must not destroy the same retired reference twice.
            apacheDubboMetaDataHandler.remove(metaData);
            affected.forEach(reference -> verify(reference).destroy());
            verify(unrelated, never()).destroy();
        } finally {
            configCache.invalidateAll();
        }
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    @SuppressWarnings("unchecked")
    public void testPartialDeleteRetiresReferencesEvenAfterGlobalEviction(final boolean byId) {
        ApacheDubboConfigCache cache = new ApacheDubboConfigCache();
        LoadingCache<String, ReferenceConfig<GenericService>> references =
                (LoadingCache<String, ReferenceConfig<GenericService>>) ReflectionTestUtils.getField(cache, "cache");
        CommonMetaDataSubscriber subscriber = new CommonMetaDataSubscriber(List.of(apacheDubboMetaDataHandler));
        MetaDataCache global = MetaDataCache.getInstance();
        MetaData event = byId ? MetaData.builder().id(metaData.getId()).build() : MetaData.builder().path(metaData.getPath()).build();
        String tenantKey = "tenant-a:" + metaData.getPath();
        String upstreamKey = "|selector|rule|" + metaData.getId() + "|registry|";
        ReferenceConfig<GenericService> tenant = mock(ReferenceConfig.class);
        ReferenceConfig<GenericService> upstream = mock(ReferenceConfig.class);
        try (MockedStatic<ApacheDubboConfigCache> singleton = mockStatic(ApacheDubboConfigCache.class)) {
            singleton.when(ApacheDubboConfigCache::getInstance).thenReturn(cache);
            global.cache(metaData);
            subscriber.onSubscribe(metaData);
            references.put(tenantKey, tenant);
            references.put(upstreamKey, upstream);
            global.remove(event);
            subscriber.unSubscribe(event);
            subscriber.unSubscribe(event);
            assertNull(global.obtain(metaData.getPath()));
            assertNull(references.getIfPresent(tenantKey));
            assertNull(references.getIfPresent(upstreamKey));
            verify(tenant).destroy();
            verify(upstream).destroy();
            MetaData replacement = MetaData.builder().id("replacement").path(metaData.getPath()).rpcType(metaData.getRpcType()).build();
            subscriber.onSubscribe(replacement);
            assertNull(references.getIfPresent(tenantKey));
            subscriber.unSubscribe(replacement);
        } finally {
            global.remove(metaData);
            apacheDubboMetaDataHandler.remove(metaData);
            cache.invalidateAll();
        }
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testMetadataUpdateKeepsRebuiltDefaultReference() {
        ApacheDubboConfigCache configCache = spy(new ApacheDubboConfigCache());
        LoadingCache<String, ReferenceConfig<GenericService>> references =
                (LoadingCache<String, ReferenceConfig<GenericService>>) ReflectionTestUtils.getField(configCache, "cache");
        ReferenceConfig<GenericService> original = mock(ReferenceConfig.class);
        ReferenceConfig<GenericService> namespaced = mock(ReferenceConfig.class);
        ReferenceConfig<GenericService> replacement = mock(ReferenceConfig.class);
        references.put(metaData.getPath(), original);
        references.put("tenant-a:" + metaData.getPath(), namespaced);
        doAnswer(invocation -> {
            references.put(metaData.getPath(), replacement);
            return replacement;
        }).when(configCache).build(metaData, "");
        try (MockedStatic<ApacheDubboConfigCache> singleton = mockStatic(ApacheDubboConfigCache.class)) {
            singleton.when(ApacheDubboConfigCache::getInstance).thenReturn(configCache);
            apacheDubboMetaDataHandler.updateReference(metaData);
            assertSame(replacement, references.getIfPresent(metaData.getPath()));
            assertNull(references.getIfPresent("tenant-a:" + metaData.getPath()));
            verify(original).destroy();
            verify(namespaced).destroy();
            verify(replacement, never()).destroy();
        } finally {
            configCache.invalidateAll();
        }
    }

    @Test
    public void testOnSubscribe() {
        apacheDubboMetaDataHandler.handle(metaData);
        MetaData metaData = MetaData.builder()
                .id("1332017966661636096")
                .appName("dubbo")
                .path("/dubbo/findAll")
                .serviceName("org.apache.shenyu.test.dubbo.api.service.DubboTestService")
                .methodName("findById")
                .rpcType(RpcTypeEnum.DUBBO.getName())
                .rpcExt("{\"group\":\"Group\",\"version\":\"2.7.5\",\"loadbalance\":\"Balance\",\"url\":\"http://192.168.55.113/dubbo\"}")
                .parameterTypes("parameterTypes").build();
        ApacheDubboMetaDataHandler apacheDubboMetaDataHandlerMock = mock(ApacheDubboMetaDataHandler.class);
        doNothing().when(apacheDubboMetaDataHandlerMock).handle(metaData);
        apacheDubboMetaDataHandlerMock.handle(metaData);
        apacheDubboMetaDataHandler.remove(metaData);
    }
}

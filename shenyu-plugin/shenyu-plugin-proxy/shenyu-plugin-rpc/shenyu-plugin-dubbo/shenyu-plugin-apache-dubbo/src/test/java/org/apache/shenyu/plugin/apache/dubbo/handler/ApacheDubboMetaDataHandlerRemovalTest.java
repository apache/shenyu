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
import org.apache.shenyu.plugin.dubbo.common.handler.AbstractDubboMetaDataHandler;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;

/**
 * Removal of Dubbo metadata that {@link CommonMetaDataSubscriber} routes to {@link ApacheDubboMetaDataHandler}.
 */
public final class ApacheDubboMetaDataHandlerRemovalTest {

    private static final String FORMER_ID = "1332017966661636096";

    private static final String CURRENT_ID = "1332017966661636097";

    private static final String SHARED_PATH = "/dubbo/removal/findAll";

    private static final String OTHER_PATH = "/dubbo/removal/save";

    @Test
    @SuppressWarnings("unchecked")
    public void testRemovalOfAFormerIdKeepsTheReferenceOfTheRecordUnderTheSharedPath() {
        MetaData former = dubboMetadata(FORMER_ID, SHARED_PATH);
        MetaData current = dubboMetadata(CURRENT_ID, SHARED_PATH);
        ReferenceConfig<GenericService> reference = mock(ReferenceConfig.class);
        ApacheDubboConfigCache configCache = spy(new ApacheDubboConfigCache());
        CommonMetaDataSubscriber subscriber = subscriberWithMockedReferences(configCache, Map.of(SHARED_PATH, reference));
        recordsUnderPaths().remove(SHARED_PATH);
        try (MockedStatic<ApacheDubboConfigCache> singleton = mockStatic(ApacheDubboConfigCache.class)) {
            singleton.when(ApacheDubboConfigCache::getInstance).thenReturn(configCache);
            subscriber.onSubscribe(former);
            subscriber.onSubscribe(current);

            // node sync removes the former record by its id only, while the handler keeps the current record under the path
            subscriber.unSubscribe(MetaData.builder().id(FORMER_ID).build());

            assertSame(reference, referencesOf(configCache).getIfPresent(SHARED_PATH));
            verify(reference, never()).destroy();
            assertSame(current, recordsUnderPaths().get(SHARED_PATH));

            // the current record is still removed with its path
            subscriber.unSubscribe(MetaData.builder().path(SHARED_PATH).build());
            assertNull(referencesOf(configCache).getIfPresent(SHARED_PATH));
            assertNull(recordsUnderPaths().get(SHARED_PATH));
            verify(reference).destroy();
        } finally {
            configCache.invalidateAll();
            recordsUnderPaths().remove(SHARED_PATH);
        }
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testRemovalOfARecordByItsIdRemovesItsReferenceWhileTheRecordOwnsThePath() {
        MetaData former = dubboMetadata(FORMER_ID, SHARED_PATH);
        MetaData current = dubboMetadata(CURRENT_ID, OTHER_PATH);
        ReferenceConfig<GenericService> formerReference = mock(ReferenceConfig.class);
        ReferenceConfig<GenericService> currentReference = mock(ReferenceConfig.class);
        ApacheDubboConfigCache configCache = spy(new ApacheDubboConfigCache());
        CommonMetaDataSubscriber subscriber = subscriberWithMockedReferences(configCache,
                Map.of(SHARED_PATH, formerReference, OTHER_PATH, currentReference));
        recordsUnderPaths().remove(SHARED_PATH);
        recordsUnderPaths().remove(OTHER_PATH);
        try (MockedStatic<ApacheDubboConfigCache> singleton = mockStatic(ApacheDubboConfigCache.class)) {
            singleton.when(ApacheDubboConfigCache::getInstance).thenReturn(configCache);
            subscriber.onSubscribe(former);
            subscriber.onSubscribe(current);

            subscriber.unSubscribe(MetaData.builder().id(FORMER_ID).build());

            assertNull(referencesOf(configCache).getIfPresent(SHARED_PATH));
            verify(formerReference).destroy();
            assertSame(currentReference, referencesOf(configCache).getIfPresent(OTHER_PATH));
            verify(currentReference, never()).destroy();
        } finally {
            configCache.invalidateAll();
            recordsUnderPaths().remove(SHARED_PATH);
            recordsUnderPaths().remove(OTHER_PATH);
        }
    }

    private static MetaData dubboMetadata(final String id, final String path) {
        return MetaData.builder().id(id).appName("dubbo").path(path)
                .serviceName("org.apache.shenyu.test.dubbo.api.service.DubboTestService").methodName("findAll")
                .rpcType(RpcTypeEnum.DUBBO.getName()).parameterTypes("parameterTypes").build();
    }

    @SuppressWarnings("unchecked")
    private static Map<String, MetaData> recordsUnderPaths() {
        return (Map<String, MetaData>) ReflectionTestUtils.getField(AbstractDubboMetaDataHandler.class, "META_DATA");
    }

    @SuppressWarnings("unchecked")
    private static LoadingCache<String, ReferenceConfig<GenericService>> referencesOf(final ApacheDubboConfigCache configCache) {
        return (LoadingCache<String, ReferenceConfig<GenericService>>) ReflectionTestUtils.getField(configCache, "cache");
    }

    // A subscriber over the real handler and the config cache. No registry is configured, so the reference of a record
    // is the mock that the map holds for its path, not one that the cache builds.
    private static CommonMetaDataSubscriber subscriberWithMockedReferences(final ApacheDubboConfigCache configCache,
                                                                            final Map<String, ReferenceConfig<GenericService>> referencesOfRecords) {
        doAnswer(invocation -> {
            MetaData record = invocation.getArgument(0);
            referencesOf(configCache).put(record.getPath(), referencesOfRecords.get(record.getPath()));
            return referencesOfRecords.get(record.getPath());
        }).when(configCache).initRef(any(MetaData.class));
        return new CommonMetaDataSubscriber(List.of(new ApacheDubboMetaDataHandler()));
    }
}

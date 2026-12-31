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

package org.apache.shenyu.sync.data.http.refresh;

import com.google.gson.JsonObject;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.junit.jupiter.api.Test;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

public final class PluginDataRefreshTest {

    private final PluginDataRefresh mockPluginDataRefresh = new PluginDataRefresh(new PluginDataSubscriber() {
        @Override
        public void onSubscribe(final PluginData pluginData) {

        }
    });

    @Test
    public void testConvert() {
        JsonObject jsonObject = new JsonObject();
        JsonObject expectJsonObject = new JsonObject();
        jsonObject.add(ConfigGroupEnum.PLUGIN.name(), expectJsonObject);
        assertThat(mockPluginDataRefresh.convert(jsonObject), is(expectJsonObject));
    }

    @Test
    public void testFromJson() {
        ConfigData<PluginData> pluginDataConfigData = new ConfigData<>();
        PluginData pluginData = new PluginData();
        pluginDataConfigData.setData(Collections.singletonList(pluginData));
        JsonObject jsonObject = GsonUtils.getGson().fromJson(GsonUtils.getGson().toJson(pluginDataConfigData), JsonObject.class);
        assertThat(mockPluginDataRefresh.fromJson(jsonObject), is(pluginDataConfigData));
    }

    @Test
    public void testUpdateCacheIfNeed() {
        final PluginDataRefresh pluginDataRefresh = mockPluginDataRefresh;
        // update cache, then assert equals
        ConfigData<PluginData> expect = new ConfigData<>();
        expect.setLastModifyTime(System.currentTimeMillis());
        pluginDataRefresh.updateCacheIfNeed(expect);
        assertThat(pluginDataRefresh.cacheConfigData(), is(expect));
    }

    @Test
    void scopedPluginBatchesOnlyAdvanceTheirCursorAfterSubscriberSuccess() {
        PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        PluginDataRefresh refresh = new PluginDataRefresh(subscriber, "a");
        JsonObject first = batch(2, List.of(PluginData.builder().id("1").name("divide").build()));
        when(subscriber.trySubscribePlugin(any())).thenThrow(new IllegalStateException("apply failed")).thenReturn(true);
        assertThrows(IllegalStateException.class, () -> refresh.refresh(first));
        assertNull(refresh.cacheConfigData());
        assertTrue(refresh.refresh(first));
        assertFalse(refresh.refresh(first));
        assertTrue(refresh.refresh(batch("empty", 1, List.of())));
        assertFalse(refresh.refresh(batch("empty", 3, List.of())));
        assertThat(refresh.cacheConfigData().getLastModifyTime(), is(1L));
        verify(subscriber, times(2)).trySubscribePlugin(PluginData.builder().id("1").name("divide").namespaceId("a").build());
        verify(subscriber).preparePluginRefresh("a", List.of());
    }

    @Test
    void scopedPluginRefreshAppliesChangedPromptsWhenAdminTimeMovesBackwardsOrStaysEqual() {
        PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final DataRefreshFactory factory = new DataRefreshFactory(subscriber, List.of(), List.of(), List.of(), List.of(), List.of(), "a");
        PluginData first = PluginData.builder().name("aiPrompt").namespaceId("a").build();
        first.setPromptRegistry("{\"generation\":1}");
        PluginData second = PluginData.builder().name("aiPrompt").namespaceId("a").build();
        second.setPromptRegistry("{\"generation\":2}");

        when(subscriber.trySubscribePlugin(any())).thenReturn(true);
        assertTrue(factory.executor(batch("empty", 2, List.of())));
        assertTrue(factory.executor(batch("first", 1, List.of(first))));
        verify(subscriber).preparePluginRefresh("a", List.of(first));
        verify(subscriber).trySubscribePlugin(first);
        assertTrue(factory.executor(batch("second", 1, List.of(second))));
        assertFalse(factory.executor(batch("second", 3, List.of(second))));
        verify(subscriber).preparePluginRefresh("a", List.of(second));
        verify(subscriber).trySubscribePlugin(second);
        assertThat(factory.cacheConfigData(ConfigGroupEnum.PLUGIN).getMd5(), is("second"));
        assertThat(factory.cacheConfigData(ConfigGroupEnum.PLUGIN).getLastModifyTime(), is(1L));
    }

    @Test
    void scopedPluginBatchesRejectForeignOrUnscopedRegistryRowsBeforeApplyingAnyRow() {
        PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        PluginDataRefresh refresh = new PluginDataRefresh(subscriber, "a");
        PluginData legacy = PluginData.builder().id("1").name("divide").build();
        PluginData registry = PluginData.builder().name("aiPrompt").build();
        registry.setPromptRegistry("{}");
        assertThrows(IllegalArgumentException.class, () -> refresh.refresh(batch(1, List.of(legacy, registry))));
        registry.setNamespaceId("b");
        assertThrows(IllegalArgumentException.class, () -> refresh.refresh(batch(1, List.of(legacy, registry))));
        assertNull(refresh.cacheConfigData());
        verifyNoInteractions(subscriber);
        assertTrue(refresh.refresh(batch(1, List.of(legacy))));
        legacy.setNamespaceId("a");
        verify(subscriber).preparePluginRefresh("a", List.of(legacy));
        verify(subscriber).trySubscribePlugin(legacy);
    }

    @Test
    void scopedRetryDoesNotReplayAcceptedRowsOrAdvanceTheTimestamp() {
        PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final DataRefreshFactory factory = new DataRefreshFactory(subscriber, List.of(), List.of(), List.of(), List.of(), List.of(), "a");
        PluginData prompt = PluginData.builder().name("aiPrompt").namespaceId("a").build();
        prompt.setPromptRegistry("{\"generation\":1}");
        PluginData cache = PluginData.builder().name("cache").namespaceId("a").build();
        List<PluginData> rows = List.of(prompt, cache);
        when(subscriber.trySubscribePlugin(prompt)).thenReturn(true);
        when(subscriber.trySubscribePlugin(cache)).thenReturn(false, true);
        assertTrue(factory.executor(batch("same", 2, rows)));
        assertTrue(factory.executor(batch("same", 3, rows)));
        assertFalse(factory.executor(batch("same", 4, rows)));
        assertThat(factory.cacheConfigData(ConfigGroupEnum.PLUGIN).getLastModifyTime(), is(2L));
        verify(subscriber).preparePluginRefresh("a", rows);
        verify(subscriber).trySubscribePlugin(prompt);
        verify(subscriber, times(2)).trySubscribePlugin(cache);
    }

    @Test
    void scopedFactoriesKeepSeparateCursorsAndRejectNamespaceOverrides() {
        PluginDataSubscriber one = mock(PluginDataSubscriber.class);
        PluginDataSubscriber two = mock(PluginDataSubscriber.class);
        final DataRefreshFactory first = new DataRefreshFactory(one, List.of(), List.of(), List.of(), List.of(), List.of(), "a");
        final DataRefreshFactory second = new DataRefreshFactory(two, List.of(), List.of(), List.of(), List.of(), List.of(), "b");
        JsonObject empty = batch("empty", 1, List.of());
        assertThrows(IllegalArgumentException.class, () -> first.executor(empty, "b"));
        verifyNoInteractions(one, two);
        assertTrue(first.executor(empty));
        assertNull(second.cacheConfigData(ConfigGroupEnum.PLUGIN));
        assertTrue(second.executor(empty));
        assertFalse(first.executor(empty));
        verify(one).preparePluginRefresh("a", List.of());
        verify(two).preparePluginRefresh("b", List.of());
    }

    private JsonObject batch(final int cursor, final List<PluginData> rows) {
        return batch("digest-" + cursor, cursor, rows);
    }

    private JsonObject batch(final String digest, final long timestamp, final List<PluginData> rows) {
        JsonObject data = new JsonObject();
        data.add(ConfigGroupEnum.PLUGIN.name(), GsonUtils.getGson().toJsonTree(new ConfigData<>(digest, timestamp, rows)));
        return data;
    }

    @Test
    public void testRefreshCoverage() {
        final PluginDataRefresh pluginDataRefresh = mockPluginDataRefresh;
        PluginData selectorData = new PluginData();
        List<PluginData> selectorDataList = new ArrayList<>();
        pluginDataRefresh.refresh(selectorDataList);
        selectorDataList.add(selectorData);
        pluginDataRefresh.refresh(selectorDataList);
    }
}

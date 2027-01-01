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
import org.apache.shenyu.common.utils.InitialSyncApplication;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Channel;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Delivery;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.Collections;
import java.util.List;
import java.util.concurrent.CompletableFuture;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link DataRefreshFactory}.
 */
public final class DataRefreshFactoryTest {

    private final PluginDataSubscriber pluginDataSubscriber = mock(PluginDataSubscriber.class);

    private final DataRefreshFactory dataRefreshFactory;

    public DataRefreshFactoryTest() {
        dataRefreshFactory = new DataRefreshFactory(pluginDataSubscriber,
                Collections.emptyList(),
                Collections.emptyList(),
                Collections.emptyList(),
                Collections.emptyList(),
                Collections.emptyList());
    }

    @BeforeEach
    public void clearPluginCache() {
        AbstractDataRefresh.GROUP_CACHE.remove(ConfigGroupEnum.PLUGIN);
    }

    @AfterEach
    public void tearDown() {
        AbstractDataRefresh.GROUP_CACHE.remove(ConfigGroupEnum.PLUGIN);
    }

    @Test
    public void executorShouldReturnFalseWhenNoGroupDataIsPresent() {
        assertFalse(dataRefreshFactory.executor(new JsonObject()));
        assertNull(dataRefreshFactory.cacheConfigData(ConfigGroupEnum.PLUGIN));
    }

    @Test
    void onlyAnExplicitPluginArrayReconcilesItsRequestedNamespace() {
        JsonObject groups = new JsonObject();
        assertFalse(dataRefreshFactory.executor(groups, "ns"));
        groups.add("PLUGIN", GsonUtils.getGson().fromJson("{'md5':'missing','lastModifyTime':1}", JsonObject.class));
        assertTrue(dataRefreshFactory.executor(groups, "ns"));
        verify(pluginDataSubscriber).preparePluginRefresh("ns", null);
        verify(pluginDataSubscriber, never()).preparePluginRefresh("ns", Collections.emptyList());
        groups.add("PLUGIN", GsonUtils.getGson().fromJson("{'md5':'empty','lastModifyTime':2,'data':[]}", JsonObject.class));
        assertTrue(dataRefreshFactory.executor(groups, "ns"));
        assertFalse(dataRefreshFactory.executor(groups, "ns"));
        verify(pluginDataSubscriber).preparePluginRefresh("ns", Collections.emptyList());
    }

    @Test
    void redeliveryOfTheSameHttpSnapshotRetriesOnlyRejectedResources() {
        PluginData cache = PluginData.builder().name("cache").namespaceId("ns").build();
        PluginData legacy = PluginData.builder().name("divide").namespaceId("ns").build();
        JsonObject groups = new JsonObject();
        groups.add("PLUGIN", GsonUtils.getGson().toJsonTree(new ConfigData<>("same", 1L, List.of(cache, legacy))));
        when(pluginDataSubscriber.trySubscribePlugin(cache)).thenReturn(false, true);
        when(pluginDataSubscriber.trySubscribePlugin(legacy)).thenReturn(true);
        assertTrue(dataRefreshFactory.executor(groups, "ns"));
        assertEquals("same", dataRefreshFactory.cacheConfigData(ConfigGroupEnum.PLUGIN).getMd5());
        assertFalse(dataRefreshFactory.executor(new JsonObject(), "ns"));
        assertTrue(dataRefreshFactory.executor(groups, "ns"));
        assertFalse(dataRefreshFactory.executor(groups, "ns"));
        verify(pluginDataSubscriber, times(2)).trySubscribePlugin(cache);
        verify(pluginDataSubscriber).trySubscribePlugin(legacy);
        verify(pluginDataSubscriber).preparePluginRefresh("ns", List.of(cache, legacy));
    }

    @Test
    void pluginRetryObservationFollowsTheSubscriberDecision() {
        Channel channel = mock(Channel.class);
        Delivery first = mock(Delivery.class);
        Delivery rejected = mock(Delivery.class);
        Delivery accepted = mock(Delivery.class);
        Delivery same = mock(Delivery.class);
        when(channel.begin(ConfigGroupEnum.PLUGIN, null, true)).thenReturn(first, rejected, accepted, same);
        PluginData cache = PluginData.builder().name("cache").namespaceId("ns").build();
        PluginData divide = PluginData.builder().name("divide").namespaceId("ns").build();
        JsonObject groups = new JsonObject();
        groups.add("PLUGIN", GsonUtils.getGson().toJsonTree(new ConfigData<>("same", 1L, List.of(cache, divide))));
        when(pluginDataSubscriber.trySubscribePlugin(cache)).thenReturn(false, false, true);
        when(pluginDataSubscriber.trySubscribePlugin(divide)).thenReturn(true);
        assertTrue(dataRefreshFactory.executor(groups, "ns", channel));
        verify(first).signal(Signal.ADVANCED, 0);
        verify(first, never()).signal(Signal.RETRY, 0);
        assertFalse(dataRefreshFactory.executor(new JsonObject(), "ns", channel));
        assertTrue(dataRefreshFactory.executor(groups, "ns", channel));
        verify(rejected).signal(Signal.RETRY_REJECTED, 0);
        assertTrue(dataRefreshFactory.executor(groups, "ns", channel));
        verify(accepted, never()).signal(Signal.RETRY_REJECTED, 0);
        for (Delivery retry : List.of(rejected, accepted)) {
            verify(retry).signal(Signal.RETRY, 0);
            verify(retry).signal(Signal.RETRIED_ROW, 0);
            verify(retry).signal(Signal.UPDATED, 0);
            verify(retry, never()).signal(Signal.ADVANCED, 0);
        }
        assertFalse(dataRefreshFactory.executor(groups, "ns", channel));
        verify(same).signal(Signal.UNCHANGED, 0);
        verify(same, never()).signal(Signal.RETRY, 0);
        verify(pluginDataSubscriber, times(3)).trySubscribePlugin(cache);
        verify(pluginDataSubscriber).trySubscribePlugin(divide);
        verify(pluginDataSubscriber).preparePluginRefresh("ns", List.of(cache, divide));
    }

    @Test
    void throwingPluginRetryKeepsRejectedRowEligibleWithoutMovingCursor() {
        PluginData cache = PluginData.builder().name("cache").namespaceId("ns").build();
        JsonObject groups = new JsonObject();
        groups.add("PLUGIN", GsonUtils.getGson().toJsonTree(new ConfigData<>("same", 1L, List.of(cache))));
        when(pluginDataSubscriber.trySubscribePlugin(cache)).thenReturn(false).thenThrow(new IllegalStateException()).thenReturn(true);
        assertTrue(dataRefreshFactory.executor(groups, "ns"));
        Channel channel = mock(Channel.class);
        Delivery retry = mock(Delivery.class);
        when(channel.begin(ConfigGroupEnum.PLUGIN, null, true)).thenReturn(retry);
        assertThrows(IllegalStateException.class, () -> dataRefreshFactory.executor(groups, "ns", channel));
        verify(retry).signal(Signal.RETRIED_ROW, 0);
        verify(retry).signal(Signal.FAILED, 0);
        verify(retry, never()).signal(Signal.ADVANCED, 0);
        verify(retry, never()).signal(Signal.RETRY_REJECTED, 0);
        assertTrue(dataRefreshFactory.executor(groups, "ns"));
        assertFalse(dataRefreshFactory.executor(groups, "ns"));
        verify(pluginDataSubscriber, times(3)).trySubscribePlugin(cache);
        verify(pluginDataSubscriber).preparePluginRefresh("ns", List.of(cache));
    }

    @Test
    void mixedNamespaceResponseNeverClearsRowsOrAcknowledgesTheDigest() {
        PluginData local = PluginData.builder().name("cache").namespaceId("ns").build();
        PluginData foreign = PluginData.builder().name("other").namespaceId("foreign").build();
        JsonObject groups = new JsonObject();
        groups.add("PLUGIN", GsonUtils.getGson().toJsonTree(new ConfigData<>("wire", 1L, List.of(local, foreign))));
        org.junit.jupiter.api.Assertions.assertThrows(IllegalArgumentException.class, () -> dataRefreshFactory.executor(groups, "ns"));
        org.mockito.Mockito.verifyNoInteractions(pluginDataSubscriber);
        assertNull(dataRefreshFactory.cacheConfigData(ConfigGroupEnum.PLUGIN));

        PluginData legacy = PluginData.builder().name("legacy").build();
        groups.add("PLUGIN", GsonUtils.getGson().toJsonTree(new ConfigData<>("wire", 1L, List.of(local, legacy))));
        assertTrue(dataRefreshFactory.executor(groups, "ns"));
        verify(pluginDataSubscriber).trySubscribePlugin(legacy);
        verify(pluginDataSubscriber).trySubscribePlugin(local);
    }

    @Test
    public void executorShouldRefreshRegisteredGroup() {
        PluginData pluginData = PluginData.builder().name("sign-plugin").enabled(true).build();
        ConfigData<PluginData> config = new ConfigData<>("md5-new", System.currentTimeMillis(),
                Collections.singletonList(pluginData));
        JsonObject groupJson = GsonUtils.getGson().fromJson(GsonUtils.getGson().toJson(config), JsonObject.class);
        JsonObject data = new JsonObject();
        data.add(ConfigGroupEnum.PLUGIN.name(), groupJson);

        assertTrue(dataRefreshFactory.executor(data));

        verify(pluginDataSubscriber).refreshPluginDataAll();
        verify(pluginDataSubscriber).onSubscribe(pluginData);
        assertEquals("md5-new", dataRefreshFactory.cacheConfigData(ConfigGroupEnum.PLUGIN).getMd5());
    }

    @Test
    void sharedRegistryUsesLastRegisteredSubscriberAcrossFactories() {
        PluginDataSubscriber other = mock(PluginDataSubscriber.class);
        new DataRefreshFactory(other, Collections.emptyList(), Collections.emptyList(),
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList());
        JsonObject data = new JsonObject();
        PluginData row = PluginData.builder().name("divide").build();
        data.add("PLUGIN", GsonUtils.getGson().toJsonTree(new ConfigData<>("original", 2L, Collections.singletonList(row))));
        assertTrue(dataRefreshFactory.executor(data));
        verify(other).refreshPluginDataAll();
        verify(other).onSubscribe(row);
        verify(pluginDataSubscriber, never()).refreshPluginDataAll();
        verify(pluginDataSubscriber, never()).onSubscribe(any());
    }

    @Test
    public void executorShouldReturnFalseWhenTheSameConfigIsRepeated() {
        PluginData pluginData = PluginData.builder().name("sign-plugin").build();
        long lastModifyTime = System.currentTimeMillis();
        ConfigData<PluginData> config = new ConfigData<>("md5-same", lastModifyTime,
                Collections.singletonList(pluginData));
        JsonObject groupJson = GsonUtils.getGson().fromJson(GsonUtils.getGson().toJson(config), JsonObject.class);
        JsonObject data = new JsonObject();
        data.add(ConfigGroupEnum.PLUGIN.name(), groupJson);

        assertTrue(dataRefreshFactory.executor(data));
        assertFalse(dataRefreshFactory.executor(data));
        verify(pluginDataSubscriber).refreshPluginDataAll();
        verify(pluginDataSubscriber).onSubscribe(pluginData);
        verify(pluginDataSubscriber, never()).unSubscribe(any());
    }

    @Test
    void malformedGroupFailsInDecodeBeforeCursorMovement() {
        Channel channel = mock(Channel.class);
        Delivery failed = mock(Delivery.class);
        when(channel.begin(ConfigGroupEnum.PLUGIN, null, true)).thenReturn(failed);
        JsonObject data = new JsonObject();
        data.add("PLUGIN", new com.google.gson.JsonArray());
        assertThrows(ClassCastException.class, () -> dataRefreshFactory.executor(data, null, channel));
        verify(failed).signal(Signal.DECODE, 0);
        verify(failed).signal(Signal.FAILED, 0);
        verify(failed, never()).signal(Signal.REFRESH, 0);
        verify(failed, never()).signal(Signal.ADVANCED, 0);
        verify(failed).close();
    }

    @Test
    void independentRefreshersPreserveTheirOwnValidationDecisions() {
        Channel channel = mock(Channel.class);
        Delivery accepted = mock(Delivery.class);
        Delivery older = mock(Delivery.class);
        Delivery unchanged = mock(Delivery.class);
        Delivery rejected = mock(Delivery.class);
        when(channel.begin(ConfigGroupEnum.META_DATA, null, true)).thenReturn(accepted, older, unchanged);
        when(channel.begin(ConfigGroupEnum.SELECTOR, null, true)).thenReturn(rejected);
        JsonObject data = new JsonObject();
        data.add("META_DATA", GsonUtils.getGson().toJsonTree(new ConfigData<>("first", 2L, Collections.emptyList())));
        assertTrue(dataRefreshFactory.executor(data, null, channel));
        verify(accepted).signal(Signal.ADVANCED, 0);
        data.add("META_DATA", GsonUtils.getGson().toJsonTree(new ConfigData<>("second", 1L, Collections.emptyList())));
        assertTrue(dataRefreshFactory.executor(data, null, channel));
        verify(older).signal(Signal.SOURCE_TIME, 1L);
        verify(older).signal(Signal.ADVANCED, 0);
        verify(older).signal(Signal.UPDATED, 0);
        verify(older, never()).signal(Signal.STALE, 0);
        data.add("SELECTOR", GsonUtils.getGson().toJsonTree(new ConfigData<>("invalid", 1L, Collections.singletonList(null))));
        assertFalse(dataRefreshFactory.executor(data, null, channel));
        verify(unchanged).signal(Signal.UNCHANGED, 0);
        verify(unchanged, never()).signal(Signal.ADVANCED, 0);
        verify(unchanged, never()).signal(Signal.STALE, 0);
        verify(rejected).signal(Signal.INVALID_SNAPSHOT, 0);
        verify(rejected, never()).signal(Signal.ADVANCED, 0);
    }

    @Test
    void observationsFollowCursorEvenWhenSubscriberFails() {
        Channel channel = mock(Channel.class);
        Delivery failed = mock(Delivery.class);
        Delivery unchanged = mock(Delivery.class);
        when(channel.begin(ConfigGroupEnum.PLUGIN, null, true)).thenReturn(failed, unchanged);
        PluginData plugin = PluginData.builder().name("sign").build();
        ConfigData<PluginData> config = new ConfigData<>("md5", 1L, Collections.singletonList(plugin));
        JsonObject data = new JsonObject();
        data.add("PLUGIN", GsonUtils.getGson().toJsonTree(config));
        doThrow(new IllegalStateException()).when(pluginDataSubscriber).onSubscribe(any());
        assertThrows(IllegalStateException.class, () -> dataRefreshFactory.executor(data, null, channel));
        verify(failed).signal(Signal.REFRESH, 0);
        verify(failed).signal(Signal.ADVANCED, 0);
        verify(failed).signal(Signal.FAILED, 0);
        verify(failed).close();
        assertFalse(dataRefreshFactory.executor(data, null, channel));
        verify(unchanged).signal(Signal.UNCHANGED, 0);
        verify(unchanged).close();
        verify(channel, never()).begin(ConfigGroupEnum.RULE, null, true);
    }

    @Test
    void ruleSnapshotReportsRecoveryOnlyAfterApplication() {
        Channel channel = mock(Channel.class);
        Delivery pending = mock(Delivery.class);
        Delivery busy = mock(Delivery.class);
        Delivery rejected = mock(Delivery.class);
        Delivery applied = mock(Delivery.class);
        Delivery same = mock(Delivery.class);
        when(channel.begin(ConfigGroupEnum.RULE, null, true)).thenReturn(pending, busy, rejected, applied, same);
        JsonObject data = GsonUtils.getGson().fromJson("{'RULE':{'md5':'first','lastModifyTime':7,'data':[]}}", JsonObject.class);
        CompletableFuture<Void> cleanup = new CompletableFuture<>();
        doAnswer(invocation -> {
            InitialSyncApplication.register(cleanup);
            return null;
        }).doThrow(new IllegalStateException("partial failure")).doNothing().when(pluginDataSubscriber).applyRuleDataSnapshot(any(), any());
        assertFalse(dataRefreshFactory.executor(data, null, channel));
        verify(pending).signal(Signal.SOURCE_TIME, 7);
        verify(pending).signal(Signal.PENDING, 0);
        verify(pending, never()).signal(Signal.ADVANCED, 0);
        assertFalse(dataRefreshFactory.executor(data, null, channel));
        verify(busy).signal(Signal.IN_FLIGHT, 0);
        verify(busy, never()).signal(Signal.UNCHANGED, 0);
        cleanup.completeExceptionally(new IllegalStateException("deferred failure"));
        assertNull(dataRefreshFactory.cacheConfigData(ConfigGroupEnum.RULE));
        assertFalse(dataRefreshFactory.executor(data, null, channel));
        verify(rejected).signal(Signal.APPLICATION_FAILED, 0);
        assertTrue(dataRefreshFactory.executor(data, null, channel));
        verify(applied).signal(Signal.ADVANCED, 0);
        verify(applied).signal(Signal.UPDATED, 0);
        assertFalse(dataRefreshFactory.executor(data, null, channel));
        verify(same).signal(Signal.UNCHANGED, 0);
        verify(pluginDataSubscriber, times(3)).applyRuleDataSnapshot(any(), any());
    }

    @Test
    void selectorSnapshotReportsRecoveryOnlyAfterApplication() {
        Channel channel = mock(Channel.class);
        Delivery pending = mock(Delivery.class);
        Delivery busy = mock(Delivery.class);
        Delivery rejected = mock(Delivery.class);
        Delivery applied = mock(Delivery.class);
        Delivery same = mock(Delivery.class);
        when(channel.begin(ConfigGroupEnum.SELECTOR, null, true)).thenReturn(pending, busy, rejected, applied, same);
        JsonObject data = GsonUtils.getGson().fromJson("{'SELECTOR':{'md5':'first','lastModifyTime':7,'data':[]}}", JsonObject.class);
        CompletableFuture<Void> cleanup = new CompletableFuture<>();
        doAnswer(invocation -> {
            InitialSyncApplication.register(cleanup);
            return null;
        }).doThrow(new IllegalStateException("partial failure")).doNothing().when(pluginDataSubscriber).applySelectorDataSnapshot(any(), any());
        assertFalse(dataRefreshFactory.executor(data, null, channel));
        verify(pending).signal(Signal.SOURCE_TIME, 7);
        verify(pending).signal(Signal.PENDING, 0);
        verify(pending, never()).signal(Signal.ADVANCED, 0);
        assertFalse(dataRefreshFactory.executor(data, null, channel));
        verify(busy).signal(Signal.IN_FLIGHT, 0);
        verify(busy, never()).signal(Signal.UNCHANGED, 0);
        cleanup.completeExceptionally(new IllegalStateException("deferred failure"));
        assertNull(dataRefreshFactory.cacheConfigData(ConfigGroupEnum.SELECTOR));
        assertFalse(dataRefreshFactory.executor(data, null, channel));
        verify(rejected).signal(Signal.APPLICATION_FAILED, 0);
        assertTrue(dataRefreshFactory.executor(data, null, channel));
        verify(applied).signal(Signal.ADVANCED, 0);
        verify(applied).signal(Signal.UPDATED, 0);
        assertFalse(dataRefreshFactory.executor(data, null, channel));
        verify(same).signal(Signal.UNCHANGED, 0);
        verify(pluginDataSubscriber, times(3)).applySelectorDataSnapshot(any(), any());
    }
}

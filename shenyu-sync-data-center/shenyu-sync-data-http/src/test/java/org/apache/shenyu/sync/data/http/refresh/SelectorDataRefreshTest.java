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
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.InitialSyncApplication;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.InOrder;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoMoreInteractions;

public final class SelectorDataRefreshTest {

    private final SelectorDataRefresh mockSelectorDataRefresh = new SelectorDataRefresh(new PluginDataSubscriber() {
        @Override
        public void onSubscribe(final PluginData pluginData) {

        }
    });

    @BeforeEach
    @AfterEach
    void clearSelectorSnapshot() {
        AbstractDataRefresh.GROUP_CACHE.remove(ConfigGroupEnum.SELECTOR);
    }

    @Test
    public void testConvert() {
        JsonObject jsonObject = new JsonObject();
        JsonObject expectJsonObject = new JsonObject();
        jsonObject.add(ConfigGroupEnum.SELECTOR.name(), expectJsonObject);
        assertThat(mockSelectorDataRefresh.convert(jsonObject), is(expectJsonObject));
    }

    @Test
    public void testFromJson() {
        ConfigData<SelectorData> selectorDataConfigData = new ConfigData<>();
        SelectorData selectorData = new SelectorData();
        selectorDataConfigData.setData(Collections.singletonList(selectorData));
        JsonObject jsonObject = GsonUtils.getGson().fromJson(GsonUtils.getGson().toJson(selectorDataConfigData), JsonObject.class);
        assertThat(mockSelectorDataRefresh.fromJson(jsonObject), is(selectorDataConfigData));
    }

    @Test
    public void shouldCarryVersionedModelPolicyInFullSelectorSnapshot() {
        String handle = "{\"modelRouting\":{\"revision\":27,\"targets\":{},\"tenants\":{}}}";
        SelectorData selector = SelectorData.builder().id("ai").namespaceId("production").handle(handle).build();
        ConfigData<SelectorData> snapshot = new ConfigData<>();
        snapshot.setData(List.of(selector));
        JsonObject wire = GsonUtils.getGson().toJsonTree(snapshot).getAsJsonObject();
        SelectorData received = mockSelectorDataRefresh.fromJson(wire).getData().get(0);
        assertThat(received.getNamespaceId(), is("production"));
        assertThat(received.getHandle(), is(handle));
    }

    @Test
    public void testUpdateCacheIfNeed() {
        final SelectorDataRefresh selectorDataRefresh = mockSelectorDataRefresh;
        // update cache, then assert equals
        ConfigData<SelectorData> expect = new ConfigData<>();
        expect.setLastModifyTime(System.currentTimeMillis());
        selectorDataRefresh.updateCacheIfNeed(expect);
        assertThat(selectorDataRefresh.cacheConfigData(), is(expect));
    }

    @Test
    public void testRefreshCoverage() {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class, CALLS_REAL_METHODS);
        final SelectorDataRefresh selectorDataRefresh = new SelectorDataRefresh(subscriber);
        final SelectorData selectorData = selector("orders", Constants.SYS_DEFAULT_NAMESPACE_ID);
        selectorDataRefresh.refresh(List.of());
        selectorDataRefresh.refresh(List.of(selectorData));

        final InOrder order = inOrder(subscriber);
        order.verify(subscriber, times(2)).refreshSelectorDataAll();
        order.verify(subscriber).onSelectorSubscribe(selectorData);
        verify(subscriber, never()).unSelectorSubscribe(any(SelectorData.class));
    }

    @Test
    public void testRefreshWithNullData() {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class, CALLS_REAL_METHODS);
        final SelectorDataRefresh selectorDataRefresh = new SelectorDataRefresh(subscriber);
        // The default snapshot implementation preserves the legacy clear for custom subscribers.
        selectorDataRefresh.refresh((List<SelectorData>) null);
        verify(subscriber).applySelectorDataSnapshot(Constants.SYS_DEFAULT_NAMESPACE_ID, Collections.emptyList());
        verify(subscriber).refreshSelectorDataAll();
        verify(subscriber, never()).unSelectorSubscribe(any(SelectorData.class));
        verify(subscriber, never()).onSelectorSubscribe(any(SelectorData.class));
    }

    @Test
    public void testFullSnapshotsReconcileOnlyTheGatewayNamespace() {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final String namespace = "orders-dev";
        final DataRefreshFactory factory = new DataRefreshFactory(subscriber, List.of(), List.of(), List.of(), List.of(), List.of(), namespace);
        final SelectorData removed = selector("removed", namespace);
        final SelectorData kept = selector("kept", namespace);

        assertTrue(factory.executor(snapshot("first", 1, List.of(removed, kept))));
        assertTrue(factory.executor(snapshot("second", 2, List.of(kept))));
        assertFalse(factory.executor(snapshot("second", 3, List.of(kept))));
        // Different Admin clocks can make changed content look older.
        assertTrue(factory.executor(snapshot("replacement", 1, List.of(removed))));
        assertTrue(factory.executor(snapshot("empty", 4, List.of())));

        final InOrder order = inOrder(subscriber);
        order.verify(subscriber).applySelectorDataSnapshot(namespace, List.of(removed, kept));
        order.verify(subscriber).applySelectorDataSnapshot(namespace, List.of(kept));
        order.verify(subscriber).applySelectorDataSnapshot(namespace, List.of(removed));
        order.verify(subscriber).applySelectorDataSnapshot(namespace, List.of());
        verifyNoMoreInteractions(subscriber);
    }

    @Test
    public void testLegacySelectorInheritsGatewayNamespace() {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final String namespace = "orders-dev";
        final DataRefreshFactory factory = new DataRefreshFactory(subscriber, List.of(), List.of(), List.of(), List.of(), List.of(), namespace);

        assertTrue(factory.executor(snapshot("legacy", 1, List.of(selector("legacy", null)))));

        verify(subscriber).applySelectorDataSnapshot(namespace, List.of(selector("legacy", namespace)));
    }

    @Test
    public void testMixedSnapshotRemovesAbsentSelectorAndAppliesValidRows() {
        final String namespace = "orders-dev";
        final List<SelectorData> active = new ArrayList<>();
        final PluginDataSubscriber subscriber = new PluginDataSubscriber() {
            @Override
            public void refreshSelectorDataNamespace(final String namespaceId) {
                assertThat(namespaceId, is(namespace));
                active.clear();
            }

            @Override
            public void onSelectorSubscribe(final SelectorData data) {
                active.add(data);
            }
        };
        final SelectorDataRefresh refresh = new SelectorDataRefresh(subscriber, namespace);
        final SelectorData removed = selector("removed", namespace);
        final SelectorData kept = selector("kept", namespace);
        assertTrue(refresh.refresh(snapshot("first", 1, List.of(removed, kept))));
        assertThat(active, is(List.of(removed, kept)));

        final SelectorData missingPlugin = SelectorData.builder().id("broken").pluginName(" ").build();
        final JsonObject mixed = snapshot("mixed", 2, Arrays.asList(null, kept, selector(" ", namespace), missingPlugin, selector("added", null)));
        assertTrue(refresh.refresh(mixed));
        assertThat(active, is(List.of(kept, selector("added", namespace))));
        assertThat(refresh.cacheConfigData().getMd5(), is("mixed"));
        assertFalse(refresh.refresh(mixed));
        assertTrue(refresh.refresh(snapshot("replacement", 1, List.of(removed))));
        assertThat(active, is(List.of(removed)));
        assertThat(refresh.cacheConfigData().getMd5(), is("replacement"));
    }

    @Test
    public void testVersionCheckDoesNotChangeLegacyRowNamespace() {
        final SelectorData legacy = selector("legacy", null);
        assertTrue(mockSelectorDataRefresh.updateCacheIfNeed(new ConfigData<>("first", 1, List.of(legacy))));
        assertNull(legacy.getNamespaceId());
    }

    @Test
    public void testInvalidSnapshotDoesNotReplaceCurrentSelectors() {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final SelectorDataRefresh refresh = new SelectorDataRefresh(subscriber);
        final String namespace = Constants.SYS_DEFAULT_NAMESPACE_ID;
        final SelectorData kept = selector("kept", namespace);

        assertTrue(refresh.refresh(snapshot("first", 1, List.of(kept))));
        assertFalse(refresh.refresh(snapshot("mixed", 3, List.of(kept, selector("other", "other-ns")))));
        assertFalse(refresh.refresh(snapshot("missing-id", 3, List.of(selector(null, namespace)))));
        assertFalse(refresh.refresh(snapshot("missing-plugin", 3, List.of(SelectorData.builder().id("incomplete").build()))));
        assertFalse(refresh.refresh(snapshot("null-row", 3, Collections.singletonList(null))));
        assertThat(refresh.cacheConfigData().getMd5(), is("first"));
        assertTrue(refresh.refresh(snapshot("corrected", 2, List.of())));

        verify(subscriber).applySelectorDataSnapshot(namespace, List.of(kept));
        verify(subscriber).applySelectorDataSnapshot(namespace, List.of());
        verifyNoMoreInteractions(subscriber);
    }

    @Test
    public void testRecreationWaitsForPreviousSnapshotCleanup() throws Exception {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final SelectorDataRefresh refresh = new SelectorDataRefresh(subscriber);
        final String namespace = Constants.SYS_DEFAULT_NAMESPACE_ID;
        final CountDownLatch cleaning = new CountDownLatch(1);
        final CountDownLatch release = new CountDownLatch(1);
        final CountDownLatch started = new CountDownLatch(1);
        doAnswer(invocation -> {
            cleaning.countDown();
            assertTrue(release.await(5, TimeUnit.SECONDS));
            return null;
        }).when(subscriber).applySelectorDataSnapshot(namespace, List.of());

        final ExecutorService executor = Executors.newFixedThreadPool(2);
        try {
            final Future<Boolean> empty = executor.submit(() -> refresh.refresh(snapshot("empty", 1, List.of())));
            assertTrue(cleaning.await(5, TimeUnit.SECONDS));
            // The factory calls every refresher, even when a response only contains other groups.
            assertFalse(executor.submit(() -> refresh.refresh(new JsonObject())).get(2, TimeUnit.SECONDS));
            final JsonObject recreated = snapshot("recreated", 2, List.of(selector("orders", namespace)));
            final Future<Boolean> newer = executor.submit(() -> {
                started.countDown();
                return refresh.refresh(recreated);
            });
            assertTrue(started.await(5, TimeUnit.SECONDS));
            assertThrows(TimeoutException.class, () -> newer.get(500, TimeUnit.MILLISECONDS));
            assertNull(refresh.cacheConfigData());
            release.countDown();
            assertTrue(empty.get(5, TimeUnit.SECONDS));
            assertTrue(newer.get(5, TimeUnit.SECONDS));
            assertThat(refresh.cacheConfigData().getMd5(), is("recreated"));
            verify(subscriber).applySelectorDataSnapshot(namespace, List.of(selector("orders", namespace)));
        } finally {
            release.countDown();
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(5, TimeUnit.SECONDS));
        }
    }

    @Test
    public void testInvalidSnapshotDuringRecoveryPreservesRetryState() {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final SelectorDataRefresh refresh = new SelectorDataRefresh(subscriber);
        final String namespace = Constants.SYS_DEFAULT_NAMESPACE_ID;
        final SelectorData v1 = selector("v1", namespace);
        final SelectorData v2 = selector("v2", namespace);
        doAnswer(invocation -> {
            InitialSyncApplication.reportFailure(new IllegalStateException("transient failure"));
            return null;
        }).doNothing().when(subscriber).applySelectorDataSnapshot(namespace, List.of(v2));

        assertTrue(refresh.refresh(snapshot("v1", 1, List.of(v1))));
        assertFalse(refresh.refresh(snapshot("v2", 2, List.of(v2))));
        assertThat(refresh.cacheConfigData().getMd5(), is("v1"));
        assertThat(refresh.recoveryDelaySeconds(), is(5));

        assertFalse(refresh.refresh(snapshot("foreign", 3, List.of(selector("other", "other-ns")))));
        assertThat(refresh.cacheConfigData().getMd5(), is("v1"));
        assertThat(refresh.recoveryDelaySeconds(), is(5));

        assertTrue(refresh.refresh(snapshot("v2", 2, List.of(v2))));
        assertThat(refresh.cacheConfigData().getMd5(), is("v2"));
        assertThat(refresh.recoveryDelaySeconds(), is(0));
    }

    private SelectorData selector(final String id, final String namespace) {
        return SelectorData.builder().id(id).pluginName("divide").continued(true).namespaceId(namespace).build();
    }

    private JsonObject snapshot(final String digest, final long timestamp, final List<SelectorData> data) {
        final JsonObject response = new JsonObject();
        response.add(ConfigGroupEnum.SELECTOR.name(), GsonUtils.getGson().toJsonTree(new ConfigData<>(digest, timestamp, data)));
        return response;
    }
}

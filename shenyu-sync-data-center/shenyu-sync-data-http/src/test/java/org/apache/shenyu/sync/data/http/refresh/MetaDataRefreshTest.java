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
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.junit.jupiter.api.Test;
import org.mockito.InOrder;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;

public final class MetaDataRefreshTest {

    private final MetaDataRefresh mockMetaDataRefresh = this.buildMockMetaDataRefresh();

    @Test
    public void testConvert() {
        JsonObject jsonObject = new JsonObject();
        JsonObject expectJsonObject = new JsonObject();
        jsonObject.add(ConfigGroupEnum.META_DATA.name(), expectJsonObject);
        assertThat(mockMetaDataRefresh.convert(jsonObject), is(expectJsonObject));
    }

    @Test
    public void testFromJson() {
        ConfigData<MetaData> metaDataConfigData = new ConfigData<>();
        MetaData metaData = new MetaData();
        metaDataConfigData.setData(Collections.singletonList(metaData));
        JsonObject jsonObject = GsonUtils.getGson().fromJson(GsonUtils.getGson().toJson(metaDataConfigData), JsonObject.class);
        assertThat(mockMetaDataRefresh.fromJson(jsonObject), is(metaDataConfigData));
    }

    @Test
    public void testUpdateCacheIfNeed() {
        final MetaDataRefresh metaDataRefresh = mockMetaDataRefresh;
        // update cache, then assert equals
        ConfigData<MetaData> expect = new ConfigData<>();
        expect.setLastModifyTime(System.currentTimeMillis());
        metaDataRefresh.updateCacheIfNeed(expect);
        assertThat(metaDataRefresh.cacheConfigData(), is(expect));
    }

    @Test
    public void testListRefreshAllowsPreviousAdminSnapshotToBeReapplied() {
        MetaDataSubscriber subscriber = mock(MetaDataSubscriber.class);
        MetaDataRefresh refresh = new MetaDataRefresh(List.of(subscriber));
        JsonObject original = snapshot("original", 1, List.of(metadata("id", "/original")));
        MetaData replacement = metadata("id", "/replacement");

        assertTrue(refresh.refresh(original));
        refresh.refresh(List.of(replacement));
        assertThat(refresh.cacheConfigData().getData(), is(List.of(replacement)));
        assertTrue(refresh.refresh(original));
        verify(subscriber).unSubscribe(replacement);

        refresh.refresh(List.of());
        assertTrue(refresh.cacheConfigData().getData().isEmpty());
        verify(subscriber).refresh();
    }

    @Test
    public void testNewSnapshotUnsubscribesOnlyDeletedMetadata() {
        MetaDataSubscriber subscriber = mock(MetaDataSubscriber.class);
        MetaDataRefresh refresh = new MetaDataRefresh(List.of(subscriber));
        MetaData deleted = metadata("old-id", "/old");
        MetaData retained = metadata("retained-id", "/retained");

        assertTrue(refresh.refresh(snapshot("first", 1, List.of(deleted, retained))));
        assertTrue(refresh.refresh(snapshot("second", 2, List.of(retained))));

        InOrder calls = inOrder(subscriber);
        calls.verify(subscriber).onSubscribe(deleted);
        calls.verify(subscriber).onSubscribe(retained);
        calls.verify(subscriber).unSubscribe(deleted);
        calls.verify(subscriber).onSubscribe(retained);
        calls.verifyNoMoreInteractions();
        verify(subscriber, never()).refresh();
    }

    @Test
    public void testSameMd5SkipsRefreshEvenWithNewerAdminTimestamp() {
        MetaDataSubscriber subscriber = mock(MetaDataSubscriber.class);
        MetaDataRefresh refresh = new MetaDataRefresh(List.of(subscriber));
        MetaData retained = metadata("retained-id", "/retained");

        assertTrue(refresh.refresh(snapshot("same", 2, List.of(retained))));
        assertFalse(refresh.refresh(snapshot("same", 3, List.of(retained))));
        verify(subscriber).onSubscribe(retained);
    }

    @Test
    public void testNullRowDoesNotInterruptSnapshotReconciliation() {
        MetaDataSubscriber subscriber = mock(MetaDataSubscriber.class);
        MetaDataRefresh refresh = new MetaDataRefresh(List.of(subscriber));
        MetaData deleted = metadata("old-id", "/old");
        MetaData retained = metadata("retained-id", "/retained");

        assertTrue(refresh.refresh(snapshot("first", 1, List.of(deleted, retained))));
        assertTrue(refresh.refresh(snapshot("with-null", 2, Arrays.asList(null, retained))));
        assertTrue(refresh.refresh(snapshot("empty", 3, List.of())));

        InOrder calls = inOrder(subscriber);
        calls.verify(subscriber).onSubscribe(deleted);
        calls.verify(subscriber).onSubscribe(retained);
        calls.verify(subscriber).unSubscribe(deleted);
        calls.verify(subscriber).onSubscribe(retained);
        calls.verify(subscriber).unSubscribe(retained);
        calls.verify(subscriber).refresh();
        calls.verifyNoMoreInteractions();
    }

    @Test
    public void testFailedSubscriberAllowsReplayOfTheSameMetadataSnapshot() {
        MetaDataSubscriber subscriber = mock(MetaDataSubscriber.class);
        MetaDataRefresh refresh = new MetaDataRefresh(List.of(subscriber));
        MetaData retained = metadata("retained-id", "/retained");
        MetaData rejected = metadata("rejected-id", "/rejected");
        assertTrue(refresh.refresh(snapshot("first", 1, List.of(retained))));
        doThrow(new IllegalStateException("temporary subscriber failure")).doNothing().when(subscriber).onSubscribe(rejected);

        JsonObject second = snapshot("second", 2, List.of(retained, rejected));
        assertThrows(IllegalStateException.class, () -> refresh.refresh(second));
        String digestAfterFailure = refresh.cacheConfigData().getMd5();
        assertTrue(refresh.refresh(second), "an identical metadata snapshot must be retried after a subscriber failed");
        assertThat(digestAfterFailure, is("first"));
        assertThat(refresh.cacheConfigData().getMd5(), is("second"));
    }

    @Test
    public void testSupersedingSnapshotRemovesPartiallyAppliedMetadata() {
        MetaDataSubscriber first = mock(MetaDataSubscriber.class);
        MetaDataSubscriber second = mock(MetaDataSubscriber.class);
        MetaDataRefresh refresh = new MetaDataRefresh(List.of(first, second));
        MetaData retained = metadata("retained", "/kept");
        MetaData partial = metadata("partial", "/temporary");
        assertTrue(refresh.refresh(snapshot("original", 1, List.of(retained))));
        doAnswer(invocation -> {
            assertThat(refresh.cacheConfigData().getMd5(), is("original"));
            throw new IllegalStateException("second subscriber failed");
        }).when(second).onSubscribe(partial);

        assertThrows(IllegalStateException.class, () -> refresh.refresh(snapshot("intermediate", 2, List.of(retained, partial))));
        verify(first).onSubscribe(partial);
        assertTrue(refresh.refresh(snapshot("original", 1, List.of(retained))));
        verify(first).unSubscribe(partial);
        verify(second).unSubscribe(partial);
        assertFalse(refresh.refresh(snapshot("original", 3, List.of(retained))));
    }

    @Test
    public void testFailedUnsubscribeIsRetriedBeforeConfirmingAnEmptySnapshot() {
        MetaDataSubscriber subscriber = mock(MetaDataSubscriber.class);
        MetaDataRefresh refresh = new MetaDataRefresh(List.of(subscriber));
        MetaData deleted = metadata("deleted", "/deleted");
        assertTrue(refresh.refresh(snapshot("initial", 1, List.of(deleted))));
        doThrow(new IllegalStateException("temporary removal failure")).doNothing().when(subscriber).unSubscribe(deleted);
        JsonObject empty = snapshot("empty", 2, List.of());

        assertThrows(IllegalStateException.class, () -> refresh.refresh(empty));
        verify(subscriber, never()).refresh();
        assertTrue(refresh.refresh(empty));
        verify(subscriber).refresh();
        assertThat(refresh.cacheConfigData().getMd5(), is("empty"));
        assertFalse(refresh.refresh(empty));
    }

    @Test
    public void testSnapshotWithOnlyNullRowsDoesNotAdvanceVersion() {
        MetaDataSubscriber subscriber = mock(MetaDataSubscriber.class);
        MetaDataRefresh refresh = new MetaDataRefresh(List.of(subscriber));
        MetaData retained = metadata("retained-id", "/retained");

        assertTrue(refresh.refresh(snapshot("first", 1, List.of(retained))));
        boolean updated = refresh.refresh(snapshot("malformed", 3, Collections.singletonList(null)));
        assertThat(refresh.cacheConfigData().getLastModifyTime(), is(1L));
        assertThat(refresh.cacheConfigData().getMd5(), is("first"));
        assertFalse(updated);
        verify(subscriber, never()).unSubscribe(retained);
        verify(subscriber, never()).refresh();

        assertTrue(refresh.refresh(snapshot("empty", 2, List.of())));
        assertThat(refresh.cacheConfigData().getLastModifyTime(), is(2L));
        verify(subscriber).unSubscribe(retained);
        verify(subscriber).refresh();
    }

    @Test
    public void testEmptySnapshotUnsubscribesTheLastMetadataBeforeRefresh() {
        MetaDataSubscriber subscriber = mock(MetaDataSubscriber.class);
        MetaDataRefresh refresh = new MetaDataRefresh(List.of(subscriber));
        MetaData deleted = metadata("old-id", "/old");

        assertTrue(refresh.refresh(snapshot("first", 1, List.of(deleted))));
        assertTrue(refresh.refresh(snapshot("empty", 2, List.of())));
        assertFalse(refresh.refresh(snapshot("empty", 2, List.of())));

        InOrder calls = inOrder(subscriber);
        calls.verify(subscriber).onSubscribe(deleted);
        calls.verify(subscriber).unSubscribe(deleted);
        calls.verify(subscriber).refresh();
        calls.verifyNoMoreInteractions();
    }

    @Test
    public void testPathChangeUnsubscribesPreviousPathBeforeSubscribingUpdatedMetadata() {
        MetaDataSubscriber subscriber = mock(MetaDataSubscriber.class);
        MetaDataRefresh refresh = new MetaDataRefresh(List.of(subscriber));
        MetaData initial = metadata("meta-1", "/v1/order", "dubbo");
        MetaData renamed = metadata("meta-1", "/v2/order", "dubbo");

        assertTrue(refresh.refresh(snapshot("first", 1, List.of(initial))));
        assertTrue(refresh.refresh(snapshot("second", 2, List.of(renamed))));
        assertTrue(refresh.refresh(snapshot("empty", 3, List.of())));

        InOrder calls = inOrder(subscriber);
        calls.verify(subscriber).onSubscribe(initial);
        calls.verify(subscriber).unSubscribe(initial);
        calls.verify(subscriber).onSubscribe(renamed);
        calls.verify(subscriber).unSubscribe(renamed);
        calls.verify(subscriber).refresh();
        calls.verifyNoMoreInteractions();
    }

    @Test
    public void testRpcTypeChangeUnsubscribesPreviousHandlerBeforeSubscribingUpdatedMetadata() {
        MetaDataSubscriber subscriber = mock(MetaDataSubscriber.class);
        MetaDataRefresh refresh = new MetaDataRefresh(List.of(subscriber));
        MetaData dubbo = metadata("meta-1", "/order", "dubbo");
        MetaData grpc = metadata("meta-1", "/order", "grpc");

        assertTrue(refresh.refresh(snapshot("first", 1, List.of(dubbo))));
        assertTrue(refresh.refresh(snapshot("second", 2, List.of(grpc))));

        InOrder calls = inOrder(subscriber);
        calls.verify(subscriber).onSubscribe(dubbo);
        calls.verify(subscriber).unSubscribe(dubbo);
        calls.verify(subscriber).onSubscribe(grpc);
        calls.verifyNoMoreInteractions();
        verify(subscriber, never()).refresh();
    }

    @Test
    public void testInPlaceUpdateWithoutPathOrRpcTypeChangeDoesNotUnsubscribe() {
        MetaDataSubscriber subscriber = mock(MetaDataSubscriber.class);
        MetaDataRefresh refresh = new MetaDataRefresh(List.of(subscriber));
        MetaData enabled = MetaData.builder().id("meta-1").path("/order").rpcType("dubbo").enabled(true).build();
        MetaData disabled = MetaData.builder().id("meta-1").path("/order").rpcType("dubbo").enabled(false).build();

        assertTrue(refresh.refresh(snapshot("first", 1, List.of(enabled))));
        assertTrue(refresh.refresh(snapshot("second", 2, List.of(disabled))));

        InOrder calls = inOrder(subscriber);
        calls.verify(subscriber).onSubscribe(enabled);
        calls.verify(subscriber).onSubscribe(disabled);
        calls.verifyNoMoreInteractions();
        verify(subscriber, never()).unSubscribe(any());
    }

    @Test
    public void testOverlappingPathMovesUnsubscribePreviousRegistrationsBeforeSubscribingReplacements() {
        Map<String, MetaData> cachedByPath = new HashMap<>();
        MetaDataSubscriber pathKeyedSubscriber = new MetaDataSubscriber() {
            @Override
            public void onSubscribe(final MetaData metaData) {
                cachedByPath.put(metaData.getPath(), metaData);
            }

            @Override
            public void unSubscribe(final MetaData metaData) {
                cachedByPath.remove(metaData.getPath());
            }
        };
        MetaDataRefresh refresh = new MetaDataRefresh(List.of(pathKeyedSubscriber));
        MetaData firstA = metadata("id-1", "/a", "dubbo");
        MetaData firstB = metadata("id-2", "/b", "dubbo");
        MetaData movedA = metadata("id-1", "/b", "dubbo");
        MetaData movedB = metadata("id-2", "/c", "dubbo");

        assertTrue(refresh.refresh(snapshot("first", 1, List.of(firstA, firstB))));
        assertTrue(refresh.refresh(snapshot("moved", 2, List.of(movedA, movedB))));

        assertThat(cachedByPath.size(), is(2));
        assertFalse(cachedByPath.containsKey("/a"));
        assertThat(cachedByPath.get("/b"), is(movedA));
        assertThat(cachedByPath.get("/c"), is(movedB));
    }

    @Test
    public void testFailedUnsubscribeOnPathChangeIsRetriedBeforeConfirmingSnapshot() {
        MetaDataSubscriber subscriber = mock(MetaDataSubscriber.class);
        MetaDataRefresh refresh = new MetaDataRefresh(List.of(subscriber));
        MetaData initial = metadata("meta-1", "/v1/order", "dubbo");
        MetaData renamed = metadata("meta-1", "/v2/order", "dubbo");

        assertTrue(refresh.refresh(snapshot("first", 1, List.of(initial))));
        doThrow(new IllegalStateException("temporary unsubscribe failure")).doNothing().when(subscriber).unSubscribe(initial);
        JsonObject second = snapshot("second", 2, List.of(renamed));

        assertThrows(IllegalStateException.class, () -> refresh.refresh(second));
        assertThat(refresh.cacheConfigData().getMd5(), is("first"));
        verify(subscriber, never()).onSubscribe(renamed);

        assertTrue(refresh.refresh(second));
        assertThat(refresh.cacheConfigData().getMd5(), is("second"));
        verify(subscriber).onSubscribe(renamed);
    }

    @Test
    public void testDifferentMd5AppliesWhenAdminTimestampIsEqualOrOlder() {
        MetaDataSubscriber subscriber = mock(MetaDataSubscriber.class);
        MetaDataRefresh refresh = new MetaDataRefresh(List.of(subscriber));
        MetaData first = metadata("meta-1", "/v1", "dubbo");
        MetaData sameMs = metadata("meta-1", "/v2", "dubbo");

        assertTrue(refresh.refresh(snapshot("md5-1", 200L, List.of(first))));
        assertTrue(refresh.refresh(snapshot("md5-2", 200L, List.of(sameMs))));
        assertThat(refresh.cacheConfigData().getMd5(), is("md5-2"));
        MetaData olderClock = metadata("meta-1", "/v3", "dubbo");
        assertTrue(refresh.refresh(snapshot("md5-3", 100L, List.of(olderClock))));
        assertThat(refresh.cacheConfigData().getMd5(), is("md5-3"));
        assertFalse(refresh.refresh(snapshot("md5-3", 300L, List.of(olderClock))));

        InOrder calls = inOrder(subscriber);
        calls.verify(subscriber).onSubscribe(first);
        calls.verify(subscriber).unSubscribe(first);
        calls.verify(subscriber).onSubscribe(sameMs);
        calls.verify(subscriber).unSubscribe(sameMs);
        calls.verify(subscriber).onSubscribe(olderClock);
        calls.verifyNoMoreInteractions();
    }

    private static MetaData metadata(final String id, final String path) {
        return metadata(id, path, "dubbo");
    }

    private static MetaData metadata(final String id, final String path, final String rpcType) {
        return MetaData.builder().id(id).path(path).rpcType(rpcType).enabled(true).build();
    }

    private static JsonObject snapshot(final String md5, final long revision, final List<MetaData> data) {
        JsonObject json = new JsonObject();
        json.add(ConfigGroupEnum.META_DATA.name(), GsonUtils.getGson().toJsonTree(new ConfigData<>(md5, revision, data)));
        return json;
    }

    private MetaDataRefresh buildMockMetaDataRefresh() {
        List<MetaDataSubscriber> metaDataSubscribers = new ArrayList<>();
        metaDataSubscribers.add(new MetaDataSubscriber() {
            @Override
            public void onSubscribe(final MetaData metaData) {

            }

            @Override
            public void unSubscribe(final MetaData metaData) {

            }
        });
        return new MetaDataRefresh(metaDataSubscribers);
    }
}

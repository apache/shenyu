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
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.InitialSyncApplication;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;

public final class RuleDataRefreshTest {

    private final RuleDataRefresh mockRuleDataRefresh = new RuleDataRefresh(new PluginDataSubscriber() {
        @Override
        public void onSubscribe(final PluginData pluginData) {

        }
    });

    @BeforeEach
    @AfterEach
    void clearRuleSnapshot() {
        AbstractDataRefresh.GROUP_CACHE.remove(ConfigGroupEnum.RULE);
    }

    @Test
    public void testConvert() {
        JsonObject jsonObject = new JsonObject();
        JsonObject expectJsonObject = new JsonObject();
        jsonObject.add(ConfigGroupEnum.RULE.name(), expectJsonObject);
        assertThat(mockRuleDataRefresh.convert(jsonObject), is(expectJsonObject));
    }

    @Test
    public void testFromJson() {
        ConfigData<RuleData> ruleDataConfigData = new ConfigData<>();
        RuleData ruleData = new RuleData();
        ruleDataConfigData.setData(Collections.singletonList(ruleData));
        JsonObject jsonObject = GsonUtils.getGson().fromJson(GsonUtils.getGson().toJson(ruleDataConfigData), JsonObject.class);
        assertThat(mockRuleDataRefresh.fromJson(jsonObject), is(ruleDataConfigData));
    }

    @Test
    public void testUpdateCacheIfNeed() {
        final RuleDataRefresh ruleDataRefresh = mockRuleDataRefresh;
        // update cache, then assert equals
        ConfigData<RuleData> expect = new ConfigData<>();
        expect.setLastModifyTime(System.currentTimeMillis());
        ruleDataRefresh.updateCacheIfNeed(expect);
        assertThat(ruleDataRefresh.cacheConfigData(), is(expect));
    }

    @Test
    public void testRefresh() {
        final RuleDataRefresh ruleDataRefresh = mockRuleDataRefresh;
        RuleData ruleData = new RuleData();
        List<RuleData> ruleDataList = new ArrayList<>();
        ruleDataRefresh.refresh(ruleDataList);
        ruleDataList.add(ruleData);
        ruleDataRefresh.refresh(ruleDataList);
    }

    @Test
    public void testRefreshWithNullData() {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final RuleDataRefresh ruleDataRefresh = new RuleDataRefresh(subscriber);
        ruleDataRefresh.refresh((List<RuleData>) null);
        verify(subscriber).applyRuleDataSnapshot(Constants.SYS_DEFAULT_NAMESPACE_ID, Collections.emptyList());
        verify(subscriber, never()).unRuleSubscribe(any(RuleData.class));
        verify(subscriber, never()).onRuleSubscribe(any(RuleData.class));
    }

    @Test
    public void testFullSnapshotUsesRuleReconciliation() {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final RuleDataRefresh refresh = new RuleDataRefresh(subscriber);
        final String namespace = Constants.SYS_DEFAULT_NAMESPACE_ID;
        final RuleData kept = RuleData.builder().id("kept").selectorId("selector").pluginName("divide").namespaceId(namespace).build();
        final RuleData removed = RuleData.builder().id("removed").selectorId("selector").pluginName("divide").namespaceId(namespace).build();

        assertTrue(refresh.refresh(snapshot("first", 1, List.of(removed, kept))));
        assertTrue(refresh.refresh(snapshot("second", 2, List.of(kept))));
        assertTrue(refresh.refresh(snapshot("empty", 3, Collections.emptyList())));

        verify(subscriber).applyRuleDataSnapshot(namespace, List.of(removed, kept));
        verify(subscriber).applyRuleDataSnapshot(namespace, List.of(kept));
        verify(subscriber).applyRuleDataSnapshot(namespace, Collections.emptyList());
        verify(subscriber, never()).refreshRuleDataAll();
    }

    @Test
    public void testEmptySnapshotUsesGatewayNamespace() {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final String namespace = "orders-dev";
        final DataRefreshFactory factory = new DataRefreshFactory(subscriber, List.of(), List.of(), List.of(), List.of(), List.of(), namespace);

        assertTrue(factory.executor(snapshot("empty", 1, Collections.emptyList())));

        verify(subscriber).applyRuleDataSnapshot(namespace, Collections.emptyList());
    }

    @Test
    public void testRejectedRuleCanRetryIdenticalSnapshot() {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final RuleDataRefresh refresh = new RuleDataRefresh(subscriber);
        final String namespace = Constants.SYS_DEFAULT_NAMESPACE_ID;
        final JsonObject first = snapshot("first", 1, List.of(rule("first")));
        doAnswer(invocation -> {
            InitialSyncApplication.reportFailure(new IllegalStateException("rejected row"));
            return null;
        }).doNothing().when(subscriber).applyRuleDataSnapshot(eq(namespace), anyList());

        assertFalse(refresh.refresh(first));
        assertNull(refresh.cacheConfigData());
        assertTrue(refresh.refresh(first));
        assertThat(refresh.cacheConfigData().getMd5(), is("first"));
        assertFalse(refresh.refresh(first));
        verify(subscriber, times(2)).applyRuleDataSnapshot(eq(namespace), anyList());
    }

    @Test
    public void testFailedReplacementCanRestoreLastSuccessfulDigestAcrossAdminClocks() {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final RuleDataRefresh refresh = new RuleDataRefresh(subscriber);
        final String namespace = Constants.SYS_DEFAULT_NAMESPACE_ID;
        final List<RuleData> original = List.of(rule("original"));
        final List<RuleData> replacement = List.of(rule("replacement"));
        doThrow(new IllegalStateException("partial apply")).when(subscriber).applyRuleDataSnapshot(namespace, replacement);

        assertTrue(refresh.refresh(snapshot("original", 10, original)));
        assertFalse(refresh.refresh(snapshot("replacement", 11, replacement)));
        assertThat(refresh.cacheConfigData().getMd5(), is("original"));
        assertTrue(refresh.refresh(snapshot("original", 9, original)));
        assertThat(refresh.cacheConfigData().getLastModifyTime(), is(9L));
        assertFalse(refresh.refresh(snapshot("original", 12, original)));
        verify(subscriber, times(2)).applyRuleDataSnapshot(namespace, original);
    }

    @Test
    public void testChangedDigestWithEarlierTimestampBecomesTheAppliedSnapshot() {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final RuleDataRefresh refresh = new RuleDataRefresh(subscriber);
        final List<RuleData> changed = List.of(rule("changed"));

        assertTrue(refresh.refresh(snapshot("original", 10, List.of(rule("original")))));
        assertTrue(refresh.refresh(snapshot("changed", 8, changed)));
        assertThat(refresh.cacheConfigData().getMd5(), is("changed"));
        assertThat(refresh.cacheConfigData().getLastModifyTime(), is(8L));
        assertFalse(refresh.refresh(snapshot("changed", 12, changed)));
        verify(subscriber).applyRuleDataSnapshot(Constants.SYS_DEFAULT_NAMESPACE_ID, changed);
    }

    @Test
    public void testRuleApplicationAndCompletionDoNotWaitForThePublicMonitor() throws Exception {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final RuleDataRefresh refresh = new RuleDataRefresh(subscriber);
        final CompletableFuture<Void> pending = new CompletableFuture<>();
        doAnswer(invocation -> {
            InitialSyncApplication.register(pending);
            return null;
        }).when(subscriber).applyRuleDataSnapshot(eq(Constants.SYS_DEFAULT_NAMESPACE_ID), anyList());

        final JsonObject first = snapshot("first", 1, List.of(rule("first")));
        final ExecutorService worker = Executors.newSingleThreadExecutor();
        try {
            synchronized (refresh) {
                assertFalse(worker.submit(() -> refresh.refresh(first)).get(5, TimeUnit.SECONDS));
                assertNull(refresh.cacheConfigData());
                assertTrue(worker.submit(() -> pending.complete(null)).get(5, TimeUnit.SECONDS));
                assertThat(refresh.cacheConfigData().getMd5(), is("first"));
            }
            assertFalse(refresh.refresh(first));
            verify(subscriber).applyRuleDataSnapshot(eq(Constants.SYS_DEFAULT_NAMESPACE_ID), anyList());
        } finally {
            worker.shutdownNow();
            assertTrue(worker.awaitTermination(5, TimeUnit.SECONDS));
        }
    }

    @Test
    public void testDeferredRejectionAndSuccessControlDigestPublication() {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final RuleDataRefresh refresh = new RuleDataRefresh(subscriber);
        final String namespace = Constants.SYS_DEFAULT_NAMESPACE_ID;
        final CompletableFuture<Void> first = new CompletableFuture<>();
        final CompletableFuture<Void> second = new CompletableFuture<>();
        final JsonObject empty = snapshot("empty", 2, List.of());
        doAnswer(invocation -> {
            InitialSyncApplication.register(first);
            return null;
        }).doAnswer(invocation -> {
            InitialSyncApplication.register(second);
            return null;
        }).when(subscriber).applyRuleDataSnapshot(namespace, List.of());

        assertTrue(refresh.refresh(snapshot("original", 1, List.of(rule("original")))));
        assertFalse(refresh.refresh(empty));
        assertFalse(refresh.refresh(empty));
        final JsonObject newer = snapshot("newer", 3, List.of(rule("newer")));
        assertFalse(refresh.refresh(newer));
        assertThat(refresh.cacheConfigData().getMd5(), is("original"));
        assertThat(refresh.recoveryDelaySeconds(), is(5));
        first.completeExceptionally(new IllegalStateException("deferred failure"));
        assertThat(refresh.cacheConfigData().getMd5(), is("original"));
        assertFalse(refresh.refresh(empty));
        verify(subscriber, times(2)).applyRuleDataSnapshot(namespace, List.of());
        assertThat(refresh.recoveryDelaySeconds(), is(10));
        second.complete(null);
        assertThat(refresh.recoveryDelaySeconds(), is(0));
        assertThat(refresh.cacheConfigData().getMd5(), is("empty"));
        assertFalse(refresh.refresh(empty));
        assertTrue(refresh.refresh(newer));
        assertThat(refresh.cacheConfigData().getMd5(), is("newer"));
    }

    private RuleData rule(final String name) {
        return RuleData.builder().id("orders").name(name).selectorId("selector").pluginName("divide").namespaceId(Constants.SYS_DEFAULT_NAMESPACE_ID).build();
    }

    private JsonObject snapshot(final String digest, final long timestamp, final List<RuleData> data) {
        final JsonObject response = new JsonObject();
        response.add(ConfigGroupEnum.RULE.name(), GsonUtils.getGson().toJsonTree(new ConfigData<>(digest, timestamp, data)));
        return response;
    }
}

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
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;

import static org.hamcrest.CoreMatchers.is;
import static org.hamcrest.MatcherAssert.assertThat;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;

public final class RuleDataRefreshTest {

    private final RuleDataRefresh mockRuleDataRefresh = new RuleDataRefresh(new PluginDataSubscriber() {
        @Override
        public void onSubscribe(final PluginData pluginData) {

        }
    });

    @BeforeEach
    @AfterEach
    void clearSnapshots() {
        AbstractDataRefresh.GROUP_CACHE.remove(ConfigGroupEnum.RULE);
        AbstractDataRefresh.GROUP_CACHE.remove(ConfigGroupEnum.SELECTOR);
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
    public void testConcurrentRuleSnapshotsApplyInVersionOrderWithoutBlockingOtherGroups() throws Exception {
        final PluginDataSubscriber subscriber = mock(PluginDataSubscriber.class);
        final String namespace = Constants.SYS_DEFAULT_NAMESPACE_ID;
        final DataRefreshFactory factory = new DataRefreshFactory(subscriber, List.of(), List.of(), List.of(), List.of(), List.of(), namespace);
        final CountDownLatch applying = new CountDownLatch(1);
        final CountDownLatch release = new CountDownLatch(1);
        final CountDownLatch started = new CountDownLatch(1);
        final List<String> applied = new CopyOnWriteArrayList<>();
        doAnswer(invocation -> {
            final List<RuleData> rows = invocation.getArgument(1);
            final String name = rows.get(0).getName();
            if ("older".equals(name)) {
                applying.countDown();
                assertTrue(release.await(10, TimeUnit.SECONDS));
            }
            applied.add(name);
            return null;
        }).when(subscriber).applyRuleDataSnapshot(eq(namespace), anyList());

        final JsonObject older = snapshot("v2", 2, List.of(rule("older")));
        final JsonObject newer = snapshot("v3", 3, List.of(rule("newer")));
        final JsonObject selectors = new JsonObject();
        selectors.add(ConfigGroupEnum.SELECTOR.name(), GsonUtils.getGson().toJsonTree(new ConfigData<>("selectors", 1, List.of())));
        final ExecutorService executor = Executors.newFixedThreadPool(2);
        try {
            final Future<Boolean> first = executor.submit(() -> factory.executor(older));
            assertTrue(applying.await(5, TimeUnit.SECONDS));
            assertTrue(executor.submit(() -> factory.executor(selectors)).get(2, TimeUnit.SECONDS));
            final Future<Boolean> second = executor.submit(() -> {
                started.countDown();
                return factory.executor(newer);
            });
            assertTrue(started.await(5, TimeUnit.SECONDS));
            assertThrows(TimeoutException.class, () -> second.get(500, TimeUnit.MILLISECONDS));
            assertThat(factory.cacheConfigData(ConfigGroupEnum.RULE).getMd5(), is("v2"));
            release.countDown();
            assertTrue(first.get(5, TimeUnit.SECONDS));
            assertTrue(second.get(5, TimeUnit.SECONDS));
            assertThat(factory.cacheConfigData(ConfigGroupEnum.RULE).getMd5(), is("v3"));
            assertFalse(factory.executor(newer));
            assertFalse(factory.executor(older));
            assertThat(applied, is(List.of("older", "newer")));
        } finally {
            release.countDown();
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(5, TimeUnit.SECONDS));
        }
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

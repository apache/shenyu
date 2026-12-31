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
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.parallel.Execution;
import org.junit.jupiter.api.parallel.ExecutionMode;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;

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
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

@Execution(ExecutionMode.SAME_THREAD)
public final class SnapshotOrderingTest {

    private final CountDownLatch applying = new CountDownLatch(1);

    private final CountDownLatch release = new CountDownLatch(1);

    private final List<String> applied = new CopyOnWriteArrayList<>();

    // Isolate each invocation from previous users of the static group cache and clean up for the next test.
    @BeforeEach
    @AfterEach
    void clearSnapshots() {
        AbstractDataRefresh.GROUP_CACHE.remove(ConfigGroupEnum.RULE);
        AbstractDataRefresh.GROUP_CACHE.remove(ConfigGroupEnum.PLUGIN);
        AbstractDataRefresh.GROUP_CACHE.remove(ConfigGroupEnum.SELECTOR);
    }

    @ParameterizedTest
    @EnumSource(value = ConfigGroupEnum.class, names = {"RULE", "PLUGIN", "SELECTOR"})
    void testSerializesCallbacksWithinAGroupWithoutBlockingOtherGroups(final ConfigGroupEnum group) throws Exception {
        final PluginDataSubscriber subscriber = new PluginDataSubscriber() {
            @Override
            public void onSubscribe(final PluginData data) {
                recordApplication(data.getName());
            }

            @Override
            public void onSelectorSubscribe(final SelectorData data) {
                recordApplication(data.getName());
            }

            @Override
            public void onRuleSubscribe(final RuleData data) {
                recordApplication(data.getName());
            }
        };
        final ConfigGroupEnum other = group == ConfigGroupEnum.SELECTOR ? ConfigGroupEnum.RULE : ConfigGroupEnum.SELECTOR;
        final DataRefresh blockedRefresh = refresh(group, subscriber);
        final DataRefresh independentRefresh = refresh(other, subscriber);
        final CountDownLatch started = new CountDownLatch(1);
        final JsonObject older = snapshot(group, "v2", 2, List.of(row(group, "older")));
        final JsonObject newer = snapshot(group, "v3", 3, List.of(row(group, "newer")));
        final JsonObject unrelated = snapshot(other, "unrelated", 1, List.of());
        // Keep a spare worker for the independent group while the first group callback is paused.
        final ExecutorService executor = Executors.newFixedThreadPool(3);
        try {
            final Future<Boolean> first = executor.submit(() -> blockedRefresh.refresh(older));
            assertTrue(applying.await(5, TimeUnit.SECONDS));
            assertTrue(executor.submit(() -> independentRefresh.refresh(unrelated)).get(5, TimeUnit.SECONDS));
            final Future<Boolean> second = executor.submit(() -> {
                started.countDown();
                return blockedRefresh.refresh(newer);
            });
            assertTrue(started.await(5, TimeUnit.SECONDS));
            assertThrows(TimeoutException.class, () -> second.get(500, TimeUnit.MILLISECONDS));
            if (group == ConfigGroupEnum.RULE) {
                assertNull(blockedRefresh.cacheConfigData());
            } else {
                assertThat(blockedRefresh.cacheConfigData().getMd5(), is("v2"));
            }
            release.countDown();
            assertTrue(first.get(5, TimeUnit.SECONDS));
            assertTrue(second.get(5, TimeUnit.SECONDS));
            assertThat(blockedRefresh.cacheConfigData().getMd5(), is("v3"));
            assertFalse(blockedRefresh.refresh(newer));
            assertFalse(blockedRefresh.refresh(snapshot(group, "v3", 1, List.of(row(group, "newer")))));
            assertThat(applied, is(List.of("older", "newer")));
        } finally {
            release.countDown();
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(5, TimeUnit.SECONDS));
        }
    }

    @Test
    void scopedPluginRefreshDoesNotBlockAnUnrelatedGroupOrPublishAnUnappliedDigest() throws Exception {
        final PluginDataSubscriber subscriber = new PluginDataSubscriber() {
            @Override
            public void onSubscribe(final PluginData data) {
                recordApplication(data.getName());
            }
        };
        final DataRefreshFactory factory = new DataRefreshFactory(subscriber, List.of(), List.of(), List.of(), List.of(), List.of(), Constants.SYS_DEFAULT_NAMESPACE_ID);
        final JsonObject plugin = snapshot(ConfigGroupEnum.PLUGIN, "v2", 2, List.of(row(ConfigGroupEnum.PLUGIN, "older")));
        final JsonObject unrelated = snapshot(ConfigGroupEnum.SELECTOR, "selectors", 1, List.of());
        final ExecutorService executor = Executors.newFixedThreadPool(2);
        try {
            final Future<Boolean> first = executor.submit(() -> factory.executor(plugin));
            assertTrue(applying.await(5, TimeUnit.SECONDS));
            assertTrue(executor.submit(() -> factory.executor(unrelated)).get(2, TimeUnit.SECONDS));
            assertNull(factory.cacheConfigData(ConfigGroupEnum.PLUGIN));
            release.countDown();
            assertTrue(first.get(5, TimeUnit.SECONDS));
            assertThat(factory.cacheConfigData(ConfigGroupEnum.PLUGIN).getMd5(), is("v2"));
            assertFalse(factory.executor(plugin));
            assertThat(applied, is(List.of("older")));
        } finally {
            release.countDown();
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(5, TimeUnit.SECONDS));
        }
    }

    private DataRefresh refresh(final ConfigGroupEnum group, final PluginDataSubscriber subscriber) {
        if (group == ConfigGroupEnum.RULE) {
            return new RuleDataRefresh(subscriber);
        }
        if (group == ConfigGroupEnum.SELECTOR) {
            return new SelectorDataRefresh(subscriber);
        }
        return new PluginDataRefresh(subscriber);
    }

    private void recordApplication(final String name) {
        if ("older".equals(name)) {
            applying.countDown();
            try {
                assertTrue(release.await(10, TimeUnit.SECONDS));
            } catch (InterruptedException ex) {
                Thread.currentThread().interrupt();
                throw new AssertionError(ex);
            }
        }
        applied.add(name);
    }

    private Object row(final ConfigGroupEnum group, final String name) {
        if (group == ConfigGroupEnum.PLUGIN) {
            return PluginData.builder().id("orders").name(name).build();
        }
        if (group == ConfigGroupEnum.SELECTOR) {
            return SelectorData.builder().id("selector").name(name).pluginName("divide").namespaceId(Constants.SYS_DEFAULT_NAMESPACE_ID).build();
        }
        return RuleData.builder().id("orders").name(name).selectorId("selector").pluginName("divide").namespaceId(Constants.SYS_DEFAULT_NAMESPACE_ID).build();
    }

    private JsonObject snapshot(final ConfigGroupEnum group, final String digest, final long timestamp, final List<?> data) {
        final JsonObject response = new JsonObject();
        response.add(group.name(), GsonUtils.getGson().toJsonTree(new ConfigData<>(digest, timestamp, data)));
        return response;
    }
}

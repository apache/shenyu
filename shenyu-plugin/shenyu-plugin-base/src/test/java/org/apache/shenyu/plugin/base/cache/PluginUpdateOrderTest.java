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

package org.apache.shenyu.plugin.base.cache;

import org.apache.shenyu.common.config.ShenyuConfig.RuleMatchCache;
import org.apache.shenyu.common.config.ShenyuConfig.SelectorMatchCache;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.PluginHandlerEventEnum;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;

import java.time.Duration;
import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class PluginUpdateOrderTest {

    private static final String PLUGIN = "plugin-update-order";

    private static final String NAMESPACE = "reload";

    @ParameterizedTest
    @EnumSource(Change.class)
    void pendingUpdateCannotReinstateDeletedOrDisabledData(final Change change) throws Exception {
        CountDownLatch prepared = new CountDownLatch(1);
        CountDownLatch resume = new CountDownLatch(1);
        PluginData enabled = PluginData.builder().name(PLUGIN).namespaceId(NAMESPACE).enabled(true).build();
        PluginData disabled = PluginData.builder().name(PLUGIN).namespaceId(NAMESPACE).enabled(false).build();
        PluginDataHandler handler = mock(PluginDataHandler.class);
        when(handler.pluginNamed()).thenReturn(PLUGIN);
        doAnswer(call -> {
            prepared.countDown();
            assertTrue(resume.await(5, TimeUnit.SECONDS));
            return null;
        }).when(handler).handlerPlugin(enabled);
        List<PluginHandlerEventEnum> events = new CopyOnWriteArrayList<>();
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(handler),
                event -> events.add(((PluginHandlerEvent) event).getPluginStateEnums()), new SelectorMatchCache(), new RuleMatchCache());
        BaseDataCache cache = BaseDataCache.getInstance();
        cache.removePluginDataByPluginName(PLUGIN);
        CompletableFuture<Void> first = CompletableFuture.runAsync(() -> {
            if (change == Change.DELETE_DURING_REFRESH) {
                subscriber.onPluginRefresh(List.of(enabled));
            } else {
                subscriber.onSubscribe(enabled);
            }
        });
        try {
            assertTrue(prepared.await(5, TimeUnit.SECONDS));
            CountDownLatch started = new CountDownLatch(1);
            AtomicReference<Thread> caller = new AtomicReference<>();
            CompletableFuture<Void> second = CompletableFuture.runAsync(() -> {
                caller.set(Thread.currentThread());
                started.countDown();
                switch (change) {
                    case DISABLE -> subscriber.onSubscribe(disabled);
                    case DELETE, DELETE_DURING_REFRESH -> subscriber.unSubscribe(enabled);
                    case SNAPSHOT -> subscriber.applyPluginDataSnapshot(NAMESPACE, List.of());
                    default -> throw new AssertionError(change);
                }
            });
            assertTrue(started.await(5, TimeUnit.SECONDS));
            await().atMost(Duration.ofSeconds(3)).until(() -> second.isDone() || caller.get().getState() == Thread.State.WAITING);
            resume.countDown();
            CompletableFuture.allOf(first, second).get(5, TimeUnit.SECONDS);
            if (change == Change.DISABLE) {
                assertSame(disabled, cache.obtainPluginData(PLUGIN));
                assertEquals(List.of(PluginHandlerEventEnum.ENABLED, PluginHandlerEventEnum.DISABLED), events);
            } else {
                assertNull(cache.obtainPluginData(PLUGIN));
                assertEquals(List.of(PluginHandlerEventEnum.ENABLED, PluginHandlerEventEnum.DELETE), events);
                verify(handler).removePlugin(enabled);
            }
            if (change == Change.SNAPSHOT) {
                verify(handler).onPluginSnapshotAbsent(NAMESPACE);
            }
        } finally {
            resume.countDown();
            cache.removePluginDataByPluginName(PLUGIN);
        }
    }

    private enum Change {
        DISABLE, DELETE, SNAPSHOT, DELETE_DURING_REFRESH
    }
}

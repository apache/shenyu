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

package org.apache.shenyu.plugin.sync.data.websocket.handler;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;

import java.util.Collections;
import java.util.LinkedList;
import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CompletionException;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.sync.data.websocket.LegacyPluginDataSubscriber;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.InitialSyncApplication;
import org.apache.shenyu.sync.data.api.AiProxyApiKeyDataSubscriber;
import org.apache.shenyu.sync.data.api.AuthDataSubscriber;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Delivery;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamDataSubscriber;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.apache.shenyu.sync.data.api.ProxySelectorDataSubscriber;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationEventPublisher;
import org.mockito.Mockito;

public final class WebsocketDataHandlerTest {

    private PluginDataSubscriber pluginDataSubscriber;

    private WebsocketDataHandler websocketDataHandler;

    @BeforeEach
    public void setUp() {
        pluginDataSubscriber = mock(PluginDataSubscriber.class);
        List<AuthDataSubscriber> authDataSubscribers = new LinkedList<>();
        List<MetaDataSubscriber> metaDataSubscribers = new LinkedList<>();
        List<ProxySelectorDataSubscriber> proxySelectorDataSubscribers = new LinkedList<>();
        List<DiscoveryUpstreamDataSubscriber> discoveryUpstreamDataSubscribers = new LinkedList<>();
        List<AiProxyApiKeyDataSubscriber> aiProxyApiKeyDataSubscribers = new LinkedList<>();
        websocketDataHandler = new WebsocketDataHandler(
                pluginDataSubscriber,
                metaDataSubscribers,
                authDataSubscribers,
                proxySelectorDataSubscribers,
                discoveryUpstreamDataSubscribers,
                aiProxyApiKeyDataSubscribers);
    }

    @Test
    public void testConstructingAnotherHandlerDoesNotReplaceSubscribers() {
        PluginDataSubscriber otherSubscriber = mock(PluginDataSubscriber.class);
        final WebsocketDataHandler other = new WebsocketDataHandler(otherSubscriber, Collections.emptyList(), Collections.emptyList(),
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList());

        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, getJson(), DataEventTypeEnum.UPDATE.name());
        Mockito.verify(pluginDataSubscriber).onSubscribe(Mockito.any(PluginData.class));
        Mockito.verifyNoInteractions(otherSubscriber);

        other.executor(ConfigGroupEnum.PLUGIN, getJson(), DataEventTypeEnum.UPDATE.name());
        Mockito.verify(otherSubscriber).onSubscribe(Mockito.any(PluginData.class));
        Mockito.verifyNoMoreInteractions(pluginDataSubscriber, otherSubscriber);
    }

    @Test
    public void testRejectedScopedPluginDeliveryAllowsThePreviousPayloadToReplay() {
        final String valid = "[{\"name\":\"aiPrompt\",\"namespaceId\":\"alpha\",\"promptRegistry\":\"release\"}]";
        final String foreign = valid.replace("alpha", "beta");
        final String update = DataEventTypeEnum.UPDATE.name();
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, valid, update, "alpha");
        assertThrows(IllegalArgumentException.class, () -> websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, foreign, update, "alpha"));
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, valid, update, "alpha");
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, valid, update, "alpha");
        verify(pluginDataSubscriber, Mockito.times(2)).onSubscribe(Mockito.any(PluginData.class));
        Mockito.verifyNoMoreInteractions(pluginDataSubscriber);
    }

    @Test
    void registryConnectionRejectsMixedRowsAndAppliesAnEmptyPluginSnapshotOnce() {
        String mixed = """
                [{"name":"aiPrompt","namespaceId":"ns","promptRegistry":"release"},{"name":"cache","namespaceId":"other"}]
                """;
        assertThrows(IllegalArgumentException.class,
                () -> websocketDataHandler.executeScopedPlugin(mixed, DataEventTypeEnum.UPDATE.name(), "ns", Delivery.NONE));
        Mockito.verifyNoInteractions(pluginDataSubscriber);
        Delivery first = mock(Delivery.class);
        Delivery duplicate = mock(Delivery.class);
        websocketDataHandler.executeScopedPlugin("[]", DataEventTypeEnum.MYSELF.name(), "ns", first);
        websocketDataHandler.executeScopedPlugin("[]", DataEventTypeEnum.MYSELF.name(), "ns", duplicate);
        verify(first).application(null, false);
        verify(duplicate).application(null, true);
        verify(pluginDataSubscriber).applyPluginDataSnapshot("ns", List.of());
        Mockito.verifyNoMoreInteractions(pluginDataSubscriber);
    }

    @Test
    public void testSnapshotUsesTheConnectionSubscriber() {
        PluginDataSubscriber otherSubscriber = mock(PluginDataSubscriber.class);
        final WebsocketDataHandler other = new WebsocketDataHandler(otherSubscriber, Collections.emptyList(), Collections.emptyList(),
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList());

        websocketDataHandler.snapshot(ConfigGroupEnum.PLUGIN, "[]", "namespace-a", "namespace-a");
        Mockito.verify(pluginDataSubscriber).applyPluginDataSnapshot("namespace-a", Collections.emptyList());
        Mockito.verifyNoInteractions(otherSubscriber);

        other.snapshot(ConfigGroupEnum.PLUGIN, "[]", "namespace-b", "namespace-b");
        Mockito.verify(otherSubscriber).applyPluginDataSnapshot("namespace-b", Collections.emptyList());
        Mockito.verifyNoMoreInteractions(pluginDataSubscriber, otherSubscriber);
    }

    @Test
    public void testDiscoverySubscriberListsAreConnectionLocal() {
        DiscoveryUpstreamDataSubscriber firstSubscriber = mock(DiscoveryUpstreamDataSubscriber.class);
        DiscoveryUpstreamDataSubscriber secondSubscriber = mock(DiscoveryUpstreamDataSubscriber.class);
        final WebsocketDataHandler first = new WebsocketDataHandler(pluginDataSubscriber, Collections.emptyList(), Collections.emptyList(),
                Collections.emptyList(), Collections.singletonList(firstSubscriber), Collections.emptyList());
        final WebsocketDataHandler second = new WebsocketDataHandler(pluginDataSubscriber, Collections.emptyList(), Collections.emptyList(),
                Collections.emptyList(), Collections.singletonList(secondSubscriber), Collections.emptyList());
        String json = "[{\"selectorId\":\"selector-1\",\"pluginName\":\"divide\",\"namespaceId\":\"namespace-a\",\"upstreamDataList\":[]}]";

        first.executor(ConfigGroupEnum.DISCOVER_UPSTREAM, json, DataEventTypeEnum.UPDATE.name());
        verify(firstSubscriber).onSubscribe(Mockito.any(DiscoverySyncData.class));
        Mockito.verifyNoInteractions(secondSubscriber);

        second.executor(ConfigGroupEnum.DISCOVER_UPSTREAM, json, DataEventTypeEnum.UPDATE.name());
        verify(secondSubscriber).onSubscribe(Mockito.any(DiscoverySyncData.class));
        Mockito.verifyNoMoreInteractions(firstSubscriber, secondSubscriber);
    }

    @Test
    void pluginResourcesOnlyReconcileOnCompleteArraysForTheReceivingConnection() {
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, "[]", DataEventTypeEnum.UPDATE.name(), "ns");
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, "null", DataEventTypeEnum.REFRESH.name(), "ns");
        Mockito.verify(pluginDataSubscriber).preparePluginRefresh("ns", null);
        Mockito.verify(pluginDataSubscriber, Mockito.never()).preparePluginRefresh("ns", Collections.emptyList());
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, "[]", DataEventTypeEnum.REFRESH.name(), "ns");
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, "[]", DataEventTypeEnum.MYSELF.name(), "ns");
        Mockito.verify(pluginDataSubscriber, Mockito.times(2)).preparePluginRefresh("ns", Collections.emptyList());
    }

    @Test
    void mixedPluginFramesDoNotDeliverEvenTheFirstValidRow() {
        String mixed = """
                [{"name":"cache","namespaceId":"ns"},{"name":"cache","namespaceId":"foreign"}]
                """;
        for (DataEventTypeEnum event : List.of(DataEventTypeEnum.MYSELF, DataEventTypeEnum.REFRESH, DataEventTypeEnum.CREATE,
                DataEventTypeEnum.UPDATE, DataEventTypeEnum.DELETE)) {
            org.junit.jupiter.api.Assertions.assertThrows(IllegalArgumentException.class,
                    () -> websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, mixed, event.name(), "ns"));
        }
        Mockito.verifyNoInteractions(pluginDataSubscriber);
        String legacy = """
                [{"name":"legacy"}]
                """;
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, legacy, DataEventTypeEnum.UPDATE.name(), "ns");
        Mockito.verify(pluginDataSubscriber).onSubscribe(PluginData.builder().name("legacy").build());
    }

    @Test
    public void testPluginRefreshExecutor() {
        String json = getJson();
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.REFRESH.name());
        Mockito.verify(pluginDataSubscriber).refreshPluginDataAll();
        List<PluginData> pluginDataList = new PluginDataHandler(pluginDataSubscriber).convert(json);
        Mockito.verify(pluginDataSubscriber).onPluginRefresh(pluginDataList);
    }

    @Test
    public void testPluginMyselfExecutor() {
        String json = getJson();
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.MYSELF.name());
        Mockito.verify(pluginDataSubscriber).refreshPluginDataAll();
        List<PluginData> pluginDataList = new PluginDataHandler(pluginDataSubscriber).convert(json);
        Mockito.verify(pluginDataSubscriber).onPluginRefresh(pluginDataList);
    }

    @Test
    public void testPluginUpdateExecutor() {
        String json = getJson();
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.UPDATE.name());
        List<PluginData> pluginDataList = new PluginDataHandler(pluginDataSubscriber).convert(json);
        pluginDataList.forEach(verify(pluginDataSubscriber)::onSubscribe);
    }

    @Test
    public void testRejectedPluginUpdateIsRetriedUntilApplied() {
        final String name = "plugin-replay";
        final var pluginHandler = mock(org.apache.shenyu.plugin.base.handler.PluginDataHandler.class);
        Mockito.when(pluginHandler.pluginNamed()).thenReturn(name);
        Mockito.doThrow(new IllegalStateException("plugin rejected")).doNothing().when(pluginHandler)
                .handlerPlugin(Mockito.any(PluginData.class));
        final PluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(pluginHandler), mock(ApplicationEventPublisher.class),
                new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        final WebsocketDataHandler handler = new WebsocketDataHandler(subscriber, List.of(), List.of(), List.of(), List.of(), List.of());
        final BaseDataCache cache = BaseDataCache.getInstance();
        final String json = getJson(name);
        cache.cachePluginData(PluginData.builder().name(name).namespaceId("namespace-a").config("previous").enabled(true).build());
        try {
            handler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.UPDATE.name(), "namespace-a");
            assertEquals("previous", cache.obtainPluginData(name).getConfig());

            handler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.UPDATE.name(), "namespace-a");
            assertEquals("config_test", cache.obtainPluginData(name).getConfig());

            handler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.UPDATE.name(), "namespace-a");
            verify(pluginHandler, Mockito.times(2)).handlerPlugin(Mockito.any(PluginData.class));
        } finally {
            cache.removePluginDataByPluginName(name);
        }
    }

    @Test
    public void testPluginUpdateFailsFastDuringInitialSyncAndRetriesOnRedelivery() {
        final IllegalStateException rejection = new IllegalStateException("plugin update rejected");
        Mockito.doAnswer(invocation -> {
            InitialSyncApplication.register(CompletableFuture.failedFuture(rejection));
            return null;
        }).doNothing().when(pluginDataSubscriber).onSubscribe(Mockito.any(PluginData.class));
        final String json = getJson();
        final Runnable update = () -> websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.UPDATE.name(), "namespace-a");

        // An already failed completion must throw before run returns a future.
        final CompletionException failure = assertThrows(CompletionException.class, () -> InitialSyncApplication.run(update));
        assertSame(rejection, failure.getCause());

        InitialSyncApplication.run(update).join();
        verify(pluginDataSubscriber, Mockito.times(2)).onSubscribe(Mockito.any(PluginData.class));
    }

    @Test
    public void testPendingPluginUpdateIsRetriedOnlyAfterFailure() {
        final CompletableFuture<Void> pending = new CompletableFuture<>();
        Mockito.doAnswer(invocation -> {
            InitialSyncApplication.register(pending);
            return null;
        }).doNothing().when(pluginDataSubscriber).onSubscribe(Mockito.any(PluginData.class));
        final String json = getJson();

        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.UPDATE.name());
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.UPDATE.name());
        verify(pluginDataSubscriber).onSubscribe(Mockito.any(PluginData.class));

        pending.completeExceptionally(new IllegalStateException("deferred plugin update rejected"));
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.UPDATE.name());
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.UPDATE.name());
        verify(pluginDataSubscriber, Mockito.times(2)).onSubscribe(Mockito.any(PluginData.class));
    }

    @Test
    public void testPluginCreateExecutor() {
        String json = getJson();
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.CREATE.name());
        List<PluginData> pluginDataList = new PluginDataHandler(pluginDataSubscriber).convert(json);
        pluginDataList.forEach(verify(pluginDataSubscriber)::onSubscribe);
    }

    @Test
    public void testDuplicatedEventIsAppliedOnlyOnce() {
        String json = getJson();
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.REFRESH.name());
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.REFRESH.name());
        Mockito.verify(pluginDataSubscriber, Mockito.times(1)).refreshPluginDataAll();
        Mockito.verify(pluginDataSubscriber, Mockito.times(1)).onPluginRefresh(Mockito.anyList());
    }

    @Test
    public void testFailedScopedRefreshIsNotDeduplicated() {
        final var pluginHandler = mock(org.apache.shenyu.plugin.base.handler.PluginDataHandler.class);
        Mockito.when(pluginHandler.pluginNamed()).thenReturn("divide");
        final CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(Collections.singletonList(pluginHandler),
                mock(ApplicationEventPublisher.class), new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        final WebsocketDataHandler handler = new WebsocketDataHandler(subscriber, Collections.emptyList(), Collections.emptyList(),
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList());
        final SelectorData selector = SelectorData.builder().id("failed-selector").pluginName("divide")
                .namespaceId("namespace-a").sort(1).build();
        final String json = GsonUtils.getInstance().toJson(Collections.singletonList(selector));
        Mockito.doThrow(new IllegalStateException("handler failed")).when(pluginHandler).handlerSelector(Mockito.any(SelectorData.class));
        final BaseDataCache cache = BaseDataCache.getInstance();
        try {
            org.junit.jupiter.api.Assertions.assertThrows(IllegalStateException.class,
                    () -> handler.executor(ConfigGroupEnum.SELECTOR, json, DataEventTypeEnum.REFRESH.name()));
            org.junit.jupiter.api.Assertions.assertThrows(IllegalStateException.class,
                    () -> handler.executor(ConfigGroupEnum.SELECTOR, json, DataEventTypeEnum.REFRESH.name()));
            Mockito.verify(pluginHandler, Mockito.times(2)).handlerSelector(Mockito.any(SelectorData.class));
        } finally {
            cache.cleanSelectorData();
        }
    }

    @Test
    public void testChangedPayloadIsAppliedAgain() {
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, getJson("plugin_test"), DataEventTypeEnum.REFRESH.name());
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, getJson("plugin_test_2"), DataEventTypeEnum.REFRESH.name());
        Mockito.verify(pluginDataSubscriber, Mockito.times(2)).refreshPluginDataAll();
    }

    @Test
    public void testRejectedRuleUpdateRetriedWithoutSkippingOtherRows() {
        final var pluginHandler = mock(org.apache.shenyu.plugin.base.handler.PluginDataHandler.class);
        Mockito.when(pluginHandler.pluginNamed()).thenReturn("divide");
        Mockito.doThrow(new IllegalStateException("rule rejected")).doNothing().when(pluginHandler)
                .handlerRule(Mockito.argThat(rule -> "rejected-rule".equals(rule.getId())));
        PluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(pluginHandler), mock(ApplicationEventPublisher.class),
                new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        WebsocketDataHandler handler = new WebsocketDataHandler(subscriber, List.of(), List.of(), List.of(), List.of(), List.of());
        RuleData rejected = ruleUpdate("rejected-rule");
        RuleData accepted = ruleUpdate("accepted-rule");
        final String json = GsonUtils.getInstance().toJson(List.of(rejected, accepted));
        try {
            handler.executor(ConfigGroupEnum.RULE, json, DataEventTypeEnum.UPDATE.name());
            verify(pluginHandler).handlerRule(accepted);

            handler.executor(ConfigGroupEnum.RULE, json, DataEventTypeEnum.UPDATE.name());
            handler.executor(ConfigGroupEnum.RULE, json, DataEventTypeEnum.UPDATE.name());
            verify(pluginHandler, Mockito.times(2)).handlerRule(rejected);
            verify(pluginHandler, Mockito.times(2)).handlerRule(accepted);
        } finally {
            BaseDataCache.getInstance().removeRuleData(rejected);
            BaseDataCache.getInstance().removeRuleData(accepted);
        }
    }

    @Test
    public void testRejectedSelectorUpdateIsRetriedAndDeduplicatedAfterSuccess() {
        final var pluginHandler = mock(org.apache.shenyu.plugin.base.handler.PluginDataHandler.class);
        Mockito.when(pluginHandler.pluginNamed()).thenReturn("divide");
        SelectorData selector = SelectorData.builder().id("replayed-selector").pluginName("divide")
                .namespaceId("namespace-a").sort(1).build();
        Mockito.doThrow(new IllegalStateException("selector rejected")).doNothing().when(pluginHandler)
                .handlerSelector(Mockito.argThat(data -> "replayed-selector".equals(data.getId())));
        PluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(pluginHandler), mock(ApplicationEventPublisher.class),
                new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        WebsocketDataHandler handler = new WebsocketDataHandler(subscriber, List.of(), List.of(), List.of(), List.of(), List.of());
        final String json = GsonUtils.getInstance().toJson(List.of(selector));
        try {
            handler.executor(ConfigGroupEnum.SELECTOR, json, DataEventTypeEnum.UPDATE.name());

            org.junit.jupiter.api.Assertions.assertEquals("replayed-selector", BaseDataCache.getInstance().obtainSelectorData("divide").get(0).getId(),
                    "the base cache is written before the plugin callback rejects the update");
            Mockito.verify(pluginHandler).handlerSelector(Mockito.any(SelectorData.class));

            handler.executor(ConfigGroupEnum.SELECTOR, json, DataEventTypeEnum.UPDATE.name());
            handler.executor(ConfigGroupEnum.SELECTOR, json, DataEventTypeEnum.UPDATE.name());

            Mockito.verify(pluginHandler, Mockito.times(2)).handlerSelector(Mockito.any(SelectorData.class));
        } finally {
            BaseDataCache.getInstance().removeSelectData(selector);
        }
    }

    @Test
    public void testSelectorUpdateRejectedDuringInitialSyncStillFailsFast() {
        final var pluginHandler = mock(org.apache.shenyu.plugin.base.handler.PluginDataHandler.class);
        Mockito.when(pluginHandler.pluginNamed()).thenReturn("divide");
        Mockito.doThrow(new IllegalStateException("selector rejected")).when(pluginHandler).handlerSelector(Mockito.any(SelectorData.class));
        PluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(pluginHandler), mock(ApplicationEventPublisher.class),
                new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        WebsocketDataHandler handler = new WebsocketDataHandler(subscriber, List.of(), List.of(), List.of(), List.of(), List.of());
        SelectorData selector = SelectorData.builder().id("initial-selector").pluginName("divide")
                .namespaceId("namespace-a").sort(1).build();
        final String json = GsonUtils.getInstance().toJson(List.of(selector));
        try {
            org.junit.jupiter.api.Assertions.assertThrows(IllegalStateException.class, () -> InitialSyncApplication.run(() ->
                    handler.executor(ConfigGroupEnum.SELECTOR, json, DataEventTypeEnum.UPDATE.name())));
        } finally {
            BaseDataCache.getInstance().cleanSelectorData();
        }
    }

    @Test
    public void testPendingRuleUpdateIsCoalescedAndRetriedAfterFailure() {
        CompletableFuture<Void> deferred = new CompletableFuture<>();
        Mockito.doAnswer(invocation -> {
            InitialSyncApplication.register(deferred);
            return null;
        }).doNothing().when(pluginDataSubscriber).onRuleSubscribe(Mockito.any(RuleData.class));
        final String json = GsonUtils.getInstance().toJson(List.of(ruleUpdate("deferred-rule")));

        websocketDataHandler.executor(ConfigGroupEnum.RULE, json, DataEventTypeEnum.UPDATE.name());
        websocketDataHandler.executor(ConfigGroupEnum.RULE, json, DataEventTypeEnum.UPDATE.name());
        verify(pluginDataSubscriber).onRuleSubscribe(Mockito.any(RuleData.class));

        deferred.completeExceptionally(new IllegalStateException("deferred rule rejected"));
        websocketDataHandler.executor(ConfigGroupEnum.RULE, json, DataEventTypeEnum.UPDATE.name());
        websocketDataHandler.executor(ConfigGroupEnum.RULE, json, DataEventTypeEnum.UPDATE.name());
        verify(pluginDataSubscriber, Mockito.times(2)).onRuleSubscribe(Mockito.any(RuleData.class));
    }

    @Test
    public void testThrownRuleUpdateFailureInvalidatesPreviousPayload() {
        RuleData applied = ruleUpdate("applied-rule");
        RuleData rejected = ruleUpdate("unexpected-failure");
        Mockito.doThrow(new IllegalStateException("application failed")).when(pluginDataSubscriber).onRuleSubscribe(rejected);
        String previous = GsonUtils.getInstance().toJson(List.of(applied));
        String invalid = GsonUtils.getInstance().toJson(List.of(ruleUpdate("partial-update"), rejected));

        websocketDataHandler.executor(ConfigGroupEnum.RULE, previous, DataEventTypeEnum.UPDATE.name());
        assertThrows(IllegalStateException.class, () -> websocketDataHandler.executor(ConfigGroupEnum.RULE, invalid, DataEventTypeEnum.UPDATE.name()));
        websocketDataHandler.executor(ConfigGroupEnum.RULE, previous, DataEventTypeEnum.UPDATE.name());

        verify(pluginDataSubscriber, Mockito.times(2)).onRuleSubscribe(applied);
    }

    private RuleData ruleUpdate(final String ruleId) {
        return RuleData.builder().id(ruleId).selectorId("rule-update-selector").pluginName("divide").namespaceId("namespace-a").sort(1).build();
    }

    @Test
    public void testFailedRuleDeleteIsRetriedWithoutSkippingOtherRows() {
        final var pluginHandler = mock(org.apache.shenyu.plugin.base.handler.PluginDataHandler.class);
        Mockito.when(pluginHandler.pluginNamed()).thenReturn("divide");
        final RuleData rejected = ruleUpdate("rejected-delete");
        final RuleData accepted = ruleUpdate("accepted-delete");
        Mockito.doThrow(new IllegalStateException("cleanup failed")).doNothing().when(pluginHandler).removeRule(rejected);
        final PluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(pluginHandler),
                new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        final WebsocketDataHandler handler = new WebsocketDataHandler(subscriber, List.of(), List.of(), List.of(), List.of(), List.of());
        final String json = GsonUtils.getInstance().toJson(List.of(rejected, accepted));

        handler.executor(ConfigGroupEnum.RULE, json, DataEventTypeEnum.DELETE.name());
        verify(pluginHandler).removeRule(accepted);

        handler.executor(ConfigGroupEnum.RULE, json, DataEventTypeEnum.DELETE.name());
        handler.executor(ConfigGroupEnum.RULE, json, DataEventTypeEnum.DELETE.name());
        verify(pluginHandler, Mockito.times(2)).removeRule(rejected);
        verify(pluginHandler, Mockito.times(2)).removeRule(accepted);
    }

    @Test
    public void testPendingSelectorDeleteIsRetriedOnlyAfterFailure() {
        final CompletableFuture<Void> cleanup = new CompletableFuture<>();
        final SelectorData selector = SelectorData.builder().id("deferred-delete").pluginName("divide").continued(true).sort(1).build();
        Mockito.doAnswer(invocation -> {
            InitialSyncApplication.register(cleanup);
            return null;
        }).doNothing().when(pluginDataSubscriber).unSelectorSubscribe(selector);
        final String json = GsonUtils.getInstance().toJson(List.of(selector));

        websocketDataHandler.executor(ConfigGroupEnum.SELECTOR, json, DataEventTypeEnum.DELETE.name());
        websocketDataHandler.executor(ConfigGroupEnum.SELECTOR, json, DataEventTypeEnum.DELETE.name());
        verify(pluginDataSubscriber).unSelectorSubscribe(selector);

        cleanup.completeExceptionally(new IllegalStateException("cleanup failed"));
        websocketDataHandler.executor(ConfigGroupEnum.SELECTOR, json, DataEventTypeEnum.DELETE.name());
        websocketDataHandler.executor(ConfigGroupEnum.SELECTOR, json, DataEventTypeEnum.DELETE.name());
        verify(pluginDataSubscriber, Mockito.times(2)).unSelectorSubscribe(selector);

        websocketDataHandler.resetApplications();
        websocketDataHandler.executor(ConfigGroupEnum.SELECTOR, json, DataEventTypeEnum.DELETE.name());
        verify(pluginDataSubscriber, Mockito.times(3)).unSelectorSubscribe(selector);
    }

    @Test
    public void testSamePayloadWithAnotherEventTypeIsApplied() {
        String json = getJson();
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.REFRESH.name());
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.UPDATE.name());
        Mockito.verify(pluginDataSubscriber).refreshPluginDataAll();
        List<PluginData> pluginDataList = new PluginDataHandler(pluginDataSubscriber).convert(json);
        pluginDataList.forEach(verify(pluginDataSubscriber)::onSubscribe);
    }

    @Test
    public void testSnapshotInvalidatesDeduplication() {
        String json = getJson();
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.REFRESH.name());
        websocketDataHandler.snapshot(ConfigGroupEnum.PLUGIN, "[]", "namespace-a", "namespace-a");
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.REFRESH.name());
        Mockito.verify(pluginDataSubscriber, Mockito.times(2)).refreshPluginDataAll();
        Mockito.verify(pluginDataSubscriber).applyPluginDataSnapshot("namespace-a", Collections.emptyList());
    }

    @Test
    public void testDeduplicationIsPerGroup() {
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, "[]", DataEventTypeEnum.REFRESH.name());
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, "[]", DataEventTypeEnum.REFRESH.name());
        websocketDataHandler.executor(ConfigGroupEnum.SELECTOR, "[]", DataEventTypeEnum.REFRESH.name());
        Mockito.verify(pluginDataSubscriber, Mockito.times(1)).refreshPluginDataAll();
        Mockito.verify(pluginDataSubscriber, Mockito.times(1)).refreshSelectorDataScoped(Collections.emptyList());
    }

    @Test
    public void testPluginDeleteExecutor() {
        String json = getJson();
        websocketDataHandler.executor(ConfigGroupEnum.PLUGIN, json, DataEventTypeEnum.DELETE.name());
        List<PluginData> pluginDataList = new PluginDataHandler(pluginDataSubscriber).convert(json);
        pluginDataList.forEach(verify(pluginDataSubscriber)::unSubscribe);
    }

    @Test
    public void testEmptySnapshotClearsOnlyItsGroup() {
        websocketDataHandler.snapshot(ConfigGroupEnum.RULE, "[]", "namespace-a", "namespace-a");
        verify(pluginDataSubscriber).applyRuleDataSnapshot("namespace-a", Collections.emptyList());
        Mockito.verifyNoMoreInteractions(pluginDataSubscriber);
    }

    @Test
    public void testWrongNamespaceCannotClearCache() {
        org.junit.jupiter.api.Assertions.assertThrows(IllegalArgumentException.class,
                () -> websocketDataHandler.snapshot(ConfigGroupEnum.PLUGIN, "[]", "namespace-b", "namespace-a"));
        Mockito.verifyNoInteractions(pluginDataSubscriber);
    }

    @Test
    public void testNullSnapshotCannotClearCache() {
        org.junit.jupiter.api.Assertions.assertThrows(IllegalArgumentException.class,
                () -> websocketDataHandler.snapshot(ConfigGroupEnum.PLUGIN, "null", "namespace-a", "namespace-a"));
        Mockito.verifyNoInteractions(pluginDataSubscriber);
    }

    @Test
    public void testSnapshotReplacesStalePluginBeforeSubscribing() {
        websocketDataHandler.snapshot(ConfigGroupEnum.PLUGIN, getJson(), "namespace-a", "namespace-a");
        verify(pluginDataSubscriber).applyPluginDataSnapshot(Mockito.eq("namespace-a"), Mockito.anyList());
    }

    @Test
    public void testEmptySnapshotsRemoveStaleGatewayCache() {
        BaseDataCache cache = BaseDataCache.getInstance();
        PluginDataSubscriber subscriber = new CommonPluginDataSubscriber(Collections.emptyList(),
                mock(ApplicationEventPublisher.class),
                new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        WebsocketDataHandler handler = new WebsocketDataHandler(subscriber, Collections.emptyList(), Collections.emptyList(),
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList());
        cache.cachePluginData(PluginData.builder().name("snapshot-plugin").namespaceId("namespace-a").build());
        cache.cacheSelectData(SelectorData.builder().id("snapshot-selector").pluginName("snapshot-plugin").namespaceId("namespace-a").sort(1).build());
        cache.cacheRuleData(RuleData.builder().id("snapshot-rule").selectorId("snapshot-selector").namespaceId("namespace-a").sort(1).build());
        try {
            handler.snapshot(ConfigGroupEnum.RULE, "[]", "namespace-a", "namespace-a");
            org.junit.jupiter.api.Assertions.assertNull(cache.obtainRuleData("snapshot-selector"));
            org.junit.jupiter.api.Assertions.assertNotNull(cache.obtainSelectorData("snapshot-plugin"));
            handler.snapshot(ConfigGroupEnum.SELECTOR, "[]", "namespace-a", "namespace-a");
            org.junit.jupiter.api.Assertions.assertNull(cache.obtainSelectorData("snapshot-plugin"));
            org.junit.jupiter.api.Assertions.assertNotNull(cache.obtainPluginData("snapshot-plugin"));
            handler.snapshot(ConfigGroupEnum.PLUGIN, "[]", "namespace-a", "namespace-a");
            org.junit.jupiter.api.Assertions.assertNull(cache.obtainPluginData("snapshot-plugin"));
        } finally {
            cache.cleanRuleData();
            cache.cleanSelectorData();
            cache.cleanPluginData();
        }
    }

    @Test
    public void testUnsupportedNamespaceSnapshotsDoNotTouchOtherGroups() {
        MetaDataSubscriber metadata = mock(MetaDataSubscriber.class);
        AuthDataSubscriber auth = mock(AuthDataSubscriber.class);
        ProxySelectorDataSubscriber proxy = mock(ProxySelectorDataSubscriber.class);
        DiscoveryUpstreamDataSubscriber discovery = mock(DiscoveryUpstreamDataSubscriber.class);
        AiProxyApiKeyDataSubscriber apiKey = mock(AiProxyApiKeyDataSubscriber.class);
        WebsocketDataHandler handler = new WebsocketDataHandler(pluginDataSubscriber, List.of(metadata), List.of(auth),
                List.of(proxy), List.of(discovery), List.of(apiKey));
        for (ConfigGroupEnum group : List.of(ConfigGroupEnum.META_DATA, ConfigGroupEnum.APP_AUTH,
                ConfigGroupEnum.PROXY_SELECTOR, ConfigGroupEnum.DISCOVER_UPSTREAM, ConfigGroupEnum.AI_PROXY_API_KEY)) {
            org.junit.jupiter.api.Assertions.assertThrows(IllegalArgumentException.class,
                    () -> handler.snapshot(group, "[]", "namespace-a", "namespace-a"));
        }
        Mockito.verifyNoInteractions(metadata, auth, proxy, discovery, apiKey);
    }

    @Test
    public void testEmptyNamespaceSnapshotPreservesOtherNamespaces() {
        BaseDataCache cache = BaseDataCache.getInstance();
        PluginDataSubscriber subscriber = new CommonPluginDataSubscriber(Collections.emptyList(),
                mock(ApplicationEventPublisher.class),
                new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        WebsocketDataHandler handler = new WebsocketDataHandler(subscriber, Collections.emptyList(), Collections.emptyList(),
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList());
        PluginData other = PluginData.builder().name("other-plugin").namespaceId("namespace-b").build();
        SelectorData selector = SelectorData.builder().id("other-selector").pluginName("other-plugin")
                .namespaceId("namespace-b").sort(1).build();
        RuleData rule = RuleData.builder().id("other-rule").selectorId("other-selector")
                .namespaceId("namespace-b").sort(1).build();
        cache.cachePluginData(other);
        cache.cacheSelectData(selector);
        cache.cacheRuleData(rule);
        try {
            for (ConfigGroupEnum group : List.of(ConfigGroupEnum.PLUGIN, ConfigGroupEnum.SELECTOR, ConfigGroupEnum.RULE)) {
                handler.snapshot(group, "[]", "namespace-a", "namespace-a");
            }
            org.junit.jupiter.api.Assertions.assertEquals(other, cache.obtainPluginData("other-plugin"));
            org.junit.jupiter.api.Assertions.assertEquals(List.of(selector), cache.obtainSelectorData("other-plugin"));
            org.junit.jupiter.api.Assertions.assertEquals(List.of(rule), cache.obtainRuleData("other-selector"));
            org.junit.jupiter.api.Assertions.assertThrows(IllegalArgumentException.class,
                    () -> handler.snapshot(ConfigGroupEnum.PLUGIN, getJson(), "namespace-b", "namespace-b"));
            org.junit.jupiter.api.Assertions.assertEquals(other, cache.obtainPluginData("other-plugin"));
        } finally {
            cache.cleanPluginData();
            cache.cleanSelectorData();
            cache.cleanRuleData();
        }
    }

    @Test
    public void testNonEmptySnapshotRemovesMissingRulesAndPreservesOtherNamespace() {
        BaseDataCache cache = BaseDataCache.getInstance();
        PluginDataSubscriber subscriber = new CommonPluginDataSubscriber(Collections.emptyList(),
                mock(ApplicationEventPublisher.class),
                new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        WebsocketDataHandler handler = new WebsocketDataHandler(subscriber, Collections.emptyList(), Collections.emptyList(),
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList());
        RuleData stale = RuleData.builder().id("stale-rule").selectorId("selector-a").pluginName("divide")
                .namespaceId("namespace-a").sort(1).build();
        RuleData replacement = RuleData.builder().id("replacement-rule").selectorId("selector-a").pluginName("divide")
                .namespaceId("namespace-a").sort(2).build();
        RuleData other = RuleData.builder().id("other-rule").selectorId("selector-b").pluginName("divide")
                .namespaceId("namespace-b").sort(1).build();
        cache.cacheRuleData(stale);
        cache.cacheRuleData(other);
        try {
            handler.snapshot(ConfigGroupEnum.RULE, GsonUtils.getInstance().toJson(List.of(replacement)),
                    "namespace-a", "namespace-a");
            org.junit.jupiter.api.Assertions.assertEquals(List.of(replacement), cache.obtainRuleData("selector-a"));
            org.junit.jupiter.api.Assertions.assertEquals(List.of(other), cache.obtainRuleData("selector-b"));
        } finally {
            cache.cleanRuleData();
        }
    }

    @Test
    public void testSnapshotKeepsLegacyRefreshOrderForLegacySubscriber() {
        for (ConfigGroupEnum group : List.of(ConfigGroupEnum.PLUGIN, ConfigGroupEnum.SELECTOR, ConfigGroupEnum.RULE)) {
            LegacyPluginDataSubscriber subscriber = new LegacyPluginDataSubscriber();
            WebsocketDataHandler handler = new WebsocketDataHandler(subscriber, Collections.emptyList(),
                    Collections.emptyList(), Collections.emptyList(), Collections.emptyList(), Collections.emptyList());
            String json = GsonUtils.getInstance().toJson(List.of(legacyRow(group)));

            handler.snapshot(group, json, "namespace-a", "namespace-a");

            org.junit.jupiter.api.Assertions.assertEquals(List.of(
                            group + ":all",
                            group + ":self:legacy-row",
                            group + ":subscribe:legacy-row"),
                    subscriber.getCalls());
        }
    }

    @Test
    public void testEmptySnapshotKeepsLegacyRefreshForLegacySubscriber() {
        LegacyPluginDataSubscriber subscriber = new LegacyPluginDataSubscriber();
        WebsocketDataHandler handler = new WebsocketDataHandler(subscriber, Collections.emptyList(),
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList(), Collections.emptyList());

        handler.snapshot(ConfigGroupEnum.RULE, "[]", "namespace-a", "namespace-a");

        org.junit.jupiter.api.Assertions.assertEquals(List.of("RULE:all"), subscriber.getCalls());
    }

    private String getJson() {
        return getJson("plugin_test");
    }

    private String getJson(final String pluginName) {
        PluginData pluginData = new PluginData();
        pluginData.setId("1397952341475799040");
        pluginData.setName(pluginName);
        pluginData.setConfig("config_test");
        pluginData.setNamespaceId("namespace-a");
        pluginData.setEnabled(true);
        pluginData.setRole("1");
        LinkedList<PluginData> list = new LinkedList<>();
        list.add(pluginData);
        return GsonUtils.getGson().toJson(list);
    }

    private Object legacyRow(final ConfigGroupEnum group) {
        switch (group) {
            case PLUGIN:
                return PluginData.builder().name("legacy-row").namespaceId("namespace-a").build();
            case SELECTOR:
                return SelectorData.builder().id("legacy-row").pluginName("divide")
                        .namespaceId("namespace-a").sort(1).build();
            case RULE:
            default:
                return RuleData.builder().id("legacy-row").selectorId("selector-a").pluginName("divide")
                        .namespaceId("namespace-a").sort(1).build();
        }
    }

    @Test
    void duplicateSharesObservedApplication() {
        Delivery first = mock(Delivery.class);
        Delivery duplicate = mock(Delivery.class);
        SelectorData selector = SelectorData.builder().id("selector").pluginName("divide").sort(1).build();
        String json = GsonUtils.getInstance().toJson(List.of(selector));
        CompletableFuture<Void> pending = new CompletableFuture<>();
        Mockito.doAnswer(invocation -> {
            InitialSyncApplication.register(pending);
            return null;
        }).when(pluginDataSubscriber).onSelectorSubscribe(Mockito.any());
        websocketDataHandler.executor(ConfigGroupEnum.SELECTOR, json, "UPDATE", null, first);
        websocketDataHandler.executor(ConfigGroupEnum.SELECTOR, json, "UPDATE", null, duplicate);
        org.mockito.ArgumentCaptor<CompletableFuture<Boolean>> result = org.mockito.ArgumentCaptor.forClass(CompletableFuture.class);
        verify(first).application(result.capture(), Mockito.eq(false));
        verify(duplicate).application(result.capture(), Mockito.eq(true));
        org.junit.jupiter.api.Assertions.assertSame(result.getAllValues().get(0), result.getValue());
        pending.completeExceptionally(new IllegalStateException());
        org.junit.jupiter.api.Assertions.assertFalse(result.getValue().join());
    }
}

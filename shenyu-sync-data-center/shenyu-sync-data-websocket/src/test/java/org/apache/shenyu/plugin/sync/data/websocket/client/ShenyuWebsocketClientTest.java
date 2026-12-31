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

package org.apache.shenyu.plugin.sync.data.websocket.client;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import com.google.gson.JsonElement;
import org.apache.shenyu.common.constant.RunningModeConstants;
import org.apache.shenyu.common.dto.NamespaceConfigRevision;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.WebsocketData;
import org.apache.shenyu.common.dto.WebsocketRuleAcknowledgement;
import org.apache.shenyu.common.dto.WebsocketSyncFrame;
import org.apache.shenyu.common.dto.WebsocketSyncFrameV2;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.enums.RunningModeEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.timer.TaskEntity;
import org.apache.shenyu.common.timer.Timer;
import org.apache.shenyu.common.timer.TimerTask;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.InitialSyncApplication;
import org.apache.shenyu.plugin.sync.data.websocket.LegacyPluginDataSubscriber;
import org.apache.shenyu.plugin.sync.data.websocket.handler.WebsocketDataHandler;
import org.apache.shenyu.sync.data.api.AuthDataSubscriber;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Channel;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Delivery;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.apache.shenyu.sync.data.api.NamespaceRevisionSubscriber;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.java_websocket.framing.CloseFrame;
import org.java_websocket.handshake.ServerHandshake;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.slf4j.LoggerFactory;

import java.io.BufferedReader;
import java.io.IOException;
import java.io.InputStreamReader;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.net.InetAddress;
import java.net.ServerSocket;
import java.net.Socket;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Consumer;
import java.util.stream.Collectors;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import org.mockito.Answers;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.withSettings;

/**
 * add test case for {@link ShenyuWebsocketClient}.
 */
@ExtendWith(MockitoExtension.class)
public class ShenyuWebsocketClientTest {

    @InjectMocks
    private ShenyuWebsocketClient shenyuWebsocketClient;

    @Mock
    private URI serverUri;

    @Mock
    private PluginDataSubscriber pluginDataSubscriber;

    @Mock
    private List<MetaDataSubscriber> metaDataSubscribers;

    @Mock
    private List<AuthDataSubscriber> authDataSubscribers;

    @Mock
    private ScheduledThreadPoolExecutor executor;

    private WebsocketData<PluginData> websocketData;

    @BeforeEach
    public void setUp() {
        websocketData = new WebsocketData<>();
        websocketData.setEventType(DataEventTypeEnum.MYSELF.name());
        websocketData.setGroupType(ConfigGroupEnum.PLUGIN.name());
        List<PluginData> list = new ArrayList<>(1);
        PluginData pluginData = PluginData.builder().enabled(true).name("shenyu-plugin-grpc")
                .id("shenyu-plugin-grpc").role("admin").build();
        list.add(pluginData);
        websocketData.setData(list);
    }

    @Test
    void acknowledgesOnlyAfterTheRuleSubscriberCompletes() {
        ShenyuWebsocketClient client = spy(shenyuWebsocketClient);
        List<String> messages = new ArrayList<>();
        doAnswer(invocation -> messages.add(invocation.getArgument(0))).when(client).send(anyString());
        doReturn(true).when(client).isOpen();
        client.onOpen(mock(ServerHandshake.class));
        CompletableFuture<Void> completion = new CompletableFuture<>();
        doAnswer(invocation -> {
            InitialSyncApplication.register(completion);
            return null;
        }).when(pluginDataSubscriber).onRuleSubscribe(any(RuleData.class));

        WebsocketData<RuleData> update = new WebsocketData<>("RULE", "UPDATE",
                List.of(RuleData.builder().id("tracked-rule").pluginName("divide").build()));
        update.setRuleUpdateId("update-id");
        client.onMessage(GsonUtils.getInstance().toJson(update));

        assertTrue(messages.stream().noneMatch(message -> message.startsWith(WebsocketRuleAcknowledgement.RESULT_PREFIX)));
        completion.complete(null);
        WebsocketRuleAcknowledgement expected = new WebsocketRuleAcknowledgement("update-id", true);
        assertTrue(messages.contains(WebsocketRuleAcknowledgement.RESULT_PREFIX + GsonUtils.getInstance().toJson(expected)));
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    void trackedRuleReplaySharesOneApplicationWithDiagnostics(final boolean success) {
        ShenyuWebsocketClient client = spy(shenyuWebsocketClient);
        List<String> messages = new ArrayList<>();
        doAnswer(invocation -> messages.add(invocation.getArgument(0))).when(client).send(anyString());
        doReturn(true).when(client).isOpen();
        client.onOpen(mock(ServerHandshake.class));
        Channel channel = mock(Channel.class);
        Delivery first = mock(Delivery.class);
        Delivery replay = mock(Delivery.class);
        setField(client, "channel", channel);
        doReturn(first, replay).when(channel).begin(ConfigGroupEnum.RULE, DataEventTypeEnum.UPDATE, false);
        CompletableFuture<Void> completion = new CompletableFuture<>();
        doAnswer(invocation -> {
            InitialSyncApplication.register(completion);
            return null;
        }).when(pluginDataSubscriber).onRuleSubscribe(any(RuleData.class));

        WebsocketData<RuleData> update = new WebsocketData<>("RULE", "UPDATE",
                List.of(RuleData.builder().id("tracked-rule").pluginName("divide").build()));
        for (String updateId : List.of("first", "replay")) {
            update.setRuleUpdateId(updateId);
            client.onMessage(GsonUtils.getInstance().toJson(update));
        }
        verify(pluginDataSubscriber).onRuleSubscribe(any(RuleData.class));
        ArgumentCaptor<CompletableFuture<Boolean>> observed = ArgumentCaptor.captor();
        verify(first).application(observed.capture(), eq(false));
        verify(replay).application(observed.getValue(), true);
        verify(first).close();
        verify(replay).close();
        assertFalse(observed.getValue().isDone());
        assertTrue(messages.stream().noneMatch(message -> message.startsWith(WebsocketRuleAcknowledgement.RESULT_PREFIX)));

        if (success) {
            completion.complete(null);
        } else {
            completion.completeExceptionally(new IllegalStateException("rule rejected"));
        }
        assertEquals(success, observed.getValue().join());
        for (String updateId : List.of("first", "replay")) {
            WebsocketRuleAcknowledgement expected = new WebsocketRuleAcknowledgement(updateId, success);
            verify(client).send(WebsocketRuleAcknowledgement.RESULT_PREFIX + GsonUtils.getInstance().toJson(expected));
        }
    }

    @Test
    public void testOnOpen() {
        shenyuWebsocketClient = spy(shenyuWebsocketClient);
        final ServerHandshake serverHandshake = mock(ServerHandshake.class);
        doNothing().when(shenyuWebsocketClient).send(DataEventTypeEnum.RUNNING_MODE.name());
        doNothing().when(shenyuWebsocketClient).send(DataEventTypeEnum.MYSELF.name());
        shenyuWebsocketClient.onOpen(serverHandshake);
        verify(shenyuWebsocketClient).send(DataEventTypeEnum.RUNNING_MODE.name());
        verify(shenyuWebsocketClient).send(DataEventTypeEnum.MYSELF.name());
    }

    @Test
    void rejectedAssignmentDoesNotInvalidateTheIndependentInitialSync() throws Exception {
        AtomicBoolean ready = new AtomicBoolean();
        InitialSyncState state = new InitialSyncState(ready);
        NamespaceRevisionSubscriber assignments = mock(NamespaceRevisionSubscriber.class);
        setField(shenyuWebsocketClient, "initialSyncState", state);
        setField(shenyuWebsocketClient, "revisionSubscriber", assignments);
        setField(shenyuWebsocketClient, "revisionTarget", "blue");
        doThrow(new IllegalArgumentException("invalid revision")).when(assignments).applyNamespaceRevision(any());
        final String request = state.begin();
        String event = NamespaceConfigRevision.EVENT_TYPE;
        shenyuWebsocketClient.onMessage(GsonUtils.getInstance().toJson(Map.of("eventType", event, "target", "green")));
        verify(assignments, never()).applyNamespaceRevision(any());
        shenyuWebsocketClient.onMessage(GsonUtils.getInstance().toJson(Map.of("eventType", event, "target", "blue")));
        verify(assignments).applyNamespaceRevision(any());
        sendSyncFrame(shenyuWebsocketClient, request, 0, null);
        assertTrue(ready.get());
    }

    @Test
    void testOnOpenClearsPreviousRunningMode() {
        ShenyuWebsocketClient client = spy(shenyuWebsocketClient);
        doNothing().when(client).send(anyString());
        client.onMessage("{\"eventType\":\"RUNNING_MODE\",\"runningMode\":\"CLUSTER\",\"isMaster\":true,\"masterUrl\":\"ws://old-master/websocket\"}");
        assertTrue(client.isConnectedToMaster());

        client.onOpen(mock(ServerHandshake.class));

        Assertions.assertNull(client.getRunningMode());
        Assertions.assertNull(client.getMasterUrl());
        assertFalse(client.isConnectedToMaster());
    }

    @Test
    void foreignPluginEnvelopeCannotDeleteLegacyRows() {
        ShenyuWebsocketClient client = createSyncTestClient();
        setField(client, "namespaceId", "ns");
        doNothing().when(client).close();
        String frame = """
                {"eventType":"DELETE","groupType":"PLUGIN","namespaceId":"foreign","data":[{"name":"cache"}]}
                """;
        client.onMessage(frame);
        verify(getHandler(client), never()).executor(any(), anyString(), anyString(), any());
    }

    @Test
    void structuredSnapshotReconcilesOnlyTheConnectionNamespace() {
        ShenyuWebsocketClient client = createSyncTestClient();
        setField(client, "namespaceId", "ns");
        doNothing().when(client).close();
        AtomicBoolean ready = new AtomicBoolean();
        InitialSyncState state = new InitialSyncState(ready);
        setField(client, "initialSyncState", state);
        websocketData.setFullSnapshot(true);
        websocketData.setNamespaceId("foreign");
        String attempt = state.begin();
        sendStructuredSnapshot(client, attempt);
        verify(getHandler(client), never()).snapshot(any(), anyString(), anyString(), anyString());
        assertFalse(ready.get());

        websocketData.setNamespaceId("ns");
        sendStructuredSnapshot(client, state.begin());
        verify(getHandler(client)).snapshot(eq(ConfigGroupEnum.PLUGIN), anyString(),
                eq("ns"), eq("ns"));
        assertTrue(ready.get());
    }

    private void sendStructuredSnapshot(final ShenyuWebsocketClient client, final String attempt) {
        JsonElement payload = GsonUtils.getGson().toJsonTree(websocketData);
        client.onMessage(GsonUtils.getInstance().toJson(new WebsocketSyncFrameV2(attempt, 0, payload)));
        client.onMessage(GsonUtils.getInstance().toJson(new WebsocketSyncFrameV2(attempt, 1, null)));
    }

    @Test
    void testReconnectReappliesTheSameRuleUpdate() {
        ShenyuWebsocketClient client = spy(shenyuWebsocketClient);
        doNothing().when(client).send(anyString());
        WebsocketData<RuleData> update = new WebsocketData<>();
        update.setEventType(DataEventTypeEnum.UPDATE.name());
        update.setGroupType(ConfigGroupEnum.RULE.name());
        update.setData(List.of(RuleData.builder().id("rule-before-reconnect").selectorId("selector").pluginName("divide").build()));
        String json = GsonUtils.getInstance().toJson(update);

        ServerHandshake handshake = mock(ServerHandshake.class);
        client.onOpen(handshake);
        client.onMessage(json);
        client.onMessage(json);
        verify(pluginDataSubscriber).onRuleSubscribe(any(RuleData.class));

        client.onClose(1006, "disconnected", true);
        client.onOpen(handshake);
        client.onMessage(json);
        verify(pluginDataSubscriber, times(2)).onRuleSubscribe(any(RuleData.class));
    }

    @Test
    void testRejectedRuleUpdateReplaysWithoutClosingConnection() {
        ShenyuWebsocketClient client = spy(shenyuWebsocketClient);
        doAnswer(invocation -> {
            InitialSyncApplication.reportFailure(new IllegalStateException("rule rejected"));
            return null;
        }).doNothing().when(pluginDataSubscriber).onRuleSubscribe(any(RuleData.class));
        RuleData rule = RuleData.builder().id("replayed-rule").selectorId("selector").pluginName("divide").build();
        WebsocketData<RuleData> update = new WebsocketData<>(ConfigGroupEnum.RULE.name(), DataEventTypeEnum.UPDATE.name(), List.of(rule));
        String json = GsonUtils.getInstance().toJson(update);

        client.onMessage(json);
        client.onMessage(json);
        client.onMessage(json);

        verify(client, never()).close();
        verify(pluginDataSubscriber, times(2)).onRuleSubscribe(rule);
    }

    @Test
    void testRejectedSelectorUpdateReplaysWithoutClosingConnection() {
        ShenyuWebsocketClient client = spy(shenyuWebsocketClient);
        doAnswer(invocation -> {
            InitialSyncApplication.reportFailure(new IllegalStateException("selector rejected"));
            return null;
        }).doNothing().when(pluginDataSubscriber).onSelectorSubscribe(any(SelectorData.class));
        SelectorData selector = SelectorData.builder().id("replayed-selector").pluginName("divide").build();
        WebsocketData<SelectorData> update = new WebsocketData<>(ConfigGroupEnum.SELECTOR.name(), DataEventTypeEnum.UPDATE.name(), List.of(selector));
        String json = GsonUtils.getInstance().toJson(update);

        client.onMessage(json);
        client.onMessage(json);
        client.onMessage(json);

        verify(client, never()).close();
        verify(pluginDataSubscriber, times(2)).onSelectorSubscribe(any(SelectorData.class));
    }

    @Test
    public void testOnMessage() {
        doNothing().when(pluginDataSubscriber).onPluginRefresh(any());
        String json = GsonUtils.getInstance().toJson(websocketData);
        shenyuWebsocketClient.onMessage(json);
        verify(pluginDataSubscriber).onPluginRefresh(any());
    }

    @Test
    void testOnMessageDoesNotLogRawFrame() {
        List<PluginData> list = new ArrayList<>(1);
        list.add(PluginData.builder().enabled(true).name("shenyu-plugin-grpc").id("shenyu-plugin-grpc")
                .config("{\"password\":\"fake-password\"}").build());
        WebsocketData<PluginData> data = new WebsocketData<>();
        data.setEventType(DataEventTypeEnum.UPDATE.name());
        data.setGroupType(ConfigGroupEnum.PLUGIN.name());
        data.setData(list);
        String json = GsonUtils.getInstance().toJson(data);

        Logger logger = (Logger) LoggerFactory.getLogger(ShenyuWebsocketClient.class);
        Level previous = logger.getLevel();
        logger.setLevel(Level.DEBUG);
        ListAppender<ILoggingEvent> appender = new ListAppender<>();
        appender.setContext(logger.getLoggerContext());
        appender.start();
        logger.addAppender(appender);
        try {
            shenyuWebsocketClient.onMessage(json);
            String logs = appender.list.stream().map(ILoggingEvent::getFormattedMessage).collect(Collectors.joining("\n"));
            assertFalse(logs.contains("fake-password"), "the raw websocket frame must not be logged");
            assertTrue(logs.contains("received config message"));
        } finally {
            logger.detachAppender(appender);
            appender.stop();
            logger.setLevel(previous);
        }
    }

    @Test
    void testOrdinaryNamespaceSnapshotKeepsLegacySubscriberCompatible() {
        ShenyuWebsocketClient client = createSyncTestClient();
        LegacyPluginDataSubscriber subscriber = new LegacyPluginDataSubscriber();
        setField(client, "namespaceId", "namespace-a");
        setField(client, "websocketDataHandler", new WebsocketDataHandler(subscriber,
                Collections.emptyList(), Collections.emptyList(), Collections.emptyList(),
                Collections.emptyList(), Collections.emptyList()));

        // Ordinary namespace sync and config import both publish this namespace REFRESH frame.
        sendNamespaceSnapshot(client, ConfigGroupEnum.PLUGIN,
                PluginData.builder().name("legacy-plugin").namespaceId("namespace-a").build());
        sendNamespaceSnapshot(client, ConfigGroupEnum.SELECTOR,
                SelectorData.builder().id("legacy-selector").pluginName("divide")
                        .namespaceId("namespace-a").sort(1).build());
        sendNamespaceSnapshot(client, ConfigGroupEnum.RULE,
                RuleData.builder().id("legacy-rule").selectorId("legacy-selector").pluginName("divide")
                        .namespaceId("namespace-a").sort(1).build());

        assertEquals(0, ((AtomicInteger) getField(client, "consecutiveSyncFailures")).get());
        assertEquals(List.of(
                "PLUGIN:all", "PLUGIN:self:legacy-plugin", "PLUGIN:subscribe:legacy-plugin",
                "SELECTOR:all", "SELECTOR:self:legacy-selector", "SELECTOR:subscribe:legacy-selector",
                "RULE:all", "RULE:self:legacy-rule", "RULE:subscribe:legacy-rule"), subscriber.getCalls());
        verify(client, never()).close();
    }

    @Test
    void testInitialSyncRequiresCompletionAfterCallback() throws ReflectiveOperationException {
        AtomicBoolean ready = new AtomicBoolean();
        InitialSyncState state = new InitialSyncState(ready);
        Field field = ShenyuWebsocketClient.class.getDeclaredField("initialSyncState");
        field.setAccessible(true);
        field.set(shenyuWebsocketClient, state);
        String id = state.begin();
        shenyuWebsocketClient.onMessage(GsonUtils.getInstance().toJson(
                new WebsocketSyncFrame(id, 0, GsonUtils.getInstance().toJson(websocketData))));
        verify(pluginDataSubscriber).onPluginRefresh(any());
        assertFalse(ready.get());
        shenyuWebsocketClient.onMessage(GsonUtils.getInstance().toJson(new WebsocketSyncFrame(id, 1, null)));
        assertTrue(ready.get());
    }

    @Test
    void testInitialSyncCallbackFailureRejectsCompletion() throws ReflectiveOperationException {
        AtomicBoolean ready = new AtomicBoolean();
        InitialSyncState state = new InitialSyncState(ready);
        Field field = ShenyuWebsocketClient.class.getDeclaredField("initialSyncState");
        field.setAccessible(true);
        field.set(shenyuWebsocketClient, state);
        String id = state.begin();
        doThrow(new IllegalStateException("apply failed")).when(pluginDataSubscriber).onPluginRefresh(any());
        shenyuWebsocketClient.onMessage(GsonUtils.getInstance().toJson(
                new WebsocketSyncFrame(id, 0, GsonUtils.getInstance().toJson(websocketData))));
        shenyuWebsocketClient.onMessage(GsonUtils.getInstance().toJson(new WebsocketSyncFrame(id, 1, null)));
        assertFalse(ready.get());
        assertTrue(state.needsReconnect());
    }

    @Test
    public void testOnMessageShouldIgnoreMalformedJsonAndHandleNextMessage() {
        Assertions.assertDoesNotThrow(() -> shenyuWebsocketClient.onMessage("{invalid json"));

        doNothing().when(pluginDataSubscriber).onPluginRefresh(any());
        String json = GsonUtils.getInstance().toJson(websocketData);
        shenyuWebsocketClient.onMessage(json);
        verify(pluginDataSubscriber).onPluginRefresh(any());
    }

    @Test
    public void testOnMessageShouldIgnoreUnknownGroupType() {
        websocketData.setGroupType("UNKNOWN_GROUP");
        String json = GsonUtils.getInstance().toJson(websocketData);

        Assertions.assertDoesNotThrow(() -> shenyuWebsocketClient.onMessage(json));
    }

    @Test
    public void testOnMessageShouldIgnoreUnknownEventType() {
        websocketData.setEventType("UNKNOWN_EVENT");
        String json = GsonUtils.getInstance().toJson(websocketData);

        Assertions.assertDoesNotThrow(() -> shenyuWebsocketClient.onMessage(json));
    }

    @Test
    public void testOnClose() {
        shenyuWebsocketClient = spy(shenyuWebsocketClient);
        doNothing().when(shenyuWebsocketClient).close();
        shenyuWebsocketClient.onClose(1, "shenyu-plugin-grpc", true);
        verify(shenyuWebsocketClient).close();
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testOnCloseWithMasterLostNotification() {
        ShenyuWebsocketClient client = createMockClient();
        Consumer<ShenyuWebsocketClient> callback = mock(Consumer.class);
        setField(client, "onMasterLostCallback", callback);
        setField(client, "isConnectedToMaster", true);
        doNothing().when(client).close();

        client.onClose(1, "disconnected", true);

        verify(callback).accept(client);
        assertFalse(client.isConnectedToMaster());
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testOnCloseWhenManuallyClosedDoesNotNotifyMasterLost() {
        ShenyuWebsocketClient client = createMockClient();
        Consumer<ShenyuWebsocketClient> callback = mock(Consumer.class);
        setField(client, "onMasterLostCallback", callback);
        setField(client, "isConnectedToMaster", true);
        setField(client, "manuallyClosed", new AtomicBoolean(true));
        doNothing().when(client).close();

        client.onClose(1, "normal closure", true);

        verify(callback, never()).accept(any());
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testOnMessageRunningModeDemotionNotifiesMasterLost() {
        ShenyuWebsocketClient client = createMockClient();
        Consumer<ShenyuWebsocketClient> callback = mock(Consumer.class);
        setField(client, "onMasterLostCallback", callback);
        setField(client, "isConnectedToMaster", true);

        Map<String, Object> map = new HashMap<>();
        map.put(RunningModeConstants.EVENT_TYPE, DataEventTypeEnum.RUNNING_MODE.name());
        map.put(RunningModeConstants.RUNNING_MODE, RunningModeEnum.CLUSTER.name());
        map.put(RunningModeConstants.MASTER_URL, "ws://localhost:9096");
        map.put(RunningModeConstants.IS_MASTER, false);
        String json = GsonUtils.getInstance().toJson(map);

        client.onMessage(json);

        verify(callback).accept(client);
        assertFalse(client.isConnectedToMaster());
    }

    @Test
    public void testHealthCheckSendsRunningModeWhenClusterAndOpen() throws Exception {
        ShenyuWebsocketClient client = createSyncTestClient();
        doReturn(true).when(client).isOpen();
        doNothing().when(client).sendPing();
        doNothing().when(client).send(anyString());
        setField(client, "runningMode", RunningModeEnum.CLUSTER.name());

        Method healthCheck = ShenyuWebsocketClient.class.getDeclaredMethod("healthCheck");
        healthCheck.setAccessible(true);
        healthCheck.invoke(client);

        verify(client).send(DataEventTypeEnum.RUNNING_MODE.name());
    }

    @Test
    public void testOnError() {
        shenyuWebsocketClient = spy(shenyuWebsocketClient);
        Assertions.assertDoesNotThrow(() -> shenyuWebsocketClient.onError(new ShenyuException("test")));
    }

    // ========== reconnect/backoff tests ==========

    private ShenyuWebsocketClient createMockClient() {
        ShenyuWebsocketClient client = mock(ShenyuWebsocketClient.class,
                withSettings().defaultAnswer(Answers.CALLS_REAL_METHODS));
        setField(client, "manuallyClosed", new AtomicBoolean(false));
        setField(client, "reconnecting", new AtomicBoolean(false));
        setField(client, "reconnectBackoff", new AtomicInteger(0));
        setField(client, "lastReconnectAttemptTime", 0L);
        setField(client, "consecutiveSyncFailures", new AtomicInteger(0));
        setField(client, "timer", mock(Timer.class));
        setField(client, "websocketDataHandler", mock(WebsocketDataHandler.class));
        return client;
    }

    private ShenyuWebsocketClient createSyncTestClient() {
        ShenyuWebsocketClient client = createMockClient();
        doReturn(URI.create("ws://localhost:9090")).when(client).getURI();
        return client;
    }

    private void setField(final Object target, final String name, final Object value) {
        try {
            Field field = ShenyuWebsocketClient.class.getDeclaredField(name);
            field.setAccessible(true);
            field.set(target, value);
        } catch (Exception e) {
            throw new RuntimeException(e);
        }
    }

    private Object getField(final Object target, final String name) {
        try {
            Field field = ShenyuWebsocketClient.class.getDeclaredField(name);
            field.setAccessible(true);
            return field.get(target);
        } catch (Exception e) {
            throw new RuntimeException(e);
        }
    }

    private Object invokePrivate(final Object target, final String methodName) {
        try {
            Method method = ShenyuWebsocketClient.class.getDeclaredMethod(methodName);
            method.setAccessible(true);
            return method.invoke(target);
        } catch (InvocationTargetException e) {
            Throwable cause = e.getCause();
            if (cause instanceof RuntimeException) {
                throw (RuntimeException) cause;
            }
            throw new RuntimeException(cause);
        } catch (Exception e) {
            throw new RuntimeException(e);
        }
    }

    // ---------- calculateBackoff tests ----------

    @Test
    void testCalculateBackoffReturnsZeroForNoFailures() {
        ShenyuWebsocketClient client = createMockClient();
        setField(client, "reconnectBackoff", new AtomicInteger(0));

        long backoff = (long) invokePrivate(client, "calculateBackoff");

        assertEquals(0, backoff);
    }

    @Test
    void testCalculateBackoffExponentialGrowth() {
        ShenyuWebsocketClient client = createMockClient();

        setField(client, "reconnectBackoff", new AtomicInteger(1));
        long backoff1 = (long) invokePrivate(client, "calculateBackoff");
        assertTrue(backoff1 >= 1000 && backoff1 <= 1500,
                () -> "Expected [1000, 1500] but got " + backoff1);

        setField(client, "reconnectBackoff", new AtomicInteger(2));
        long backoff2 = (long) invokePrivate(client, "calculateBackoff");
        assertTrue(backoff2 >= 2000 && backoff2 <= 3000,
                () -> "Expected [2000, 3000] but got " + backoff2);

        setField(client, "reconnectBackoff", new AtomicInteger(4));
        long backoff4 = (long) invokePrivate(client, "calculateBackoff");
        assertTrue(backoff4 >= 8000 && backoff4 <= 12000,
                () -> "Expected [8000, 12000] but got " + backoff4);
    }

    @Test
    void testCalculateBackoffMaxCap() {
        ShenyuWebsocketClient client = createMockClient();
        setField(client, "reconnectBackoff", new AtomicInteger(10));

        long backoff = (long) invokePrivate(client, "calculateBackoff");

        assertTrue(backoff >= 60000 && backoff <= 90000,
                () -> "Expected [60000, 90000] but got " + backoff);
    }

    @Test
    void testCalculateBackoffIncludesJitter() {
        ShenyuWebsocketClient client = createMockClient();
        setField(client, "reconnectBackoff", new AtomicInteger(1));
        boolean varied = false;
        long first = (long) invokePrivate(client, "calculateBackoff");
        for (int i = 0; i < 20; i++) {
            if ((long) invokePrivate(client, "calculateBackoff") != first) {
                varied = true;
                break;
            }
        }
        assertTrue(varied, "Backoff should vary due to jitter");
    }

    // ---------- healthCheck tests ----------

    @Test
    void testHealthCheckDoesNotDoubleSubmitWhenAlreadyReconnecting() {
        ShenyuWebsocketClient client = createMockClient();
        setField(client, "reconnecting", new AtomicBoolean(true));
        doReturn(false).when(client).isOpen();

        invokePrivate(client, "healthCheck");

        assertTrue(((AtomicBoolean) getField(client, "reconnecting")).get());
        verify(client).isOpen();
    }

    @Test
    void testHealthCheckResetsBackoffAndSendsPingWhenOpen() {
        ShenyuWebsocketClient client = createMockClient();
        setField(client, "reconnectBackoff", new AtomicInteger(5));
        doReturn(true).when(client).isOpen();
        doNothing().when(client).sendPing();
        doNothing().when(client).send(anyString());
        doReturn(URI.create("ws://localhost:9090")).when(client).getURI();

        invokePrivate(client, "healthCheck");

        assertEquals(0, ((AtomicInteger) getField(client, "reconnectBackoff")).get());
        verify(client).sendPing();
    }

    @Test
    void testNowClosePreventsPendingReconnect() throws InterruptedException {
        ShenyuWebsocketClient client = createMockClient();
        TimerTask timerTask = mock(TimerTask.class);
        setField(client, "timerTask", timerTask);
        doReturn(false).when(client).isOpen();

        client.nowClose();
        invokePrivate(client, "doReconnect");

        verify(timerTask).cancel();
        verify(client, never()).reconnectBlocking();
    }

    @Test
    void testNowCloseInterruptsRunningReconnect() {
        ShenyuWebsocketClient client = createMockClient();
        Thread reconnectThread = mock(Thread.class);
        setField(client, "reconnectThread", reconnectThread);
        doReturn(false).when(client).isOpen();

        client.nowClose();

        verify(reconnectThread).interrupt();
    }

    @Test
    void testNowCloseCancelsTimerTaskWhenSocketCloseFails() {
        ShenyuWebsocketClient client = createMockClient();
        TimerTask timerTask = mock(TimerTask.class);
        setField(client, "timerTask", timerTask);
        IllegalStateException closeException = new IllegalStateException("socket close failed");
        doThrow(closeException).when(client).close();

        assertThrows(IllegalStateException.class, client::nowClose);

        verify(timerTask).cancel();
    }

    @Test
    void testReconnectClosesConnectionWhenNowClosedDuringAttempt() throws InterruptedException {
        ShenyuWebsocketClient client = createMockClient();
        doAnswer(invocation -> {
            ((AtomicBoolean) getField(client, "manuallyClosed")).set(true);
            return true;
        }).when(client).reconnectBlocking();
        doNothing().when(client).close();

        invokePrivate(client, "doReconnect");

        verify(client).close();
    }

    // ---------- doReconnect tests ----------

    private ShenyuWebsocketClient createFailingReconnectClient() throws InterruptedException {
        ShenyuWebsocketClient client = createSyncTestClient();
        doNothing().when(client).closeConnection(eq(CloseFrame.ABNORMAL_CLOSE), anyString());
        doThrow(new RuntimeException("test")).when(client).reconnectBlocking();
        return client;
    }

    @Test
    void testDoReconnectIncrementsBackoffOnFailure() throws InterruptedException {
        ShenyuWebsocketClient client = createFailingReconnectClient();
        setField(client, "reconnectBackoff", new AtomicInteger(0));

        invokePrivate(client, "doReconnect");

        assertEquals(1, ((AtomicInteger) getField(client, "reconnectBackoff")).get());
        assertFalse(((AtomicBoolean) getField(client, "reconnecting")).get());
        verify(client).closeConnection(eq(CloseFrame.ABNORMAL_CLOSE), anyString());
    }

    @Test
    void testDoReconnectBackoffCappedAtTen() throws InterruptedException {
        ShenyuWebsocketClient client = createFailingReconnectClient();
        setField(client, "reconnectBackoff", new AtomicInteger(10));

        invokePrivate(client, "doReconnect");

        assertEquals(10, ((AtomicInteger) getField(client, "reconnectBackoff")).get());
    }

    @Test
    void testDoReconnectResetsReconnectingOnFailure() throws InterruptedException {
        ShenyuWebsocketClient client = createFailingReconnectClient();

        invokePrivate(client, "doReconnect");

        assertFalse(((AtomicBoolean) getField(client, "reconnecting")).get());
    }

    @Test
    void testDoReconnectAppliesBackoffSleep() throws InterruptedException {
        ShenyuWebsocketClient client = createFailingReconnectClient();
        setField(client, "reconnectBackoff", new AtomicInteger(1));
        setField(client, "lastReconnectAttemptTime", System.currentTimeMillis());

        long start = System.currentTimeMillis();
        invokePrivate(client, "doReconnect");
        long elapsed = System.currentTimeMillis() - start;

        assertTrue(elapsed >= 800,
                () -> "Expected >= 800ms backoff sleep, got " + elapsed + "ms");
    }

    @Test
    void testDoReconnectPreservesInterruptStatus() {
        ShenyuWebsocketClient client = createMockClient();
        setField(client, "reconnectBackoff", new AtomicInteger(1));
        setField(client, "lastReconnectAttemptTime", System.currentTimeMillis());

        Thread.currentThread().interrupt();
        invokePrivate(client, "doReconnect");

        assertTrue(Thread.interrupted(), "Interrupt status should be preserved after reconnect");
        assertFalse(((AtomicBoolean) getField(client, "reconnecting")).get());
    }

    private ShenyuWebsocketClient startClient(final ServerSocket server) throws IOException {
        server.setSoTimeout(5000);
        URI uri = URI.create("ws://127.0.0.1:" + server.getLocalPort() + "/websocket");
        ShenyuWebsocketClient client = new ShenyuWebsocketClient(uri, Map.of(), new LegacyPluginDataSubscriber(),
                List.of(), List.of(), List.of(), List.of(), List.of(), "test", 9195, new AtomicBoolean());
        ((TimerTask) getField(client, "timerTask")).cancel();
        return client;
    }

    @Test
    void timeoutReleasesWorkerWhileResetWaitsForPreviousHandshake() throws Exception {
        try (ServerSocket server = new ServerSocket(0, 1, InetAddress.getByName("127.0.0.1"))) {
            ShenyuWebsocketClient client = startClient(server);
            try (Socket initial = server.accept()) {
                final BufferedReader peer = readHandshake(initial);
                invokePrivate(client, "healthCheck");
                await().atMost(5, TimeUnit.SECONDS).until(() -> getField(client, "reconnectTimeout") instanceof TimerTask);
                ((TimerTask) getField(client, "reconnectTimeout")).run(mock(TaskEntity.class));
                assertEquals(-1, peer.read());
                await().atMost(5, TimeUnit.SECONDS).until(() -> !((AtomicBoolean) getField(client, "reconnecting")).get());
                assertTrue(client.getSocket().isClosed());
                assertEquals(1, ((AtomicInteger) getField(client, "reconnectBackoff")).get());
            } finally {
                client.nowClose();
            }
        }
    }

    @Test
    void timedReconnectClosesHalfOpenSocketAndReleasesWorker() throws Exception {
        try (ServerSocket server = new ServerSocket(0, 1, InetAddress.getByName("127.0.0.1"))) {
            ShenyuWebsocketClient client = startClient(server);
            try {
                verifyHandshakeTimeoutAndRetry(server, client);
            } finally {
                client.nowClose();
            }
        }
    }

    private void verifyHandshakeTimeoutAndRetry(final ServerSocket server, final ShenyuWebsocketClient client) throws Exception {
        try (Socket initial = server.accept()) {
            readHandshake(initial);
        }
        await().atMost(5, TimeUnit.SECONDS).until(client::isClosed);
        invokePrivate(client, "healthCheck");
        final AtomicBoolean reconnecting = (AtomicBoolean) getField(client, "reconnecting");
        try (Socket stalled = server.accept()) {
            final BufferedReader peer = readHandshake(stalled);
            assertTrue(reconnecting.get());
            assertFalse(client.isOpen());
            ((TimerTask) getField(client, "reconnectTimeout")).run(mock(TaskEntity.class));
            assertEquals(-1, peer.read());
            await().atMost(5, TimeUnit.SECONDS).until(() -> !reconnecting.get());
            assertTrue(client.getSocket().isClosed());
            assertTrue(client.isClosed());
            assertEquals(1, ((AtomicInteger) getField(client, "reconnectBackoff")).get());
            assertTrue((long) getField(client, "lastReconnectAttemptTime") > 0);
        }
        invokePrivate(client, "healthCheck");
        try (Socket retry = server.accept()) {
            BufferedReader peer = readHandshake(retry);
            client.nowClose();
            assertEquals(-1, peer.read());
            await().atMost(5, TimeUnit.SECONDS).until(() -> !reconnecting.get());
            assertTrue(client.getSocket().isClosed());
        }
    }

    private BufferedReader readHandshake(final Socket peer) throws IOException {
        peer.setSoTimeout(5000);
        BufferedReader reader = new BufferedReader(new InputStreamReader(peer.getInputStream(), StandardCharsets.US_ASCII));
        assertEquals("GET /websocket HTTP/1.1", reader.readLine());
        String header;
        do {
            header = reader.readLine();
            Assertions.assertNotNull(header);
        } while (!header.isEmpty());
        return reader;
    }

    @Test
    void staleReconnectTimeoutCannotInterruptTheNextAttemptOnAReusedWorker() throws Exception {
        ShenyuWebsocketClient client = createMockClient();
        List<TimerTask> timeouts = new ArrayList<>();
        Timer timer = (Timer) getField(client, "timer");
        doAnswer(invocation -> timeouts.add(invocation.getArgument(0))).when(timer).add(any(TimerTask.class));
        doReturn(true).doAnswer(invocation -> {
            assertEquals(2, timeouts.size());
            timeouts.get(0).run(mock(TaskEntity.class));
            assertFalse(Thread.currentThread().isInterrupted());
            return true;
        }).when(client).reconnectBlocking();

        ExecutorService singleWorker = Executors.newSingleThreadExecutor();
        try {
            for (int attempt = 0; attempt < 2; attempt++) {
                ((AtomicBoolean) getField(client, "reconnecting")).set(true);
                singleWorker.submit(() -> invokePrivate(client, "doReconnect")).get(5, TimeUnit.SECONDS);
            }
            assertEquals(2, timeouts.size());
            assertFalse(((AtomicBoolean) getField(client, "reconnecting")).get());
            assertEquals(0, ((AtomicInteger) getField(client, "reconnectBackoff")).get());
            verify(client, never()).closeConnection(eq(CloseFrame.ABNORMAL_CLOSE), anyString());
        } finally {
            singleWorker.shutdownNow();
            assertTrue(singleWorker.awaitTermination(5, TimeUnit.SECONDS));
        }
    }

    // ---------- sync failure recovery tests ----------

    @Test
    void malformedSyncFrameInvalidatesPendingAttemptWithoutChangingRetryPolicy() {
        ShenyuWebsocketClient client = createSyncTestClient();
        Channel channel = mock(Channel.class);
        InitialSyncState state = new InitialSyncState(new AtomicBoolean(), () -> { }, channel);
        setField(client, "initialSyncState", state);
        setField(client, "channel", channel);
        String id = state.begin();
        client.onMessage("{\"eventType\":\"INITIAL_SYNC_V1\",\"requestId\":\"" + id + "\",\"sequence\":\"oops\"}");
        assertTrue(state.needsReconnect());
        verify(channel).signal(Signal.PARSE_ERROR, 0);
        verify(channel).signal(Signal.INVALIDATED, 0);
        verify(client, never()).close();
    }

    @Test
    void foreignPluginSnapshotReportsNamespaceMismatchBeforeDispatch() {
        ShenyuWebsocketClient client = createSyncTestClient();
        Channel channel = mock(Channel.class);
        final Delivery delivery = mock(Delivery.class);
        setField(client, "channel", channel);
        setField(client, "namespaceId", "ns");
        doReturn(false).when(client).isOpen();
        doReturn(delivery).when(channel).begin(ConfigGroupEnum.PLUGIN, DataEventTypeEnum.REFRESH, true);
        WebsocketData<Object> snapshot = new WebsocketData<>("PLUGIN", "REFRESH", List.of());
        snapshot.setFullSnapshot(true);
        snapshot.setNamespaceId("foreign");
        client.onMessage(GsonUtils.getInstance().toJson(snapshot));
        verify(delivery).signal(Signal.NAMESPACE_MISMATCH, 0);
        verify(delivery, never()).signal(Signal.FAILED, 0);
    }

    @Test
    void rejectionIsPublishedBeforeRecoveryDisconnects() {
        ShenyuWebsocketClient client = createSyncTestClient();
        Channel channel = mock(Channel.class);
        Delivery delivery = mock(Delivery.class);
        setField(client, "channel", channel);
        doReturn(false).when(client).isOpen();
        doReturn(delivery).when(channel).begin(ConfigGroupEnum.RULE, DataEventTypeEnum.UPDATE, true);
        WebsocketData<Object> snapshot = new WebsocketData<>("RULE", "UPDATE", List.of());
        snapshot.setFullSnapshot(true);
        client.onMessage(GsonUtils.getInstance().toJson(snapshot));
        var order = org.mockito.Mockito.inOrder(channel, delivery);
        order.verify(delivery).signal(Signal.SNAPSHOT_EVENT_MISMATCH, 0);
        order.verify(delivery).close();
        order.verify(channel).signal(Signal.DISCONNECTED, 0);
    }

    private void sendNamespaceSnapshot(final ShenyuWebsocketClient client, final ConfigGroupEnum group, final Object row) {
        WebsocketData<Object> snapshot =
                new WebsocketData<>(group.name(), DataEventTypeEnum.REFRESH.name(), List.of(row));
        snapshot.setNamespaceId("namespace-a");
        snapshot.setFullSnapshot(true);
        client.onMessage(GsonUtils.getInstance().toJson(snapshot));
    }

    private WebsocketDataHandler getHandler(final ShenyuWebsocketClient client) {
        return (WebsocketDataHandler) getField(client, "websocketDataHandler");
    }

    @Test
    void testSyncFailureClosesConnectionToTriggerResync() {
        ShenyuWebsocketClient client = createSyncTestClient();
        doNothing().when(client).close();
        doThrow(new RuntimeException("transient handler failure")).when(getHandler(client))
                .executor(any(), anyString(), anyString(), any());
        String json = GsonUtils.getInstance().toJson(websocketData);

        client.onMessage(json);

        verify(client, times(1)).close();
    }

    @Test
    void testPoisonDataKeepsConnectionAfterBoundedFailures() {
        ShenyuWebsocketClient client = createSyncTestClient();
        doNothing().when(client).close();
        WebsocketDataHandler handler = getHandler(client);
        doThrow(new RuntimeException("poison data")).when(handler).executor(any(), anyString(), anyString(), any());
        String json = GsonUtils.getInstance().toJson(websocketData);

        // failures 1 and 2 close the connection so the reconnect pulls a full snapshot
        client.onMessage(json);
        client.onMessage(json);
        verify(client, times(2)).close();
        verify(client, never()).nowClose();

        // at the cap: stop closing, keep the connection and the health check alive
        client.onMessage(json);
        verify(client, times(2)).close();
        verify(client, never()).nowClose();

        // A single successful legacy payload cannot prove a full-cycle recovery.
        doNothing().when(handler).executor(any(), anyString(), anyString(), any());
        client.onMessage(json);
        assertEquals(3, ((AtomicInteger) getField(client, "consecutiveSyncFailures")).get());
        doThrow(new RuntimeException("poison again")).when(handler).executor(any(), anyString(), anyString(), any());
        client.onMessage(json);
        verify(client, times(2)).close();
        verify(client, never()).nowClose();
    }

    @Test
    void testNonJsonFrameIsIgnoredWithoutClosingConnection() {
        ShenyuWebsocketClient client = createSyncTestClient();
        doNothing().when(client).close();
        WebsocketDataHandler handler = getHandler(client);

        // a frame the client cannot parse is ignored without dropping the connection
        // and without consuming the bounded recovery budget
        client.onMessage("{invalid json");
        verify(client, never()).close();
        verify(handler, never()).executor(any(), anyString(), anyString(), any());

        String json = GsonUtils.getInstance().toJson(websocketData);
        doThrow(new RuntimeException("transient")).when(handler).executor(any(), anyString(), anyString(), any());
        client.onMessage(json);
        verify(client, times(1)).close();
    }

    @Test
    void testUnknownEventDoesNotConsumeFailureBudget() {
        ShenyuWebsocketClient client = createSyncTestClient();
        client.onMessage("{\"groupType\":\"RULE\",\"eventType\":\"FUTURE_EVENT\",\"data\":[{}]}");
        verify(getHandler(client), never()).executor(any(), anyString(), anyString(), any());
        verify(client, never()).close();
        assertEquals(0, ((AtomicInteger) getField(client, "consecutiveSyncFailures")).get());
        assertEquals(0L, getField(client, "nextSyncRetryAt"));
    }

    @Test
    void testHealthCheckRetriesFullSyncAfterFailureCap() {
        ShenyuWebsocketClient client = createSyncTestClient();
        doNothing().when(client).close();
        doNothing().when(client).send(anyString());
        WebsocketDataHandler handler = getHandler(client);
        doThrow(new RuntimeException("poison data")).when(handler).executor(any(), anyString(), anyString(), any());
        String json = GsonUtils.getInstance().toJson(websocketData);
        client.onMessage(json);
        client.onMessage(json);
        client.onMessage(json);
        long deadline = (long) getField(client, "nextSyncRetryAt");
        assertTrue(deadline - System.nanoTime() > 0);
        client.onMessage(json);
        assertEquals(deadline, getField(client, "nextSyncRetryAt"));
        invokePrivate(client, "healthCheck");
        verify(client, times(2)).close();
        setField(client, "nextSyncRetryAt", System.nanoTime() - 1);
        invokePrivate(client, "healthCheck");
        verify(client, times(3)).close();
        client.onOpen(mock(ServerHandshake.class));
        verify(client).send(DataEventTypeEnum.MYSELF.name());
        doNothing().when(handler).executor(any(), anyString(), anyString(), any());
        client.onMessage(json);
        assertEquals(3, ((AtomicInteger) getField(client, "consecutiveSyncFailures")).get());
        verify(client, never()).nowClose();
    }

    @Test
    void testGoodThenPoisonSnapshotReachesCooldownAndRecovers() {
        ShenyuWebsocketClient client = createSyncTestClient();
        doReturn(false).when(client).isOpen();
        AtomicBoolean ready = new AtomicBoolean();
        InitialSyncState state = new InitialSyncState(ready, () -> invokePrivate(client, "resetSyncFailures"));
        setField(client, "initialSyncState", state);
        AtomicReference<String> request = new AtomicReference<>();
        doAnswer(invocation -> {
            String message = invocation.getArgument(0);
            if (message.startsWith(WebsocketSyncFrame.REQUEST_PREFIX)) {
                request.set(message.substring(WebsocketSyncFrame.REQUEST_PREFIX.length()));
            }
            return null;
        }).when(client).send(anyString());
        String good = "{\"groupType\":\"PLUGIN\",\"eventType\":\"REFRESH\",\"data\":[]}";
        String poison = "{\"groupType\":\"PLUGIN\",\"eventType\":\"REFRESH\",\"data\":[{\"id\":\"poison\"}]}";
        doAnswer(invocation -> {
            if (!"[]".equals(invocation.getArgument(1))) {
                throw new IllegalStateException("same poison item on every replay");
            }
            return null;
        }).when(getHandler(client)).executor(any(), anyString(), anyString(), any());
        for (int attempt = 1; attempt <= 3; attempt++) {
            client.onOpen(mock(ServerHandshake.class));
            sendSyncFrame(client, request.get(), 0, good);
            client.onMessage(good);
            assertEquals(attempt - 1, ((AtomicInteger) getField(client, "consecutiveSyncFailures")).get());
            sendSyncFrame(client, request.get(), 1, poison);
            sendSyncFrame(client, request.get(), 2, null);
            assertEquals(attempt, ((AtomicInteger) getField(client, "consecutiveSyncFailures")).get());
            assertFalse(ready.get());
        }
        verify(client, times(2)).close();
        long deadline = (long) getField(client, "nextSyncRetryAt");
        assertTrue(deadline - System.nanoTime() > 0);
        invokePrivate(client, "healthCheck");
        verify(client, times(2)).close();
        setField(client, "nextSyncRetryAt", System.nanoTime() - 1);
        invokePrivate(client, "healthCheck");
        verify(client, times(3)).close();
        doNothing().when(getHandler(client)).executor(any(), anyString(), anyString(), any());
        client.onOpen(mock(ServerHandshake.class));
        sendSyncFrame(client, request.get(), 0, good);
        sendSyncFrame(client, request.get(), 1, poison);
        assertEquals(3, ((AtomicInteger) getField(client, "consecutiveSyncFailures")).get());
        sendSyncFrame(client, request.get(), 2, null);
        assertTrue(ready.get());
        assertEquals(0, ((AtomicInteger) getField(client, "consecutiveSyncFailures")).get());
        assertEquals(0L, getField(client, "nextSyncRetryAt"));
        verify(client, never()).nowClose();
    }

    @Test
    void testFullSyncBudgetResetsOnlyAfterDeferredApplicationCompletes() {
        ShenyuWebsocketClient client = createSyncTestClient();
        AtomicBoolean ready = new AtomicBoolean();
        InitialSyncState state = new InitialSyncState(ready, () -> invokePrivate(client, "resetSyncFailures"));
        setField(client, "initialSyncState", state);
        ((AtomicInteger) getField(client, "consecutiveSyncFailures")).set(2);
        setField(client, "nextSyncRetryAt", System.nanoTime() + 60_000_000_000L);
        CompletableFuture<Void> pending = new CompletableFuture<>();
        doAnswer(invocation -> {
            InitialSyncApplication.register(pending);
            return null;
        }).when(getHandler(client)).executor(any(), anyString(), anyString(), any());
        String request = state.begin();
        sendSyncFrame(client, request, 0, GsonUtils.getInstance().toJson(websocketData));
        sendSyncFrame(client, request, 1, null);
        assertFalse(ready.get());
        assertEquals(2, ((AtomicInteger) getField(client, "consecutiveSyncFailures")).get());
        pending.complete(null);
        assertTrue(ready.get());
        assertEquals(0, ((AtomicInteger) getField(client, "consecutiveSyncFailures")).get());
        assertEquals(0L, getField(client, "nextSyncRetryAt"));
    }

    private void sendSyncFrame(final ShenyuWebsocketClient client, final String request, final int sequence, final String payload) {
        client.onMessage(GsonUtils.getInstance().toJson(new WebsocketSyncFrame(request, sequence, payload)));
    }

    @Test
    void testLegacyGoodThenPoisonSnapshotReachesCooldown() {
        assertUnframedReplayIsBounded(false);
    }

    @Test
    void testStandaloneGoodThenPoisonSnapshotReachesCooldown() {
        assertUnframedReplayIsBounded(true);
    }

    private void assertUnframedReplayIsBounded(final boolean fullSnapshot) {
        ShenyuWebsocketClient client = createSyncTestClient();
        doReturn(false).when(client).isOpen();
        doNothing().when(client).send(anyString());
        setField(client, "namespaceId", "namespace-a");
        WebsocketDataHandler handler = getHandler(client);
        String envelope = "{\"groupType\":\"PLUGIN\",\"eventType\":\"MYSELF\","
                + "\"namespaceId\":\"namespace-a\",\"fullSnapshot\":" + fullSnapshot + ",\"data\":";
        String good = envelope + "[]}";
        String poison = envelope + "[{\"id\":\"poison\"}]}";
        org.mockito.stubbing.Answer<Void> apply = invocation -> {
            if (!"[]".equals(invocation.getArgument(1))) {
                throw new IllegalStateException("same poison item on every replay");
            }
            return null;
        };
        if (fullSnapshot) {
            doAnswer(apply).when(handler).snapshot(any(), anyString(), anyString(), anyString());
        } else {
            doAnswer(apply).when(handler).executor(any(), anyString(), anyString(), any());
        }
        for (int attempt = 1; attempt <= 3; attempt++) {
            client.onOpen(mock(ServerHandshake.class));
            client.onMessage(good);
            assertEquals(attempt - 1, ((AtomicInteger) getField(client, "consecutiveSyncFailures")).get());
            client.onMessage(poison);
            assertEquals(attempt, ((AtomicInteger) getField(client, "consecutiveSyncFailures")).get());
        }
        verify(client, times(2)).close();
        long deadline = (long) getField(client, "nextSyncRetryAt");
        assertTrue(deadline - System.nanoTime() > 0);
        client.onMessage(good);
        assertEquals(3, ((AtomicInteger) getField(client, "consecutiveSyncFailures")).get());
        assertEquals(deadline, getField(client, "nextSyncRetryAt"));
        client.onMessage(poison);
        assertEquals(deadline, getField(client, "nextSyncRetryAt"));
        invokePrivate(client, "healthCheck");
        verify(client, times(2)).close();
        setField(client, "nextSyncRetryAt", System.nanoTime() - 1);
        invokePrivate(client, "healthCheck");
        verify(client, times(3)).close();
        client.onOpen(mock(ServerHandshake.class));
        verify(client, times(4)).send(DataEventTypeEnum.MYSELF.name());
        verify(client, never()).nowClose();
    }

    @Test
    void testSuccessfulLegacyPayloadPreservesFailureCounter() {
        ShenyuWebsocketClient client = createSyncTestClient();
        doNothing().when(client).close();
        WebsocketDataHandler handler = getHandler(client);
        String json = GsonUtils.getInstance().toJson(websocketData);

        doThrow(new RuntimeException("transient")).when(handler).executor(any(), anyString(), anyString(), any());
        client.onMessage(json);
        doNothing().when(handler).executor(any(), anyString(), anyString(), any());
        client.onMessage(json);
        doThrow(new RuntimeException("transient again")).when(handler).executor(any(), anyString(), anyString(), any());
        client.onMessage(json);

        assertEquals(2, ((AtomicInteger) getField(client, "consecutiveSyncFailures")).get());
        verify(client, times(2)).close();
        verify(client, never()).nowClose();
    }

    @Test
    void testUtf8ByteLengthMatchesGetBytes() {
        final String cjk = new String(Character.toChars(0x4E2D));
        final String emoji = new String(Character.toChars(0x1F600));
        final String accent = new String(Character.toChars(0x00E9));
        final String loneHigh = String.valueOf((char) 0xD83D);
        final String loneLow = String.valueOf((char) 0xDE00);
        final String[] samples = {
                "",
                "abc",
                "{\"groupType\":\"PLUGIN\",\"eventType\":\"REFRESH\",\"data\":[]}",
                cjk + cjk + cjk,
                "emoji " + emoji + " tail",
                "mixed " + cjk + " " + emoji + " ascii " + accent,
                loneHigh,
                loneLow,
                loneHigh + "abc",
        };
        for (String sample : samples) {
            final int expected = sample.getBytes(StandardCharsets.UTF_8).length;
            assertEquals(expected, ShenyuWebsocketClient.utf8ByteLength(sample),
                    () -> "utf8ByteLength mismatch for sample of " + expected + " bytes");
        }
        assertEquals(0, ShenyuWebsocketClient.utf8ByteLength(null));
    }
}

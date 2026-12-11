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

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.WebsocketData;
import org.apache.shenyu.common.dto.WebsocketRuleAcknowledgement;
import org.apache.shenyu.common.dto.WebsocketSyncFrame;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.InitialSyncApplication;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.java_websocket.WebSocket;
import org.java_websocket.handshake.ClientHandshake;
import org.java_websocket.server.WebSocketServer;
import org.junit.jupiter.api.Test;
import org.springframework.context.ApplicationEventPublisher;

import java.net.InetSocketAddress;
import java.net.URI;
import java.time.Duration;
import java.util.Collections;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.BlockingQueue;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Exercises replay of a rejected selector update over a real socket.
 */
class SelectorUpdateReplayConnectionTest {

    private static final String PLUGIN_NAME = "selector-replay";

    private static final String SELECTOR_ID = "selector-replay-id";

    private static final String NAMESPACE_ID = "namespace-a";

    private static final String REJECTED_HANDLE = "v2";

    private static final int GATEWAY_PORT = 9195;

    private static final long AWAIT_SECONDS = 5L;

    private static final int STOP_TIMEOUT_MILLIS = 1000;

    @Test
    void testRejectedSelectorUpdateIsReplayedOnTheSameConnection() throws Exception {
        TestServer server = new TestServer();
        server.start();
        assertTrue(server.started.await(AWAIT_SECONDS, TimeUnit.SECONDS));
        AtomicBoolean ready = new AtomicBoolean();
        AtomicInteger rejections = new AtomicInteger();
        AtomicReference<String> appliedHandle = new AtomicReference<>();
        PluginDataHandler pluginHandler = mock(PluginDataHandler.class);
        when(pluginHandler.pluginNamed()).thenReturn(PLUGIN_NAME);
        doAnswer(invocation -> {
            SelectorData selector = invocation.getArgument(0);
            if (REJECTED_HANDLE.equals(selector.getHandle()) && rejections.incrementAndGet() == 1) {
                throw new IllegalStateException("the first delivery of the update is rejected");
            }
            appliedHandle.set(selector.getHandle());
            return null;
        }).when(pluginHandler).handlerSelector(any(SelectorData.class));
        doAnswer(invocation -> {
            server.applied.add(((RuleData) invocation.getArgument(0)).getId());
            return null;
        }).when(pluginHandler).handlerRule(any(RuleData.class));
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(pluginHandler),
                mock(ApplicationEventPublisher.class), new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        ShenyuWebsocketClient client = null;
        try {
            client = new ShenyuWebsocketClient(URI.create("ws://127.0.0.1:" + server.getPort()), Collections.emptyMap(), subscriber,
                    Collections.emptyList(), Collections.emptyList(), Collections.emptyList(), Collections.emptyList(), Collections.emptyList(),
                    NAMESPACE_ID, GATEWAY_PORT, ready);
            await().atMost(Duration.ofSeconds(AWAIT_SECONDS)).untilTrue(ready);
            final WebSocket connection = server.connection;

            String rejected = selectorUpdate(REJECTED_HANDLE);
            send(connection, server, selectorUpdate("v1"), "after-v1");
            assertEquals("v1", appliedHandle.get());

            send(connection, server, rejected, "after-first-v2");
            assertEquals(1, rejections.get());
            assertEquals("v1", appliedHandle.get(), "the plugin keeps its previous state when its callback rejects the update");
            assertEquals(REJECTED_HANDLE, cachedHandle());

            send(connection, server, rejected, "after-identical-v2");
            assertEquals(2, rejections.get(), "the identical payload must reach the selector callback again");
            assertEquals(REJECTED_HANDLE, appliedHandle.get());

            send(connection, server, rejected, "after-applied-v2");
            assertEquals(2, rejections.get(), "an identical delivery is skipped once the update is applied");

            send(connection, server, selectorUpdate("v3"), "after-v3");
            assertEquals("v3", appliedHandle.get());
            assertEquals(1, server.connections.get());
            assertTrue(connection.isOpen());
        } finally {
            if (Objects.nonNull(client)) {
                client.nowClose();
            }
            server.stop(STOP_TIMEOUT_MILLIS);
            BaseDataCache.getInstance().removeSelectData(SelectorData.builder().id(SELECTOR_ID).pluginName(PLUGIN_NAME).build());
            BaseDataCache.getInstance().cleanRuleData();
        }
    }

    @Test
    void testRuleApplicationAcknowledgementsFollowSubscriberCompletionOverTheSocket() throws Exception {
        TestServer server = new TestServer();
        server.start();
        assertTrue(server.started.await(AWAIT_SECONDS, TimeUnit.SECONDS));
        AtomicBoolean ready = new AtomicBoolean();
        BlockingQueue<CompletableFuture<Void>> applications = new LinkedBlockingQueue<>();
        PluginDataHandler pluginHandler = mock(PluginDataHandler.class);
        when(pluginHandler.pluginNamed()).thenReturn("divide");
        doAnswer(invocation -> {
            CompletableFuture<Void> work = new CompletableFuture<>();
            InitialSyncApplication.register(work);
            applications.add(work);
            return null;
        }).when(pluginHandler).handlerRule(any(RuleData.class));
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(pluginHandler),
                mock(ApplicationEventPublisher.class), new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        ShenyuWebsocketClient client = null;
        try {
            client = new ShenyuWebsocketClient(URI.create("ws://127.0.0.1:" + server.getPort()), Collections.emptyMap(), subscriber,
                    Collections.emptyList(), Collections.emptyList(), Collections.emptyList(), Collections.emptyList(), Collections.emptyList(),
                    NAMESPACE_ID, GATEWAY_PORT, ready);
            await().atMost(Duration.ofSeconds(AWAIT_SECONDS)).untilTrue(ready);
            assertEquals(server.ruleAckBootId, java.util.UUID.fromString(server.ruleAckBootId).toString());
            RuleData rule = RuleData.builder().id("tracked-divide-rule").selectorId(SELECTOR_ID)
                    .pluginName("divide").namespaceId(NAMESPACE_ID).sort(1).build();
            WebsocketData<RuleData> update = new WebsocketData<>(ConfigGroupEnum.RULE.name(), DataEventTypeEnum.UPDATE.name(), List.of(rule));

            update.setRuleUpdateId("rejected");
            server.connection.send(GsonUtils.getInstance().toJson(update));
            CompletableFuture<Void> rejected = Objects.requireNonNull(applications.poll(AWAIT_SECONDS, TimeUnit.SECONDS));
            assertNull(server.acknowledgements.poll());
            rejected.completeExceptionally(new IllegalStateException("rule was rejected"));
            assertEquals(new WebsocketRuleAcknowledgement("rejected", false), server.acknowledgements.poll(AWAIT_SECONDS, TimeUnit.SECONDS));

            update.setRuleUpdateId("retry");
            server.connection.send(GsonUtils.getInstance().toJson(update));
            CompletableFuture<Void> retried = Objects.requireNonNull(applications.poll(AWAIT_SECONDS, TimeUnit.SECONDS));
            assertNull(server.acknowledgements.poll());
            retried.complete(null);
            assertEquals(new WebsocketRuleAcknowledgement("retry", true), server.acknowledgements.poll(AWAIT_SECONDS, TimeUnit.SECONDS));

            update.setRuleUpdateId("identical-after-success");
            server.connection.send(GsonUtils.getInstance().toJson(update));
            assertEquals(new WebsocketRuleAcknowledgement("identical-after-success", true),
                    server.acknowledgements.poll(AWAIT_SECONDS, TimeUnit.SECONDS));
            assertNull(applications.poll());
        } finally {
            if (Objects.nonNull(client)) {
                client.nowClose();
            }
            server.stop(STOP_TIMEOUT_MILLIS);
            BaseDataCache.getInstance().cleanRuleData();
        }
    }

    /**
     * Send a selector update, then a rule update that shows the selector frame has been handled.
     */
    private static void send(final WebSocket connection, final TestServer server, final String frame, final String barrier)
            throws InterruptedException {
        connection.send(frame);
        connection.send(ruleUpdate(barrier));
        assertEquals(barrier, server.applied.poll(AWAIT_SECONDS, TimeUnit.SECONDS), "the frame sent before the barrier was not applied");
    }

    private static String selectorUpdate(final String handle) {
        SelectorData selector = SelectorData.builder().id(SELECTOR_ID).pluginName(PLUGIN_NAME).namespaceId(NAMESPACE_ID)
                .sort(1).enabled(true).handle(handle).build();
        return GsonUtils.getInstance().toJson(new WebsocketData<>(ConfigGroupEnum.SELECTOR.name(), DataEventTypeEnum.UPDATE.name(), List.of(selector)));
    }

    private static String ruleUpdate(final String ruleId) {
        RuleData rule = RuleData.builder().id(ruleId).selectorId(SELECTOR_ID).pluginName(PLUGIN_NAME).namespaceId(NAMESPACE_ID).sort(1).build();
        return GsonUtils.getInstance().toJson(new WebsocketData<>(ConfigGroupEnum.RULE.name(), DataEventTypeEnum.UPDATE.name(), List.of(rule)));
    }

    private static String cachedHandle() {
        return BaseDataCache.getInstance().obtainSelectorData(PLUGIN_NAME).get(0).getHandle();
    }

    private static final class TestServer extends WebSocketServer {

        private final CountDownLatch started = new CountDownLatch(1);

        private final AtomicInteger connections = new AtomicInteger();

        private final BlockingQueue<String> applied = new LinkedBlockingQueue<>();

        private final BlockingQueue<WebsocketRuleAcknowledgement> acknowledgements = new LinkedBlockingQueue<>();

        private volatile WebSocket connection;

        private volatile String ruleAckBootId;

        private TestServer() {
            super(new InetSocketAddress("127.0.0.1", 0));
        }

        @Override
        public void onOpen(final WebSocket socket, final ClientHandshake handshake) {
            connections.incrementAndGet();
            ruleAckBootId = handshake.getFieldValue(WebsocketRuleAcknowledgement.BOOT_ID_HEADER);
            connection = socket;
        }

        @Override
        public void onClose(final WebSocket socket, final int code, final String reason, final boolean remote) {
        }

        @Override
        public void onMessage(final WebSocket socket, final String message) {
            if (message.startsWith(WebsocketSyncFrame.REQUEST_PREFIX)) {
                // an empty full synchronization ends the initial sync of this connection
                String requestId = message.substring(WebsocketSyncFrame.REQUEST_PREFIX.length());
                socket.send(GsonUtils.getInstance().toJson(new WebsocketSyncFrame(requestId, 0, null)));
            } else if (message.startsWith(WebsocketRuleAcknowledgement.RESULT_PREFIX)) {
                acknowledgements.add(GsonUtils.getInstance().fromJson(message.substring(WebsocketRuleAcknowledgement.RESULT_PREFIX.length()),
                        WebsocketRuleAcknowledgement.class));
            }
        }

        @Override
        public void onError(final WebSocket socket, final Exception exception) {
            throw new IllegalStateException(exception);
        }

        @Override
        public void onStart() {
            started.countDown();
        }
    }
}

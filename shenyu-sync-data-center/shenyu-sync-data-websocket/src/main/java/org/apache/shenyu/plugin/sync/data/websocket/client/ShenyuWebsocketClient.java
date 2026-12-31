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

import com.google.gson.JsonElement;
import com.google.gson.JsonParseException;
import com.google.gson.stream.JsonReader;
import com.google.gson.stream.JsonToken;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.constant.InstanceTypeConstants;
import org.apache.shenyu.common.constant.RunningModeConstants;
import org.apache.shenyu.common.dto.NamespaceConfigRevision;
import org.apache.shenyu.common.dto.WebsocketData;
import org.apache.shenyu.common.dto.WebsocketRuleAcknowledgement;
import org.apache.shenyu.common.dto.WebsocketSyncFrame;
import org.apache.shenyu.common.dto.WebsocketSyncFrameV2;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.enums.RunningModeEnum;
import org.apache.shenyu.common.timer.AbstractRoundTask;
import org.apache.shenyu.common.timer.TaskEntity;
import org.apache.shenyu.common.timer.Timer;
import org.apache.shenyu.common.timer.TimerTask;
import org.apache.shenyu.common.timer.WheelTimerFactory;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.JsonUtils;
import org.apache.shenyu.common.utils.SystemInfoUtils;
import org.apache.shenyu.plugin.sync.data.websocket.handler.AbstractDataHandler.SnapshotRejection;
import org.apache.shenyu.plugin.sync.data.websocket.handler.WebsocketDataHandler;
import org.apache.shenyu.sync.data.api.AuthDataSubscriber;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Channel;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Delivery;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamDataSubscriber;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.apache.shenyu.sync.data.api.NamespaceRevisionSubscriber;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.apache.shenyu.sync.data.api.ProxySelectorDataSubscriber;
import org.apache.shenyu.sync.data.api.AiProxyApiKeyDataSubscriber;
import org.java_websocket.client.WebSocketClient;
import org.java_websocket.framing.CloseFrame;
import org.java_websocket.handshake.ServerHandshake;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import org.apache.shenyu.common.concurrent.MemorySafeTaskQueue;
import org.apache.shenyu.common.concurrent.ShenyuThreadFactory;
import org.apache.shenyu.common.concurrent.ShenyuThreadPoolExecutor;

import java.io.IOException;
import java.io.StringReader;
import java.net.Socket;
import java.net.URI;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.UUID;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.ThreadLocalRandom;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Consumer;

/**
 * The type shenyu websocket client.
 */
public final class ShenyuWebsocketClient extends WebSocketClient {
    
    /**
     * logger.
     */
    private static final Logger LOG = LoggerFactory.getLogger(ShenyuWebsocketClient.class);

    private static final String BOOT_ID = UUID.randomUUID().toString();

    private static final int RECONNECT_EXECUTOR_CORE_POOL_SIZE = 1;

    private static final int RECONNECT_EXECUTOR_MAX_POOL_SIZE = 8;

    private static final long RECONNECT_EXECUTOR_KEEP_ALIVE_MS = TimeUnit.SECONDS.toMillis(60);

    private static final ExecutorService RECONNECT_EXECUTOR = new ShenyuThreadPoolExecutor(
            RECONNECT_EXECUTOR_CORE_POOL_SIZE,
            RECONNECT_EXECUTOR_MAX_POOL_SIZE,
            RECONNECT_EXECUTOR_KEEP_ALIVE_MS,
            TimeUnit.MILLISECONDS,
            new MemorySafeTaskQueue<>(Constants.THE_256_MB),
            ShenyuThreadFactory.create("websocket-reconnect", true),
            new ThreadPoolExecutor.AbortPolicy());

    private static final long MIN_RECONNECT_BACKOFF_MS = TimeUnit.SECONDS.toMillis(1);

    private static final long MAX_RECONNECT_BACKOFF_MS = TimeUnit.SECONDS.toMillis(60);

    private static final long RECONNECT_TIMEOUT_MS = TimeUnit.SECONDS.toMillis(10);

    private static final int MAX_RECONNECT_FAILURES = 10;

    private static final int MAX_CONSECUTIVE_SYNC_FAILURES = 3;

    private volatile Object acknowledgementConnection;

    private volatile boolean alreadySync = Boolean.FALSE;

    private final Channel channel;

    private InitialSyncState initialSyncState;

    private volatile long nextSyncRetryAt;


    private final WebsocketDataHandler websocketDataHandler;

    private NamespaceRevisionSubscriber revisionSubscriber;

    private String revisionTarget;

    private final Timer timer;

    private TimerTask timerTask;

    private volatile String runningMode;

    private volatile String masterUrl;

    private volatile boolean isConnectedToMaster;

    private final String namespaceId;

    private final AtomicBoolean manuallyClosed = new AtomicBoolean(false);

    private final AtomicBoolean reconnecting = new AtomicBoolean(false);

    private final AtomicInteger consecutiveSyncFailures = new AtomicInteger(0);

    private volatile long lastReconnectAttemptTime;

    private final AtomicInteger reconnectBackoff = new AtomicInteger(0);

    private volatile Thread reconnectThread;

    private volatile TimerTask reconnectTimeout;

    private final Consumer<ShenyuWebsocketClient> onMasterLostCallback;

    /**
     * Instantiates a new shenyu websocket client.
     *
     * @param serverUri the server uri
     * @param pluginDataSubscriber the plugin data subscriber
     * @param metaDataSubscribers the meta data subscribers
     * @param authDataSubscribers the auth data subscribers
     * @param proxySelectorDataSubscribers proxySelectorDataSubscribers,
     * @param discoveryUpstreamDataSubscribers discoveryUpstreamDataSubscribers,
     */
    public ShenyuWebsocketClient(final URI serverUri,
                                 final PluginDataSubscriber pluginDataSubscriber,
                                 final List<MetaDataSubscriber> metaDataSubscribers,
                                 final List<AuthDataSubscriber> authDataSubscribers,
                                 final List<ProxySelectorDataSubscriber> proxySelectorDataSubscribers,
                                 final List<DiscoveryUpstreamDataSubscriber> discoveryUpstreamDataSubscribers,
                                 final List<AiProxyApiKeyDataSubscriber> aiProxyApiKeyDataSubscribers,
                                 final String namespaceId,
                                 final Integer port
    ) {
        super(serverUri);
        channel = ConfigLifecycleRecorder.of(pluginDataSubscriber).channel(true);
        this.onMasterLostCallback = null;
        this.namespaceId = namespaceId;
        this.addHeader(Constants.SHENYU_NAMESPACE_ID, namespaceId);
        this.addHeader(Constants.CLIENT_PORT_NAME, String.valueOf(port));
        this.addHeader(WebsocketRuleAcknowledgement.BOOT_ID_HEADER, BOOT_ID);
        this.websocketDataHandler = new WebsocketDataHandler(
                pluginDataSubscriber,
                metaDataSubscribers,
                authDataSubscribers,
                proxySelectorDataSubscribers,
                discoveryUpstreamDataSubscribers,
                aiProxyApiKeyDataSubscribers
        );
        this.timer = WheelTimerFactory.getSharedTimer();
        this.connection();
    }
    
    /**
     * Instantiates a new shenyu websocket client.
     *
     * @param serverUri the server uri
     * @param headers the headers
     * @param pluginDataSubscriber the plugin data subscriber
     * @param metaDataSubscribers the meta data subscribers
     * @param authDataSubscribers the auth data subscribers
     * @param proxySelectorDataSubscribers proxySelectorDataSubscribers,
     * @param discoveryUpstreamDataSubscribers discoveryUpstreamDataSubscribers,
     */
    public ShenyuWebsocketClient(final URI serverUri,
                                 final Map<String, String> headers,
                                 final PluginDataSubscriber pluginDataSubscriber,
                                 final List<MetaDataSubscriber> metaDataSubscribers,
                                 final List<AuthDataSubscriber> authDataSubscribers,
                                 final List<ProxySelectorDataSubscriber> proxySelectorDataSubscribers,
                                 final List<DiscoveryUpstreamDataSubscriber> discoveryUpstreamDataSubscribers,
                                 final List<AiProxyApiKeyDataSubscriber> aiProxyApiKeyDataSubscribers,
                                 final String namespaceId,
                                 final Integer port) {
        this(serverUri, headers, pluginDataSubscriber, metaDataSubscribers, authDataSubscribers,
                proxySelectorDataSubscribers, discoveryUpstreamDataSubscribers, aiProxyApiKeyDataSubscribers,
                namespaceId, port, null);
    }

    /**
     * Create a client with an optional startup readiness latch.
     * @param serverUri server URI
     * @param headers headers
     * @param pluginDataSubscriber plugin subscriber
     * @param metaDataSubscribers metadata subscribers
     * @param authDataSubscribers authorization subscribers
     * @param proxySelectorDataSubscribers proxy selector subscribers
     * @param discoveryUpstreamDataSubscribers discovery subscribers
     * @param aiProxyApiKeyDataSubscribers API key subscribers
     * @param namespaceId namespace
     * @param port gateway port
     * @param initialSyncReady startup latch, null for the legacy protocol
     */
    public ShenyuWebsocketClient(final URI serverUri,
                                 final Map<String, String> headers,
                                 final PluginDataSubscriber pluginDataSubscriber,
                                 final List<MetaDataSubscriber> metaDataSubscribers,
                                 final List<AuthDataSubscriber> authDataSubscribers,
                                 final List<ProxySelectorDataSubscriber> proxySelectorDataSubscribers,
                                 final List<DiscoveryUpstreamDataSubscriber> discoveryUpstreamDataSubscribers,
                                 final List<AiProxyApiKeyDataSubscriber> aiProxyApiKeyDataSubscribers,
                                 final String namespaceId,
                                 final Integer port,
                                 final AtomicBoolean initialSyncReady) {
        this(serverUri, headers, pluginDataSubscriber, metaDataSubscribers, authDataSubscribers,
                proxySelectorDataSubscribers, discoveryUpstreamDataSubscribers, aiProxyApiKeyDataSubscribers,
                namespaceId, port, initialSyncReady, null);
    }

    /**
     * Create a client with an optional startup readiness latch and master lost callback.
     * @param serverUri server URI
     * @param headers headers
     * @param pluginDataSubscriber plugin subscriber
     * @param metaDataSubscribers metadata subscribers
     * @param authDataSubscribers authorization subscribers
     * @param proxySelectorDataSubscribers proxy selector subscribers
     * @param discoveryUpstreamDataSubscribers discovery subscribers
     * @param aiProxyApiKeyDataSubscribers API key subscribers
     * @param namespaceId namespace
     * @param port gateway port
     * @param initialSyncReady startup latch, null for the legacy protocol
     * @param onMasterLostCallback callback invoked when connection to master is lost
     */
    public ShenyuWebsocketClient(final URI serverUri,
                                 final Map<String, String> headers,
                                 final PluginDataSubscriber pluginDataSubscriber,
                                 final List<MetaDataSubscriber> metaDataSubscribers,
                                 final List<AuthDataSubscriber> authDataSubscribers,
                                 final List<ProxySelectorDataSubscriber> proxySelectorDataSubscribers,
                                 final List<DiscoveryUpstreamDataSubscriber> discoveryUpstreamDataSubscribers,
                                 final List<AiProxyApiKeyDataSubscriber> aiProxyApiKeyDataSubscribers,
                                 final String namespaceId,
                                 final Integer port,
                                 final AtomicBoolean initialSyncReady,
                                 final Consumer<ShenyuWebsocketClient> onMasterLostCallback) {
        super(serverUri, headers);
        channel = ConfigLifecycleRecorder.of(pluginDataSubscriber).channel(true);
        this.revisionTarget = Objects.isNull(headers) ? null : headers.get(NamespaceConfigRevision.TARGET_HEADER);
        if (Objects.nonNull(revisionTarget)) {
            this.revisionSubscriber = (NamespaceRevisionSubscriber) pluginDataSubscriber;
        }
        if (Objects.nonNull(initialSyncReady)) {
            this.initialSyncState = new InitialSyncState(initialSyncReady, this::resetSyncFailures, channel);
        }
        this.namespaceId = namespaceId;
        this.onMasterLostCallback = onMasterLostCallback;
        LOG.info("shenyu bootstrap websocket namespaceId: {}", namespaceId);
        this.addHeader(Constants.SHENYU_NAMESPACE_ID, namespaceId);
        this.addHeader(Constants.CLIENT_PORT_NAME, String.valueOf(port));
        this.addHeader(WebsocketRuleAcknowledgement.BOOT_ID_HEADER, BOOT_ID);
        this.websocketDataHandler = new WebsocketDataHandler(
                pluginDataSubscriber,
                metaDataSubscribers,
                authDataSubscribers,
                proxySelectorDataSubscribers,
                discoveryUpstreamDataSubscribers,
                aiProxyApiKeyDataSubscribers
        );
        this.timer = WheelTimerFactory.getSharedTimer();
        this.connection();
    }
    
    private void connection() {
        if (Objects.nonNull(initialSyncState)) {
            // Management endpoints must start even when Admin is unavailable.
            this.connect();
        } else {
            this.connectBlocking();
        }
        this.timer.add(timerTask = new AbstractRoundTask(null, TimeUnit.SECONDS.toMillis(10)) {
            @Override
            public void doRun(final String key, final TimerTask timerTask) {
                healthCheck();
            }
        });
    }
    
    @Override
    public boolean connectBlocking() {
        boolean success = false;
        try {
            // Java-WebSocket 1.5.0 calls this override even after an interrupted reset().
            if (Thread.currentThread() == reconnectThread) {
                if (manuallyClosed.get() || Thread.currentThread().isInterrupted() || Objects.isNull(reconnectTimeout)) {
                    return false;
                }
                success = super.connectBlocking(RECONNECT_TIMEOUT_MS, TimeUnit.MILLISECONDS);
            } else {
                success = super.connectBlocking();
            }
        } catch (InterruptedException exception) {
            Thread.currentThread().interrupt();
        } catch (Exception exception) {
            LOG.error("websocket connection server[{}] is error.....[{}]", this.getURI().toString(), exception.getMessage());
        }
        if (success) {
            LOG.info("websocket connection server[{}] is successful.....", this.getURI().toString());
        } else {
            LOG.warn("websocket connection server[{}] is error.....", this.getURI().toString());
        }
        return success;
    }
    
    @Override
    public void onOpen(final ServerHandshake serverHandshake) {
        runningMode = null;
        masterUrl = null;
        isConnectedToMaster = false;
        diagnostics().signal(Signal.OPEN, consecutiveSyncFailures.get());
        websocketDataHandler.resetApplications();
        LOG.info("websocket connection server[{}] is opened, sending sync msg", this.getURI().toString());
        send(DataEventTypeEnum.RUNNING_MODE.name());
        acknowledgementConnection = new Object();
        if (Objects.nonNull(revisionSubscriber)) {
            send(NamespaceConfigRevision.EVENT_TYPE);
        }
        if (!alreadySync) {
            if (Objects.nonNull(initialSyncState)) {
                send(WebsocketSyncFrame.STRUCTURED_SYNC_CAPABILITY);
                send(WebsocketSyncFrame.REQUEST_PREFIX + initialSyncState.begin());
            } else {
                diagnostics().signal(Signal.LEGACY, 0);
                send(DataEventTypeEnum.MYSELF.name());
            }
            alreadySync = true;
        }
    }
    
    @Override
    public void onMessage(final String result) {
        final String eventType;
        try {
            eventType = readStringField(result, RunningModeConstants.EVENT_TYPE);
        } catch (RuntimeException ex) {
            diagnostics().signal(Signal.PARSE_ERROR, 0);
            LOG.warn("Ignoring unparseable websocket frame from server[{}]", this.getURI());
            return;
        }
        try {
            if (NamespaceConfigRevision.EVENT_TYPE.equals(eventType)) {
                applyAssignedRevision(result);
                return;
            }
            if (Objects.equals(WebsocketSyncFrameV2.EVENT_TYPE, eventType) && Objects.nonNull(initialSyncState)) {
                initialSyncState.accept(GsonUtils.getInstance().fromJson(result, WebsocketSyncFrameV2.class),
                        payload -> handleResult(result, payload));
            } else if (Objects.equals(WebsocketSyncFrame.EVENT_TYPE, eventType) && Objects.nonNull(initialSyncState)) {
                initialSyncState.accept(GsonUtils.getInstance().fromJson(result, WebsocketSyncFrame.class), this::handleResult);
            } else if (Objects.equals(DataEventTypeEnum.RUNNING_MODE.name(), eventType)) {
                final Map<String, Object> jsonToMap = JsonUtils.jsonToMap(result);
                boolean wasMaster = this.isConnectedToMaster;
                String mode = String.valueOf(jsonToMap.get(RunningModeConstants.RUNNING_MODE));
                if (!Objects.equals(RunningModeEnum.STANDALONE.name(), mode)) {
                    this.masterUrl = String.valueOf(jsonToMap.get(RunningModeConstants.MASTER_URL));
                    this.isConnectedToMaster = Boolean.TRUE.equals(jsonToMap.get(RunningModeConstants.IS_MASTER));
                    if (wasMaster && !this.isConnectedToMaster && !this.manuallyClosed.get() && Objects.nonNull(onMasterLostCallback)) {
                        onMasterLostCallback.accept(this);
                    }
                }
                this.runningMode = mode;
            } else if (Objects.nonNull(initialSyncState)) {
                initialSyncState.applyIncremental(() -> handleResult(result));
            } else {
                handleResult(result);
            }
        } catch (RuntimeException ex) {
            if (ex instanceof JsonParseException) {
                diagnostics().signal(Signal.PARSE_ERROR, 0);
            }
            if (Objects.nonNull(initialSyncState)) {
                initialSyncState.invalidate();
            }
            LOG.warn("Failed to handle websocket frame from server[{}]", this.getURI(), ex);
        }
    }

    private void applyAssignedRevision(final String frame) {
        if (Objects.isNull(revisionSubscriber)) {
            return;
        }
        try {
            if (revisionTarget.equals(readStringField(frame, "target"))) {
                revisionSubscriber.applyNamespaceRevision(GsonUtils.getInstance().fromJson(frame, NamespaceConfigRevision.class));
            }
        } catch (RuntimeException ex) {
            // A rejected assignment leaves the active revision and the independent raw sync attempt intact.
            LOG.warn("Rejected namespace revision from server[{}]", this.getURI(), ex);
        }
    }

    /**
     * Read a string envelope field without materializing the payload as a tree.
     *
     * @param result the complete frame
     * @param field the field to read
     * @return the field value, or null when the frame does not carry a string value
     */
    private static String readStringField(final String result, final String field) {
        try (JsonReader reader = new JsonReader(new StringReader(result))) {
            reader.beginObject();
            while (reader.hasNext()) {
                String name = reader.nextName();
                if (field.equals(name)) {
                    return reader.peek() == JsonToken.STRING ? reader.nextString() : null;
                }
                reader.skipValue();
            }
            return null;
        } catch (IOException ex) {
            throw new IllegalStateException("unparseable websocket frame", ex);
        }
    }

    @Override
    public void onClose(final int i, final String s, final boolean b) {
        acknowledgementConnection = null;
        boolean wasMaster = this.isConnectedToMaster;
        this.isConnectedToMaster = false;
        this.close();
        if (wasMaster && !this.manuallyClosed.get() && Objects.nonNull(onMasterLostCallback)) {
            onMasterLostCallback.accept(this);
        }
    }
    
    @Override
    public void onError(final Exception e) {
        if (e instanceof InterruptedException && Thread.currentThread() == reconnectThread) {
            // reset() reports an interrupted close through onError and then proceeds to connectBlocking().
            Thread.currentThread().interrupt();
            return;
        }
        LOG.error("websocket server[{}] is error.....", getURI(), e);
    }
    
    @Override
    public void close() {
        diagnostics().signal(Signal.DISCONNECTED, 0);
        if (Objects.nonNull(initialSyncState)) {
            initialSyncState.invalidate();
        }
        alreadySync = false;
        if (this.isOpen()) {
            super.close();
        }
    }
    
    /**
     * Now close.
     * now close. will cancel the task execution.
     */
    public void nowClose() {
        this.manuallyClosed.set(true);
        if (Objects.nonNull(timerTask)) {
            timerTask.cancel();
        }
        synchronized (reconnecting) {
            if (Objects.nonNull(reconnectThread)) {
                reconnectThread.interrupt();
            }
        }
        this.close();
    }
    
    private void healthCheck() {
        try {
            if (this.manuallyClosed.get()) {
                return;
            }
            if (nextSyncRetryAt != 0) {
                if (System.nanoTime() - nextSyncRetryAt < 0) {
                    return;
                }
                nextSyncRetryAt = 0;
                close();
                return;
            }
            if (Objects.nonNull(initialSyncState) && this.isOpen() && initialSyncState.needsReconnect()) {
                close();
                return;
            }
            if (!this.isOpen()) {
                if (this.reconnecting.compareAndSet(false, true)) {
                    RECONNECT_EXECUTOR.submit(this::doReconnect);
                }
            } else {
                this.reconnectBackoff.set(0);
                this.sendPing();
                send(getInstanceInfo());
                if (!Objects.equals(RunningModeEnum.STANDALONE.name(), runningMode)) {
                    send(DataEventTypeEnum.RUNNING_MODE.name());
                }
                LOG.debug("websocket send to [{}] ping message successful", this.getURI());
            }
        } catch (Exception e) {
            LOG.error("websocket connect is error :{}", e.getMessage());
        }
    }

    private void doReconnect() {
        this.reconnectThread = Thread.currentThread();
        try {
            if (this.manuallyClosed.get()) {
                return;
            }
            long backoff = calculateBackoff();
            long since = System.currentTimeMillis() - lastReconnectAttemptTime;
            long waitMs = backoff - since;
            if (waitMs > 0) {
                Thread.sleep(waitMs);
            }
            if (!manuallyClosed.get()) {
                reconnectWithTimeout();
            }
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
        } catch (Exception e) {
            LOG.error("websocket reconnect server[{}] error", this.getURI(), e);
        } finally {
            synchronized (reconnecting) {
                this.reconnectThread = null;
                this.reconnecting.set(false);
            }
            if (this.manuallyClosed.get()) {
                this.close();
            }
        }
    }

    private void reconnectWithTimeout() {
        // reset() also waits for the previous connection's close latch, before the timed connect starts.
        TimerTask timeout = new TimerTask(RECONNECT_TIMEOUT_MS) {
            @Override
            public void run(final TaskEntity taskEntity) {
                synchronized (reconnecting) {
                    // A cancelled callback may already be queued, and the worker may have been reused.
                    if (reconnectTimeout == this && !isOpen()) {
                        reconnectTimeout = null;
                        reconnectThread.interrupt();
                    }
                }
            }
        };
        reconnectTimeout = timeout;
        boolean connected = false;
        try {
            timer.add(timeout);
            connected = reconnectBlocking();
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
        } finally {
            final boolean timedOut;
            synchronized (reconnecting) {
                timedOut = Objects.isNull(reconnectTimeout);
                reconnectTimeout = null;
            }
            timeout.cancel();
            lastReconnectAttemptTime = System.currentTimeMillis();
            if (timedOut) {
                // Consume only the timeout interrupt before returning the worker to the executor.
                Thread.interrupted();
                LOG.warn("websocket reconnect server[{}] timed out", getURI());
            }
            if (!connected) {
                reconnectBackoff.updateAndGet(failures -> Math.min(failures + 1, MAX_RECONNECT_FAILURES));
                closeReconnectAttempt();
            }
        }
    }

    private void closeReconnectAttempt() {
        // close() only handles open sessions. A stalled handshake can still have a blocked socket reader.
        Socket socket = getSocket();
        if (Objects.nonNull(socket)) {
            try {
                socket.close();
            } catch (IOException exception) {
                LOG.warn("Failed to close websocket socket for [{}]", getURI(), exception);
            }
        }
        closeConnection(CloseFrame.ABNORMAL_CLOSE, "reconnect failed");
    }

    private long calculateBackoff() {
        int failures = reconnectBackoff.get();
        if (failures <= 0) {
            return 0;
        }
        long base = Math.min(
                MIN_RECONNECT_BACKOFF_MS * (1L << Math.min(failures - 1, MAX_RECONNECT_FAILURES)),
                MAX_RECONNECT_BACKOFF_MS);
        return base + (long) (base * 0.5 * ThreadLocalRandom.current().nextDouble());
    }

    private String getInstanceInfo() {
        // Combine instance and host information
        Map<String, Object> combinedInfo = Map.of(
                InstanceTypeConstants.BOOTSTRAP_INSTANCE_INFO, SystemInfoUtils.getSystemInfo()
        );

        return GsonUtils.getInstance().toJson(combinedInfo);
    }

    /**
     * handle admin message.
     *
     * @param result result
     */
    private void handleResult(final String result) {
        handleResult(result, result);
    }

    /**
     * handle an admin message whose payload is already available as text.
     *
     * @param wire the complete frame, used for logging
     * @param payload the configuration message
     */
    private void handleResult(final String wire, final String payload) {
        WebsocketData<?> websocketData;
        try {
            websocketData = GsonUtils.getInstance().fromJson(payload, WebsocketData.class);
        } catch (RuntimeException ex) {
            // a frame that cannot be interpreted as a config message is a protocol-shape
            // mismatch, not a recoverable config change: ignore it like the previous
            // behavior instead of dropping the connection
            diagnostics().signal(Signal.PARSE_ERROR, 0);
            LOG.warn("Failed to parse websocket message from server[{}], the message will be ignored", this.getURI(), ex);
            return;
        }
        applyConfig(wire, websocketData);
    }

    /**
     * handle an admin message whose payload is already parsed, avoiding a re-encode.
     *
     * @param wire the complete frame, used for logging
     * @param payload the structured configuration message
     */
    private void handleResult(final String wire, final JsonElement payload) {
        LOG.debug("server [{}] handleResult(structured payload)", this.getURI());
        WebsocketData<?> websocketData;
        try {
            websocketData = GsonUtils.getGson().fromJson(payload, WebsocketData.class);
        } catch (RuntimeException ex) {
            diagnostics().signal(Signal.PARSE_ERROR, 0);
            LOG.warn("Failed to parse websocket message from server[{}], the message will be ignored", this.getURI(), ex);
            return;
        }
        applyConfig(wire, websocketData);
    }

    private void applyConfig(final String wire, final WebsocketData<?> websocketData) {
        if (LOG.isInfoEnabled()) {
            LOG.info("server [{}] received config message: groupType: {}, eventType: {}, namespaceId: {}, size: {} bytes",
                    this.getURI(), websocketData.getGroupType(), websocketData.getEventType(),
                    websocketData.getNamespaceId(), utf8ByteLength(wire));
        }
        ConfigGroupEnum groupEnum;
        String eventType;
        DataEventTypeEnum event;
        String json;
        try {
            groupEnum = ConfigGroupEnum.acquireByName(websocketData.getGroupType());
            eventType = websocketData.getEventType();
            event = DataEventTypeEnum.acquireByName(eventType);
            json = GsonUtils.getInstance().toJson(websocketData.getData());
        } catch (RuntimeException ex) {
            diagnostics().signal(Signal.UNKNOWN_GROUP_OR_EVENT, 0);
            LOG.warn("Failed to resolve websocket message group from server[{}], the message will be ignored", this.getURI(), ex);
            return;
        }
        try (Delivery delivery = diagnostics().begin(groupEnum, event, websocketData.isFullSnapshot())) {
            dispatch(websocketData, groupEnum, event, json, delivery);
        } catch (RuntimeException ex) {
            // Publish the failure before recovery can disconnect this generation.
            if (org.apache.shenyu.common.utils.InitialSyncApplication.isActive()) {
                diagnostics().signal(Signal.APPLICATION_FAILED, 0);
            }
            handleSyncFailure(ex, groupEnum.name(), eventType);
            if (org.apache.shenyu.common.utils.InitialSyncApplication.isActive()) {
                throw ex;
            }
        }
    }

    private void dispatch(final WebsocketData<?> websocketData, final ConfigGroupEnum groupEnum, final DataEventTypeEnum event,
                          final String json, final Delivery delivery) {
        String eventType = websocketData.getEventType();
        if (groupEnum == ConfigGroupEnum.PLUGIN && Objects.nonNull(namespaceId) && Objects.nonNull(websocketData.getNamespaceId())
                && !namespaceId.equals(websocketData.getNamespaceId())) {
            delivery.signal(Signal.NAMESPACE_MISMATCH, 0);
            throw new IllegalArgumentException("Plugin frame namespace does not match the connection");
        }
        try {
            if (websocketData.isFullSnapshot()) {
                if (!DataEventTypeEnum.REFRESH.name().equals(eventType) && !DataEventTypeEnum.MYSELF.name().equals(eventType)) {
                    throw new IllegalArgumentException("Snapshot requires a refresh event");
                }
                websocketDataHandler.snapshot(groupEnum, json, websocketData.getNamespaceId(), namespaceId);
            } else if (groupEnum == ConfigGroupEnum.RULE && event == DataEventTypeEnum.UPDATE && Objects.nonNull(websocketData.getRuleUpdateId())) {
                applyTrackedRuleUpdate(json, eventType, websocketData.getRuleUpdateId(), delivery);
            } else if (delivery == Delivery.NONE) {
                websocketDataHandler.executor(groupEnum, json, eventType, namespaceId);
            } else {
                websocketDataHandler.executor(groupEnum, json, eventType, namespaceId, delivery);
            }
            // Individual payloads, including legacy MYSELF and standalone snapshots,
            // cannot prove that the complete sync cycle succeeded. Only the framed
            // completion callback may reset the failure budget and cooldown.
        } catch (RuntimeException ex) {
            delivery.signal(failureSignal(websocketData, event, ex), 0);
            throw ex;
        }
    }

    private void applyTrackedRuleUpdate(final String json, final String eventType, final String updateId, final Delivery delivery) {
        Object connection = acknowledgementConnection;
        try {
            websocketDataHandler.applyIncremental(ConfigGroupEnum.RULE, json, eventType, namespaceId, delivery)
                    .whenComplete((applied, failure) -> acknowledgeRuleUpdate(connection, updateId, Boolean.TRUE.equals(applied)));
        } catch (RuntimeException ex) {
            acknowledgeRuleUpdate(connection, updateId, false);
            throw ex;
        }
    }

    private void acknowledgeRuleUpdate(final Object connection, final String updateId, final boolean applied) {
        if (Objects.nonNull(connection) && connection == acknowledgementConnection && isOpen()) {
            try {
                send(WebsocketRuleAcknowledgement.RESULT_PREFIX
                        + GsonUtils.getInstance().toJson(new WebsocketRuleAcknowledgement(updateId, applied)));
            } catch (RuntimeException ex) {
                LOG.debug("Unable to send rule application result on the current connection", ex);
            }
        }
    }

    private Channel diagnostics() {
        return Objects.requireNonNullElse(channel, Channel.NONE);
    }

    private Signal failureSignal(final WebsocketData<?> data, final DataEventTypeEnum event, final RuntimeException error) {
        if (!data.isFullSnapshot()) {
            return Signal.FAILED;
        }
        if (event != DataEventTypeEnum.REFRESH && event != DataEventTypeEnum.MYSELF) {
            return Signal.SNAPSHOT_EVENT_MISMATCH;
        }
        return error instanceof SnapshotRejection rejection ? rejection.reason() : Signal.FAILED;
    }

    private void resetSyncFailures() {
        consecutiveSyncFailures.set(0);
        diagnostics().signal(Signal.CONSECUTIVE_FAILURES, 0);
        nextSyncRetryAt = 0;
    }

    /**
     * Compute the UTF-8 encoded byte length of a string without allocating a message-sized byte array.
     * Mirrors {@code value.getBytes(StandardCharsets.UTF_8).length}, including the single-byte {@code '?'}
     * replacement of unpaired surrogates, so the logged size stays an honest UTF-8 byte count while avoiding
     * a full-payload allocation on every received frame. {@code String.length()} is not used because it counts
     * UTF-16 code units, not UTF-8 bytes.
     *
     * @param value the string to measure
     * @return the number of bytes the value occupies when encoded as UTF-8
     */
    static int utf8ByteLength(final String value) {
        if (Objects.isNull(value)) {
            return 0;
        }
        int bytes = 0;
        int i = 0;
        final int length = value.length();
        while (i < length) {
            final char c = value.charAt(i);
            if (c <= 0x7F) {
                bytes++;
                i++;
            } else if (c <= 0x7FF) {
                bytes += 2;
                i++;
            } else if (Character.isHighSurrogate(c) && i + 1 < length && Character.isLowSurrogate(value.charAt(i + 1))) {
                bytes += 4;
                i += 2;
            } else if (Character.isSurrogate(c)) {
                // an unpaired surrogate is encoded as a single replacement byte, matching getBytes(UTF_8)
                bytes++;
                i++;
            } else {
                bytes += 3;
                i++;
            }
        }
        return bytes;
    }

    /**
     * Recover failed configuration application without abandoning the timer.
     * @param ex application failure
     * @param groupType configuration group
     * @param eventType event type
     */
    private void handleSyncFailure(final RuntimeException ex, final String groupType, final String eventType) {
        int failures = consecutiveSyncFailures.updateAndGet(value -> Math.min(value + 1, MAX_CONSECUTIVE_SYNC_FAILURES));
        diagnostics().signal(Signal.CONSECUTIVE_FAILURES, failures);
        if (failures >= MAX_CONSECUTIVE_SYNC_FAILURES) {
            if (nextSyncRetryAt == 0) {
                nextSyncRetryAt = System.nanoTime() + MAX_RECONNECT_BACKOFF_MS * 1_000_000L;
            }
            LOG.warn("websocket sync failed, group={}, eventType={}; full resync scheduled after backoff", groupType, eventType, ex);
            return;
        }
        LOG.warn("websocket sync failed, group={}, eventType={}, consecutiveFailures={}; reconnecting for full resync",
                groupType, eventType, failures, ex);
        this.close();
    }

    /**
     * Gets the master url.
     *
     * @return the master url
     */
    public String getMasterUrl() {
        return masterUrl;
    }
    
    /**
     * Gets the running mode.
     *
     * @return the running mode
     */
    public String getRunningMode() {
        return runningMode;
    }
    
    /**
     * whether connect to master.
     *
     * @return whether connect to master
     */
    public boolean isConnectedToMaster() {
        return isConnectedToMaster;
    }

    /**
     * Whether initial sync has timed out.
     *
     * @return true if timed out
     */
    public boolean isInitialSyncTimedOut() {
        return Objects.nonNull(initialSyncState) && initialSyncState.isTimedOut();
    }

    /**
     * Whether initial sync has failed.
     *
     * @return true if failed
     */
    public boolean isInitialSyncFailed() {
        return Objects.nonNull(initialSyncState) && initialSyncState.isFailed();
    }
}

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

package org.apache.shenyu.admin.listener.websocket;

import com.google.common.collect.Maps;
import com.google.common.collect.Sets;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParseException;
import org.apache.commons.collections4.MapUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.config.properties.ClusterProperties;
import org.apache.shenyu.admin.mode.cluster.service.ClusterSelectMasterService;
import org.apache.shenyu.admin.model.event.instance.InstanceInfoReportEvent;
import org.apache.shenyu.admin.service.SyncDataService;
import org.apache.shenyu.admin.service.publish.InstanceInfoReportEventPublisher;
import org.apache.shenyu.admin.spring.SpringBeanUtils;
import org.apache.shenyu.admin.utils.ThreadLocalUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.constant.InstanceTypeConstants;
import org.apache.shenyu.common.constant.RunningModeConstants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.WebsocketData;
import org.apache.shenyu.common.dto.WebsocketRuleAcknowledgement;
import org.apache.shenyu.common.dto.WebsocketSyncFrame;
import org.apache.shenyu.common.dto.WebsocketSyncFrameV2;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.RunningModeEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.JsonUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import jakarta.websocket.OnClose;
import jakarta.websocket.OnError;
import jakarta.websocket.OnMessage;
import jakarta.websocket.OnOpen;
import jakarta.websocket.SendResult;
import jakarta.websocket.Session;
import jakarta.websocket.server.ServerEndpoint;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Queue;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.CopyOnWriteArraySet;
import java.util.concurrent.Executors;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.ScheduledFuture;
import java.util.concurrent.TimeUnit;
import java.util.function.Supplier;

/**
 * The type Websocket data changed listener.
 *
 * @since 2.0.0
 */
@ServerEndpoint(value = "/websocket", configurator = WebsocketConfigurator.class)
public class WebsocketCollector {
    
    private static final Logger LOG = LoggerFactory.getLogger(WebsocketCollector.class);
    
    private static final Set<Session> SESSION_SET = new CopyOnWriteArraySet<>();
    
    private static final Map<String, Set<Session>> NAMESPACE_SESSION_MAP = Maps.newConcurrentMap();

    private static final Map<Session, SessionSendQueue> SESSION_SEND_QUEUES = Maps.newConcurrentMap();

    /**
     * Sessions that announced support for {@link WebsocketSyncFrameV2}. Cleared with the session.
     */
    private static final Set<Session> STRUCTURED_SYNC_SESSIONS = new CopyOnWriteArraySet<>();

    private static final long DEFAULT_SEND_TIMEOUT_MILLIS = 30_000L;

    private static final int DEFAULT_MAX_QUEUED_MESSAGES = 256;

    /**
     * Watchdog that detects async sends whose container callback never runs,
     * e.g. on half-open connections, and closes the session so the gateway
     * reconnects and performs a full synchronization.
     */
    private static final ScheduledExecutorService SEND_WATCHDOG = Executors.newSingleThreadScheduledExecutor(runnable -> {
        Thread thread = new Thread(runnable, "shenyu-websocket-send-watchdog");
        thread.setDaemon(true);
        return thread;
    });

    private static volatile long sendTimeoutMillis = DEFAULT_SEND_TIMEOUT_MILLIS;

    private static volatile int maxQueuedMessages = DEFAULT_MAX_QUEUED_MESSAGES;

    /**
     * Namespace captured at registration. {@code Session#isOpen()} is already false when
     * {@code @OnClose} runs, so the namespace cannot be read from the session at teardown.
     */
    private static final Map<Session, String> SESSION_NAMESPACE_IDS = Maps.newConcurrentMap();

    private static final String RULE_ACK_BOOT_ID = "ruleAckBootId";

    private static final RuleApplicationTracker RULE_APPLICATIONS = new RuleApplicationTracker();
    
    private static final String SESSION_KEY = "sessionKey";

    private static final ThreadLocal<InitialSync> INITIAL_SYNC = new ThreadLocal<>();
    
    /**
     * On open.
     *
     * @param session the session
     */
    @OnOpen
    public void onOpen(final Session session) {
        String clientIp = getClientIp(session);
        LOG.info("websocket on client[{}] open successful, maxTextMessageBufferSize: {}",
                clientIp, session.getMaxTextMessageBufferSize());
        String namespaceId = getNamespaceId(session);
        if (StringUtils.isBlank(namespaceId)) {
            throw new ShenyuException("websocket on client open failed, namespaceId is null");
        }
        SESSION_SET.add(session);
        SESSION_NAMESPACE_IDS.put(session, namespaceId);
        LOG.info("websocket on client[{}] open successful, namespaceId: {}", clientIp, namespaceId);
        NAMESPACE_SESSION_MAP.compute(namespaceId, (id, sessions) -> {
            Set<Session> registered = Objects.isNull(sessions) ? Sets.newConcurrentHashSet() : sessions;
            registered.add(session);
            return registered;
        });
    }
    
    private static String getClientIp(final Session session) {
        if (!session.isOpen()) {
            return StringUtils.EMPTY;
        }
        Map<String, Object> userProperties = session.getUserProperties();
        if (MapUtils.isEmpty(userProperties)) {
            return StringUtils.EMPTY;
        }
        
        return Optional.ofNullable(userProperties.get(WebsocketListener.CLIENT_IP_NAME))
                .map(Object::toString)
                .orElse(StringUtils.EMPTY);
    }

    private static String getClientPort(final Session session) {
        if (!session.isOpen()) {
            return StringUtils.EMPTY;
        }
        Map<String, Object> userProperties = session.getUserProperties();
        if (MapUtils.isEmpty(userProperties)) {
            return StringUtils.EMPTY;
        }

        return Optional.ofNullable(userProperties.get(Constants.CLIENT_PORT_NAME))
                .map(Object::toString)
                .orElse(StringUtils.EMPTY);
    }
    
    private static String getNamespaceId(final Session session) {
        if (!session.isOpen()) {
            LOG.warn("websocket session is closed, can not get namespaceId");
            return null;
        }
        Map<String, Object> userProperties = session.getUserProperties();
        if (MapUtils.isEmpty(userProperties)) {
            LOG.warn("websocket session userProperties is empty, can not get namespaceId");
            return null;
        }
        
        return Optional.ofNullable(userProperties.get(Constants.SHENYU_NAMESPACE_ID))
                .map(Object::toString)
                .orElse(null);
    }
    
    /**
     * On message.
     *
     * @param message the message
     * @param session the session
     */
    @OnMessage
    public void onMessage(final String message, final Session session) {
        if (message.startsWith(WebsocketRuleAcknowledgement.CAPABILITY_PREFIX)) {
            registerRuleAcknowledgements(message, session);
            return;
        }
        if (message.startsWith(WebsocketRuleAcknowledgement.RESULT_PREFIX)) {
            receiveRuleAcknowledgement(message, session);
            return;
        }
        if (WebsocketSyncFrame.STRUCTURED_SYNC_CAPABILITY.equals(message)) {
            STRUCTURED_SYNC_SESSIONS.add(session);
            return;
        }
        if (message.startsWith(WebsocketSyncFrame.REQUEST_PREFIX)) {
            initialSync(message.substring(WebsocketSyncFrame.REQUEST_PREFIX.length()), session,
                    STRUCTURED_SYNC_SESSIONS.contains(session));
            return;
        }
        if (!Objects.equals(message, DataEventTypeEnum.MYSELF.name())
                && !Objects.equals(message, DataEventTypeEnum.RUNNING_MODE.name())
                && !message.contains("bootstrapInstanceInfo")) {
            return;
        }
        if (message.contains(InstanceTypeConstants.BOOTSTRAP_INSTANCE_INFO)) {
            reportInstanceInfo(message, session);
            return;
        }
        
        if (Objects.equals(message, DataEventTypeEnum.RUNNING_MODE.name())) {
            if (LOG.isDebugEnabled()) {
                LOG.debug("websocket fetching running mode info...");
            }
            // check if this node is master
            boolean isMaster = true;
            String runningMode = RunningModeEnum.STANDALONE.name();
            String masterUrl = StringUtils.EMPTY;
            ClusterProperties clusterProperties = SpringBeanUtils.getInstance().getBean(ClusterProperties.class);
            if (clusterProperties.isEnabled()) {
                ClusterSelectMasterService clusterSelectMasterService = SpringBeanUtils.getInstance().getBean(ClusterSelectMasterService.class);
                runningMode = RunningModeEnum.CLUSTER.name();
                isMaster = clusterSelectMasterService.isMaster();
                masterUrl = clusterSelectMasterService.getMasterUrl();
            }
            Map<String, Object> map = Maps.newHashMap();
            map.put(RunningModeConstants.EVENT_TYPE, DataEventTypeEnum.RUNNING_MODE.name());
            map.put(RunningModeConstants.IS_MASTER, isMaster);
            map.put(RunningModeConstants.RUNNING_MODE, runningMode);
            map.put(RunningModeConstants.MASTER_URL, masterUrl
                    .replace("http", "ws")
                    .replace("https", "ws")
                    .concat("/websocket"));
            if (isMaster) {
                ThreadLocalUtils.put(SESSION_KEY, session);
            }
            try {
                sendMessageBySession(session, JsonUtils.toJson(map));
            } finally {
                // The thread-local session marks the request origin for MYSELF-typed sends;
                // leaving it set would divert later sends on this container thread to this
                // gateway, so clean it up exactly like the MYSELF and initial-sync paths.
                ThreadLocalUtils.remove(SESSION_KEY);
            }
            return;
        }
        
        if (Objects.equals(message, DataEventTypeEnum.MYSELF.name())) {
            try {
                ThreadLocalUtils.put(SESSION_KEY, session);
                String namespaceId = getNamespaceId(session);
                SpringBeanUtils.getInstance().getBean(SyncDataService.class).syncAllByNamespaceId(DataEventTypeEnum.MYSELF, namespaceId);
            } finally {
                ThreadLocalUtils.clear();
            }
        }
        
    }
    
    /**
     * Snapshot the namespace ids that currently have at least one registered session.
     *
     * @return the namespace ids with active sessions
     */
    public static Set<String> getActiveNamespaceIds() {
        return Set.copyOf(NAMESPACE_SESSION_MAP.keySet());
    }

    /**
     * On close.
     *
     * @param session the session
     */
    @OnClose
    public void onClose(final Session session) {
        clearSession(session);
        LOG.warn("websocket close on client[{}]", getClientIp(session));
    }
    
    /**
     * On error.
     *
     * @param session the session
     * @param error the error
     */
    @OnError
    public void onError(final Session session, final Throwable error) {
        clearSession(session);
        LOG.error("websocket collection on client[{}] error: ", getClientIp(session), error);
    }
    
    /**
     * Send.
     *
     * @param message the message
     * @param type the type
     */
    public static void send(final String message, final DataEventTypeEnum type) {
        if (StringUtils.isBlank(message)) {
            return;
        }
        
        if (DataEventTypeEnum.MYSELF == type) {
            Session session = (Session) ThreadLocalUtils.get(SESSION_KEY);
            if (Objects.nonNull(session)) {
                if (session.isOpen()) {
                    sendMessageBySession(session, message);
                } else {
                    removeSessionIndexes(session);
                }
            }
        } else {
            for (Session registered : new ArrayList<>(SESSION_SET)) {
                if (registered.isOpen()) {
                    sendMessageBySession(registered, message);
                } else {
                    removeSessionIndexes(registered);
                }
            }
        }
        
    }
    
    /**
     * Send.
     *
     * @param namespaceId the namespaceId
     * @param message the message
     * @param type the type
     */
    public static void send(final String namespaceId, final String message, final DataEventTypeEnum type) {
        if (StringUtils.isBlank(message)) {
            return;
        }
        if (StringUtils.isBlank(namespaceId)) {
            throw new ShenyuException("namespaceId can not be null");
        }
        if (LOG.isInfoEnabled()) {
            // Log bounded delivery metadata instead of reparsing, redacting and re-serializing the whole
            // payload on the publisher thread. The group/eventType/item count are already logged by the
            // publisher (WebsocketDataChangedListener); the full redacted payload stays opt-in at DEBUG.
            LOG.info("websocket send message to namespaceId: {}, eventType: {}, size: {} chars",
                    namespaceId, type, message.length());
        }
        if (LOG.isDebugEnabled()) {
            LOG.debug("websocket send message to namespaceId: {}, payload: {}", namespaceId, maskSensitive(message));
        }
        if (DataEventTypeEnum.MYSELF == type) {
            Session session = (Session) ThreadLocalUtils.get(SESSION_KEY);
            if (Objects.nonNull(session)) {
                if (session.isOpen()) {
                    sendMessageBySession(session, message);
                } else {
                    removeSessionIndexes(session);
                }
            }
        } else {
            Set<Session> sessions = NAMESPACE_SESSION_MAP.get(namespaceId);
            if (Objects.isNull(sessions) || sessions.isEmpty()) {
                return;
            }
            for (Session registered : new ArrayList<>(sessions)) {
                if (registered.isOpen()) {
                    sendMessageBySession(registered, message);
                } else {
                    removeSessionIndexes(registered);
                }
            }
        }
        
    }
    
    /**
     * Deliver the Discovery representation accepted by each connection. Serialize each
     * required variant at most once, without constructing an unused variant.
     *
     * @param namespaceId namespace identity
     * @param legacyMessage full Discovery message
     * @param compactMessage compact-v1 Discovery message
     * @param type event type
     */
    public static void sendDiscovery(final String namespaceId, final Supplier<String> legacyMessage,
                                     final Supplier<String> compactMessage, final DataEventTypeEnum type) {
        if (StringUtils.isBlank(namespaceId)) {
            throw new ShenyuException("namespaceId can not be null");
        }
        List<Session> recipients;
        if (DataEventTypeEnum.MYSELF == type) {
            Session target = (Session) ThreadLocalUtils.get(SESSION_KEY);
            recipients = Objects.isNull(target) ? Collections.emptyList() : Collections.singletonList(target);
        } else {
            recipients = new ArrayList<>(NAMESPACE_SESSION_MAP.getOrDefault(namespaceId, Collections.emptySet()));
        }
        Map<Boolean, String> messages = Maps.newHashMap();
        for (Session recipient : recipients) {
            if (!recipient.isOpen()) {
                removeSessionIndexes(recipient);
                continue;
            }
            if (!namespaceId.equals(getNamespaceId(recipient))) {
                continue;
            }
            boolean compact = Boolean.TRUE.equals(recipient.getUserProperties().get(Constants.X_SHENYU_DISCOVERY_PAYLOAD));
            String message = messages.computeIfAbsent(compact, key -> key ? compactMessage.get() : legacyMessage.get());
            sendMessageBySession(recipient, message);
        }
    }

    private void reportInstanceInfo(final String message, final Session session) {
        JsonObject infoMap;
        try {
            infoMap = GsonUtils.getInstance().fromJson(message, JsonObject.class);
        } catch (JsonParseException ex) {
            LOG.warn("Ignoring malformed bootstrap instance information frame");
            return;
        }
        if (Objects.isNull(infoMap)) {
            return;
        }
        LOG.debug("Received bootstrap instance information report");
        JsonElement information = infoMap.get(InstanceTypeConstants.BOOTSTRAP_INSTANCE_INFO);
        String instanceInfo = null;
        if (Objects.nonNull(information) && !information.isJsonNull()) {
            // Read only the outer frame; JSON-looking strings inside the object must stay strings.
            instanceInfo = information.isJsonPrimitive() && information.getAsJsonPrimitive().isString()
                    ? information.getAsString() : information.toString();
        }
        InstanceInfoReportEvent instanceInfoRegisterDTO = InstanceInfoReportEvent.builder()
                .instanceIp(getClientIp(session))
                .instancePort(getClientPort(session))
                .instanceType(InstanceTypeConstants.BOOTSTRAP_INSTANCE_TYPE)
                .instanceInfo(instanceInfo)
                .instanceState(1)
                .namespaceId(getNamespaceId(session))
                .build();
        SpringBeanUtils.getInstance().getBean(InstanceInfoReportEventPublisher.class).publish(instanceInfoRegisterDTO);
    }

    /**
     * Send a configuration message to a namespace. When the message belongs to an
     * initial synchronization requested by a structured-capable gateway, it is embedded
     * in the frame as a JSON value instead of being serialized to a string first.
     *
     * @param namespaceId the namespaceId
     * @param data the configuration message
     * @param type the type
     */
    public static void sendConfiguration(final String namespaceId, final WebsocketData<?> data,
                                         final DataEventTypeEnum type) {
        if (Objects.isNull(data)) {
            return;
        }
        Session session = (Session) ThreadLocalUtils.get(SESSION_KEY);
        if (isInitialSyncSnapshot(session)) {
            if (StringUtils.isBlank(namespaceId)) {
                throw new ShenyuException("namespaceId can not be null");
            }
            if (!session.isOpen()) {
                removeSessionIndexes(session);
                return;
            }
            LOG.info("websocket send structured message to namespaceId: {}, groupType: {}, eventType: {}",
                    namespaceId, data.getGroupType(), data.getEventType());
            sendMessageBySession(session, data);
            return;
        }
        if (DataEventTypeEnum.UPDATE == type && ConfigGroupEnum.RULE.name().equals(data.getGroupType())
                && !data.isFullSnapshot() && Objects.nonNull(data.getData())
                && data.getData().size() == 1 && data.getData().get(0) instanceof RuleData rule
                && PluginEnum.DIVIDE.getName().equals(rule.getPluginName())) {
            sendTrackedRuleUpdate(namespaceId, data, rule);
            return;
        }
        send(namespaceId, GsonUtils.getInstance().toJson(data), type);
    }

    /**
     * Query the most recent Divide rule application results on this Admin.
     *
     * @param namespaceId namespace identifier
     * @return latest observation, or null
     */
    public static RuleApplicationTracker.Snapshot latestRuleApplication(final String namespaceId) {
        return RULE_APPLICATIONS.latest(namespaceId);
    }

    private static void sendTrackedRuleUpdate(final String namespaceId, final WebsocketData<?> data, final RuleData rule) {
        List<Session> recipients = new ArrayList<>(NAMESPACE_SESSION_MAP.getOrDefault(namespaceId, Collections.emptySet()));
        recipients.stream().filter(session -> !session.isOpen()).forEach(WebsocketCollector::removeSessionIndexes);
        List<Session> openRecipients = recipients.stream().filter(Session::isOpen).toList();
        String updateId = RULE_APPLICATIONS.begin(namespaceId, rule.getId(),
                openRecipients.stream().map(WebsocketCollector::acknowledgementGateway).toList());
        String legacyMessage = GsonUtils.getInstance().toJson(data);
        WebsocketData<?> tracked = new WebsocketData<>(data.getGroupType(), data.getEventType(), data.getData());
        tracked.setRuleUpdateId(updateId);
        String trackedMessage = GsonUtils.getInstance().toJson(tracked);
        for (Session session : openRecipients) {
            sendMessageBySession(session, session.getUserProperties().containsKey(RULE_ACK_BOOT_ID) ? trackedMessage : legacyMessage);
        }
    }

    private static RuleApplicationTracker.Gateway acknowledgementGateway(final Session session) {
        String address = Objects.toString(session.getUserProperties().get(WebsocketListener.CLIENT_IP_NAME), null);
        Object port = session.getUserProperties().get(Constants.CLIENT_PORT_NAME);
        if (StringUtils.isBlank(address) || Objects.isNull(port)) {
            address = session.getId();
        } else {
            address = address + ":" + port;
        }
        return new RuleApplicationTracker.Gateway(address, (String) session.getUserProperties().get(RULE_ACK_BOOT_ID), session);
    }

    private static void registerRuleAcknowledgements(final String message, final Session session) {
        int prefixLength = WebsocketRuleAcknowledgement.CAPABILITY_PREFIX.length();
        if (message.length() != prefixLength + 36 || !SESSION_NAMESPACE_IDS.containsKey(session)) {
            return;
        }
        try {
            String bootId = UUID.fromString(message.substring(prefixLength)).toString();
            session.getUserProperties().putIfAbsent(RULE_ACK_BOOT_ID, bootId);
        } catch (IllegalArgumentException ex) {
            LOG.debug("Ignoring a malformed rule acknowledgement capability");
        }
    }

    private static void receiveRuleAcknowledgement(final String message, final Session session) {
        String namespace = SESSION_NAMESPACE_IDS.get(session);
        if (Objects.isNull(namespace) || message.length() > 256 || !session.getUserProperties().containsKey(RULE_ACK_BOOT_ID)) {
            return;
        }
        try {
            JsonObject result = GsonUtils.getInstance().fromJson(
                    message.substring(WebsocketRuleAcknowledgement.RESULT_PREFIX.length()), JsonObject.class);
            if (Objects.nonNull(result) && result.has("updateId") && result.has("applied")
                    && result.get("applied").isJsonPrimitive() && result.getAsJsonPrimitive("applied").isBoolean()) {
                RULE_APPLICATIONS.acknowledge(namespace, session, new WebsocketRuleAcknowledgement(
                        result.get("updateId").getAsString(), result.get("applied").getAsBoolean()));
            }
        } catch (RuntimeException ex) {
            LOG.debug("Ignoring a malformed rule application result");
        }
    }

    /**
     * Whether a message belongs to the initial snapshot of the session that requested it.
     * Only an active attempt on the same session qualifies: a concurrent refresh on behalf
     * of another connection keeps the legacy envelope and is not sequenced into this one.
     *
     * @param session the session the message would be sent to
     * @return true when the message is part of the requesting session's initial snapshot
     */
    private static boolean isInitialSyncSnapshot(final Session session) {
        InitialSync sync = INITIAL_SYNC.get();
        return Objects.nonNull(sync) && sync.structured && Objects.equals(sync.session, session);
    }

    private void initialSync(final String requestId, final Session session, final boolean structured) {
        try {
            UUID.fromString(requestId);
        } catch (IllegalArgumentException ex) {
            LOG.warn("Ignoring initial synchronization request with an invalid UUID");
            return;
        }
        ClusterProperties properties = SpringBeanUtils.getInstance().getBean(ClusterProperties.class);
        if (properties.isEnabled()
                && !SpringBeanUtils.getInstance().getBean(ClusterSelectMasterService.class).isMaster()) {
            return;
        }
        InitialSync sync = new InitialSync(session, requestId, structured);
        try {
            INITIAL_SYNC.set(sync);
            ThreadLocalUtils.put(SESSION_KEY, session);
            boolean success = SpringBeanUtils.getInstance().getBean(SyncDataService.class)
                    .syncAllByNamespaceId(DataEventTypeEnum.MYSELF, getNamespaceId(session));
            if (success && (!properties.isEnabled()
                    || SpringBeanUtils.getInstance().getBean(ClusterSelectMasterService.class).isMaster())) {
                SESSION_SEND_QUEUES.computeIfAbsent(session, SessionSendQueue::new)
                        .send(completionFrame(sync));
            }
        } finally {
            INITIAL_SYNC.remove();
            ThreadLocalUtils.clear();
        }
    }

    private static String completionFrame(final InitialSync sync) {
        if (sync.structured) {
            return GsonUtils.getInstance().toJson(new WebsocketSyncFrameV2(sync.requestId, sync.sequence, null));
        }
        return GsonUtils.getInstance().toJson(new WebsocketSyncFrame(sync.requestId, sync.sequence, null));
    }

    private static void sendMessageBySession(final Session session, final String message) {
        InitialSync sync = INITIAL_SYNC.get();
        if (Objects.nonNull(sync) && sync.session == session) {
            SESSION_SEND_QUEUES.computeIfAbsent(session, SessionSendQueue::new)
                    .send(GsonUtils.getInstance().toJson(new WebsocketSyncFrame(sync.requestId, sync.sequence++, message)));
        } else {
            SESSION_SEND_QUEUES.computeIfAbsent(session, SessionSendQueue::new).send(message);
        }
    }

    private static void sendMessageBySession(final Session session, final WebsocketData<?> data) {
        if (isInitialSyncSnapshot(session)) {
            InitialSync sync = INITIAL_SYNC.get();
            SESSION_SEND_QUEUES.computeIfAbsent(session, SessionSendQueue::new)
                    .send(GsonUtils.getInstance().toJson(new WebsocketSyncFrameV2(
                            sync.requestId, sync.sequence++, GsonUtils.getGson().toJsonTree(data))));
            return;
        }
        sendMessageBySession(session, GsonUtils.getInstance().toJson(data));
    }

    private static void removeSessionSendQueue(final Session session) {
        SessionSendQueue sendQueue = SESSION_SEND_QUEUES.remove(session);
        if (Objects.nonNull(sendQueue)) {
            sendQueue.close();
        }
    }
    
    private static void clearSession(final Session session) {
        removeSessionIndexes(session);
        ThreadLocalUtils.clear();
    }

    private static void removeSessionIndexes(final Session session) {
        SESSION_SET.remove(session);
        STRUCTURED_SYNC_SESSIONS.remove(session);
        removeSessionSendQueue(session);
        String namespaceId = SESSION_NAMESPACE_IDS.remove(session);
        if (StringUtils.isNotBlank(namespaceId)) {
            RULE_APPLICATIONS.disconnected(namespaceId, acknowledgementGateway(session));
            NAMESPACE_SESSION_MAP.compute(namespaceId, (id, sessions) -> {
                if (Objects.isNull(sessions)) {
                    return null;
                }
                sessions.remove(session);
                return sessions.isEmpty() ? null : sessions;
            });
        }
    }
    
    private static String maskSensitive(final String json) {
        if (Objects.isNull(json)) {
            return null;
        }
        try {
            Map<String, Object> map = JsonUtils.jsonToMap(json);
            if (Objects.nonNull(map)) {
                redactSensitive(map);
                return JsonUtils.toJson(map);
            }
            return "[unparseable websocket payload]";
        } catch (Exception e) {
            return "[unparseable websocket payload]";
        }
    }

    private static void redactSensitive(final Object value) {
        if (value instanceof Map) {
            Map<?, ?> map = (Map<?, ?>) value;
            for (Map.Entry<?, ?> entry : map.entrySet()) {
                if (entry.getKey() instanceof String
                        && ("apiKey".equals(entry.getKey()) || "realApiKey".equals(entry.getKey())
                        || "proxyApiKey".equals(entry.getKey()))) {
                    ((Map<Object, Object>) map).put(entry.getKey(), "******");
                } else {
                    redactSensitive(entry.getValue());
                }
            }
        } else if (value instanceof List) {
            for (Object item : (List<?>) value) {
                redactSensitive(item);
            }
        }
    }

    /**
     * Adjust the per-message send timeout, intended for tests.
     *
     * @param timeoutMillis the send timeout in milliseconds
     */
    static void setSendTimeoutMillis(final long timeoutMillis) {
        sendTimeoutMillis = timeoutMillis;
    }

    /**
     * Adjust the per-session queued message limit, intended for tests.
     *
     * @param limit the maximum number of queued messages
     */
    static void setMaxQueuedMessages(final int limit) {
        maxQueuedMessages = limit;
    }

    /**
     * Reset the send timeout and queue limit to their defaults, intended for tests.
     */
    static void resetSendGuards() {
        sendTimeoutMillis = DEFAULT_SEND_TIMEOUT_MILLIS;
        maxQueuedMessages = DEFAULT_MAX_QUEUED_MESSAGES;
    }

    private static final class InitialSync {

        private final Session session;

        private final String requestId;

        private final boolean structured;

        private int sequence;

        private InitialSync(final Session session, final String requestId, final boolean structured) {
            this.session = session;
            this.requestId = requestId;
            this.structured = structured;
        }
    }

    private static final class SessionSendQueue {

        private final Session session;

        private final Queue<String> messages = new ArrayDeque<>();

        private ScheduledFuture<?> timeoutFuture;

        private String inFlightMessage;

        private boolean sending;

        private boolean closed;

        private SessionSendQueue(final Session session) {
            this.session = session;
        }

        private void send(final String message) {
            boolean startSending = false;
            synchronized (this) {
                if (closed) {
                    return;
                }
                if (messages.size() >= WebsocketCollector.maxQueuedMessages) {
                    // silently dropping messages is not acceptable: close the session
                    // so the gateway reconnects and performs a full synchronization
                    LOG.error("websocket send queue overflow on session {}, queued {}, closing session for resync",
                            session.getId(), messages.size());
                    forceClose("send queue overflow");
                    return;
                }
                messages.offer(message);
                if (!sending) {
                    sending = true;
                    startSending = true;
                }
            }
            if (startSending) {
                sendNext();
            }
        }

        private void sendNext() {
            final String message;
            final ScheduledFuture<?> future;
            synchronized (this) {
                if (closed) {
                    sending = false;
                    messages.clear();
                    return;
                }
                message = messages.poll();
                if (Objects.isNull(message)) {
                    sending = false;
                    return;
                }
                inFlightMessage = message;
                future = SEND_WATCHDOG.schedule(
                        () -> onSendTimeout(message), sendTimeoutMillis, TimeUnit.MILLISECONDS);
                timeoutFuture = future;
            }
            boolean submitted;
            try {
                session.getAsyncRemote().sendText(message, result -> onSendResult(future, result));
                submitted = true;
            } catch (RuntimeException ex) {
                LOG.error("websocket send failed synchronously on session {}", session.getId(), ex);
                submitted = false;
            }
            if (!submitted) {
                future.cancel(false);
                forceClose("synchronous send failure");
            }
        }

        private void onSendResult(final ScheduledFuture<?> future, final SendResult result) {
            future.cancel(false);
            synchronized (this) {
                if (closed) {
                    return;
                }
                if (timeoutFuture == future) {
                    timeoutFuture = null;
                }
                inFlightMessage = null;
                if (!result.isOK()) {
                    LOG.error("websocket send result is exception on session {}, closing session for resync",
                            session.getId(), result.getException());
                    forceClose("send failure");
                    return;
                }
            }
            sendNext();
        }

        private void onSendTimeout(final String scheduledMessage) {
            synchronized (this) {
                if (closed || !sending || !Objects.equals(inFlightMessage, scheduledMessage)) {
                    return;
                }
                LOG.error("websocket send callback not observed within {} ms on session {},"
                                + " treating the connection as broken and closing it for resync",
                        sendTimeoutMillis, session.getId());
                forceClose("send timeout");
            }
        }

        private void forceClose(final String reason) {
            synchronized (this) {
                if (closed) {
                    return;
                }
                closed = true;
                sending = false;
                inFlightMessage = null;
                if (Objects.nonNull(timeoutFuture)) {
                    timeoutFuture.cancel(false);
                    timeoutFuture = null;
                }
                messages.clear();
            }
            LOG.warn("closing websocket session {} to force gateway resync, reason={}", session.getId(), reason);
            removeSessionIndexes(session);
            try {
                session.close();
            } catch (Exception ex) {
                LOG.warn("error closing websocket session {}: {}", session.getId(), ex.getMessage());
            }
        }

        private void close() {
            synchronized (this) {
                closed = true;
                inFlightMessage = null;
                if (Objects.nonNull(timeoutFuture)) {
                    timeoutFuture.cancel(false);
                    timeoutFuture = null;
                }
                messages.clear();
            }
        }
    }
}

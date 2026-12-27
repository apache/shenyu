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

package org.apache.shenyu.admin.listener;

import ch.qos.logback.classic.Level;
import ch.qos.logback.classic.Logger;
import ch.qos.logback.classic.spi.ILoggingEvent;
import ch.qos.logback.core.read.ListAppender;
import org.apache.shenyu.admin.config.properties.ClusterProperties;
import org.apache.shenyu.admin.listener.http.HttpLongPollingDataChangedListener;
import org.apache.shenyu.admin.listener.nacos.NacosDataChangedListener;
import org.apache.shenyu.admin.listener.websocket.WebsocketDataChangedListener;
import org.apache.shenyu.admin.listener.zookeeper.ZookeeperDataChangedListener;
import org.apache.shenyu.admin.mode.cluster.service.ClusterSelectMasterService;
import org.apache.shenyu.admin.service.manager.LoadServiceDocEntry;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.slf4j.LoggerFactory;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.transaction.support.TransactionSynchronization;
import org.springframework.transaction.support.TransactionSynchronizationManager;
import org.springframework.context.ApplicationContext;
import org.springframework.test.util.ReflectionTestUtils;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link DataChangedEventDispatcher}.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class DataChangedEventDispatcherTest {

    @InjectMocks
    private DataChangedEventDispatcher dataChangedEventDispatcher;

    @Mock
    private ApplicationContext applicationContext;

    @Mock
    private HttpLongPollingDataChangedListener httpLongPollingDataChangedListener;

    @Mock
    private NacosDataChangedListener nacosDataChangedListener;

    @Mock
    private WebsocketDataChangedListener websocketDataChangedListener;

    @Mock
    private ZookeeperDataChangedListener zookeeperDataChangedListener;

    @Mock
    private LoadServiceDocEntry loadServiceDocEntry;
    
    @Mock
    private ClusterProperties clusterProperties;

    @Mock
    private ClusterSelectMasterService shenyuClusterSelectMasterService;

    @Mock
    private ClusterDataChangedEventForwarder clusterDataChangedEventForwarder;

    @Mock
    private ObjectProvider<ClusterDataChangedEventForwarder> forwarderProvider;

    @BeforeEach
    public void setUp() throws NoSuchFieldException, IllegalAccessException {
        Map<String, DataChangedListener> listenerMap = new HashMap<>();
        listenerMap.put("httpLongPollingDataChangedListener", httpLongPollingDataChangedListener);
        listenerMap.put("nacosDataChangedListener", nacosDataChangedListener);
        listenerMap.put("websocketDataChangedListener", websocketDataChangedListener);
        listenerMap.put("zookeeperDataChangedListener", zookeeperDataChangedListener);
        when(applicationContext.getBeansOfType(DataChangedListener.class)).thenReturn(listenerMap);

        when(applicationContext.getBean(LoadServiceDocEntry.class)).thenReturn(loadServiceDocEntry);
        applicationContext.getBean(LoadServiceDocEntry.class);

        when(applicationContext.getBeanProvider(ClusterDataChangedEventForwarder.class)).thenReturn(forwarderProvider);
        when(forwarderProvider.getIfAvailable()).thenReturn(clusterDataChangedEventForwarder);

        Field shenyuClusterSelectMasterServiceField = DataChangedEventDispatcher.class.getDeclaredField("shenyuClusterSelectMasterService");
        shenyuClusterSelectMasterServiceField.setAccessible(true);
        shenyuClusterSelectMasterServiceField.set(dataChangedEventDispatcher, shenyuClusterSelectMasterService);
        shenyuClusterSelectMasterServiceField.setAccessible(false);
        
        Field clusterPropertiesField = DataChangedEventDispatcher.class.getDeclaredField("clusterProperties");
        clusterPropertiesField.setAccessible(true);
        clusterPropertiesField.set(dataChangedEventDispatcher, clusterProperties);
        clusterPropertiesField.setAccessible(false);
        
        dataChangedEventDispatcher.afterPropertiesSet();
    }


    /**
     * standalone mode must not dispatch inside an active transaction before commit.
     */
    @Test
    public void onApplicationEventStandaloneWaitsForCommit() {
        when(clusterProperties.isEnabled()).thenReturn(false);
        ConfigGroupEnum configGroupEnum = ConfigGroupEnum.RULE;
        DataChangedEvent dataChangedEvent = new DataChangedEvent(configGroupEnum, null, new ArrayList<>());
        TransactionSynchronizationManager.initSynchronization();
        TransactionSynchronizationManager.setActualTransactionActive(true);
        try {
            dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
            verify(websocketDataChangedListener, times(0)).onRuleChanged(anyList(), any(), any());
            TransactionSynchronizationManager.getSynchronizations().forEach(TransactionSynchronization::afterCommit);
        } finally {
            TransactionSynchronizationManager.setActualTransactionActive(false);
            TransactionSynchronizationManager.clearSynchronization();
        }
        verify(websocketDataChangedListener, times(1)).onRuleChanged(anyList(), any(), any());
    }

    /**
     * onApplicationEvent APP_AUTH configGroupEnum test case.
     */
    @Test
    public void onApplicationEventWithAppAuthConfigGroupTest() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(true);
        ConfigGroupEnum configGroupEnum = ConfigGroupEnum.APP_AUTH;
        DataChangedEvent dataChangedEvent = new DataChangedEvent(configGroupEnum, null, new ArrayList<>());
        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        verify(httpLongPollingDataChangedListener, times(1)).onAppAuthChanged(anyList(), any(), any());
        verify(nacosDataChangedListener, times(1)).onAppAuthChanged(anyList(), any(), any());
        verify(websocketDataChangedListener, times(1)).onAppAuthChanged(anyList(), any(), any());
        verify(zookeeperDataChangedListener, times(1)).onAppAuthChanged(anyList(), any(), any());
    }

    @Test
    public void onApplicationEventDoesNotLogPayload() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(true);
        PluginData pluginData = PluginData.builder().id("plugin-id").name("plugin-name")
                .config("{\"password\":\"fake-password\"}").build();
        DataChangedEvent event = new DataChangedEvent(ConfigGroupEnum.PLUGIN, null,
                new ArrayList<>(Collections.singletonList(pluginData)));

        Logger logger = (Logger) LoggerFactory.getLogger(DataChangedEventDispatcher.class);
        Level previous = logger.getLevel();
        logger.setLevel(Level.DEBUG);
        ListAppender<ILoggingEvent> appender = new ListAppender<>();
        appender.setContext(logger.getLoggerContext());
        appender.start();
        logger.addAppender(appender);
        try {
            dataChangedEventDispatcher.onApplicationEvent(event);
            String logs = appender.list.stream().map(ILoggingEvent::getFormattedMessage).collect(Collectors.joining("\n"));
            assertFalse(logs.contains("fake-password"), "the data change payload must not be logged");
            assertTrue(logs.contains(ConfigGroupEnum.PLUGIN.name()));
        } finally {
            logger.detachAppender(appender);
            appender.stop();
            logger.setLevel(previous);
        }
    }

    /**
     * onApplicationEvent PLUGIN configGroupEnum test case.
     */
    @Test
    public void onApplicationEventWithPluginConfigGroupTest() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(true);
        ConfigGroupEnum configGroupEnum = ConfigGroupEnum.PLUGIN;
        DataChangedEvent dataChangedEvent = new DataChangedEvent(configGroupEnum, null, new ArrayList<>());
        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        verify(httpLongPollingDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
        verify(nacosDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
        verify(websocketDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
        verify(zookeeperDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
    }

    /**
     * onApplicationEvent RULE configGroupEnum test case.
     */
    @Test
    public void onApplicationEventWithRuleConfigGroupTest() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(true);
        ConfigGroupEnum configGroupEnum = ConfigGroupEnum.RULE;
        DataChangedEvent dataChangedEvent = new DataChangedEvent(configGroupEnum, null, new ArrayList<>());
        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        verify(httpLongPollingDataChangedListener, times(1)).onRuleChanged(anyList(), any(), any());
        verify(nacosDataChangedListener, times(1)).onRuleChanged(anyList(), any(), any());
        verify(websocketDataChangedListener, times(1)).onRuleChanged(anyList(), any(), any());
        verify(zookeeperDataChangedListener, times(1)).onRuleChanged(anyList(), any(), any());
    }

    /**
     * onApplicationEvent SELECTOR configGroupEnum test case.
     */
    @Test
    public void onApplicationEventWithSelectorConfigGroupTest() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(true);
        ConfigGroupEnum configGroupEnum = ConfigGroupEnum.SELECTOR;
        DataChangedEvent dataChangedEvent = new DataChangedEvent(configGroupEnum, null, new ArrayList<>());
        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        verify(httpLongPollingDataChangedListener, times(1)).onSelectorChanged(anyList(), any(), any());
        verify(nacosDataChangedListener, times(1)).onSelectorChanged(anyList(), any(), any());
        verify(websocketDataChangedListener, times(1)).onSelectorChanged(anyList(), any(), any());
        verify(zookeeperDataChangedListener, times(1)).onSelectorChanged(anyList(), any(), any());
    }

    /**
     * onApplicationEvent META_DATA configGroupEnum test case.
     */
    @Test
    public void onApplicationEventWithMetaDataConfigGroupTest() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(true);
        ConfigGroupEnum configGroupEnum = ConfigGroupEnum.META_DATA;
        DataChangedEvent dataChangedEvent = new DataChangedEvent(configGroupEnum, null, new ArrayList<>());
        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        verify(httpLongPollingDataChangedListener, times(1)).onMetaDataChanged(anyList(), any(), any());
        verify(nacosDataChangedListener, times(1)).onMetaDataChanged(anyList(), any(), any());
        verify(websocketDataChangedListener, times(1)).onMetaDataChanged(anyList(), any(), any());
        verify(zookeeperDataChangedListener, times(1)).onMetaDataChanged(anyList(), any(), any());
    }

    /**
     * onApplicationEvent passes the namespace of a META_DATA event to the listeners.
     */
    @Test
    public void onApplicationEventPassesTheNamespaceOfMetaData() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(true);
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.META_DATA, DataEventTypeEnum.REFRESH,
                new ArrayList<>(), "namespace-id");
        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        verify(websocketDataChangedListener, times(1)).onMetaDataChanged(anyList(), eq(DataEventTypeEnum.REFRESH), eq("namespace-id"));
    }

    /**
     * onApplicationEvent null configGroupEnum test case.
     */
    @Test
    public void onApplicationEventWithNullTest() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(true);
        NullPointerException exception = assertThrows(NullPointerException.class, () -> {
            DataChangedEvent dataChangedEvent = new DataChangedEvent(null, null, new ArrayList<>());
            dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        });
        assertNotNull(exception);
    }

    /**
     * afterPropertiesSet listener init check test case.
     */
    @Test
    @SuppressWarnings("unchecked")
    public void afterPropertiesSetTest() {
        List<DataChangedListener> listeners = (List<DataChangedListener>) ReflectionTestUtils.getField(dataChangedEventDispatcher, "listeners");
        assertTrue(listeners.contains(httpLongPollingDataChangedListener));
        assertTrue(listeners.contains(nacosDataChangedListener));
        assertTrue(listeners.contains(websocketDataChangedListener));
        assertTrue(listeners.contains(zookeeperDataChangedListener));
    }

    /**
     * onApplicationEvent PROXY_SELECTOR configGroupEnum test case.
     */
    @Test
    void onApplicationEventWithProxySelectorConfigGroupTest() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(true);
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.PROXY_SELECTOR, null, new ArrayList<>());
        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        verify(httpLongPollingDataChangedListener, times(1)).onProxySelectorChanged(anyList(), any());
        verify(nacosDataChangedListener, times(1)).onProxySelectorChanged(anyList(), any());
        verify(websocketDataChangedListener, times(1)).onProxySelectorChanged(anyList(), any());
        verify(zookeeperDataChangedListener, times(1)).onProxySelectorChanged(anyList(), any());
    }

    /**
     * onApplicationEvent AI_PROXY_API_KEY configGroupEnum test case.
     */
    @Test
    void onApplicationEventWithAiProxyApiKeyConfigGroupTest() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(true);
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.AI_PROXY_API_KEY, null, new ArrayList<>());
        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        verify(httpLongPollingDataChangedListener, times(1)).onAiProxyApiKeyChanged(anyList(), any());
        verify(nacosDataChangedListener, times(1)).onAiProxyApiKeyChanged(anyList(), any());
        verify(websocketDataChangedListener, times(1)).onAiProxyApiKeyChanged(anyList(), any());
        verify(zookeeperDataChangedListener, times(1)).onAiProxyApiKeyChanged(anyList(), any());
    }

    /**
     * All discovery listeners receive the event, but documentation is loaded only once.
     */
    @Test
    void onApplicationEventWithDiscoverUpstreamConfigGroupTest() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(true);
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.DISCOVER_UPSTREAM, null, new ArrayList<>());
        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        verify(httpLongPollingDataChangedListener, times(1)).onDiscoveryUpstreamChanged(anyList(), any());
        verify(nacosDataChangedListener, times(1)).onDiscoveryUpstreamChanged(anyList(), any());
        verify(websocketDataChangedListener, times(1)).onDiscoveryUpstreamChanged(anyList(), any());
        verify(zookeeperDataChangedListener, times(1)).onDiscoveryUpstreamChanged(anyList(), any());
        verify(loadServiceDocEntry, times(1)).loadDocOnUpstreamChanged(anyList(), any());
    }

    /**
     * Documentation is still loaded once when a later listener fails, and the listener failure is rethrown.
     */
    @Test
    void onApplicationEventDiscoverUpstreamListenerFailureStillLoadsDocTest() {
        when(clusterProperties.isEnabled()).thenReturn(false);
        when(applicationContext.getBeansOfType(DataChangedListener.class)).thenReturn(orderedListeners());
        dataChangedEventDispatcher.afterPropertiesSet();
        IllegalStateException listenerFailure = new IllegalStateException("listener failed");
        doThrow(listenerFailure).when(websocketDataChangedListener).onDiscoveryUpstreamChanged(anyList(), any());
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.DISCOVER_UPSTREAM, null, new ArrayList<>());

        IllegalStateException thrown = assertThrows(IllegalStateException.class,
                () -> dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent));

        assertSame(listenerFailure, thrown);
        verify(nacosDataChangedListener, times(1)).onDiscoveryUpstreamChanged(anyList(), any());
        verify(loadServiceDocEntry, times(1)).loadDocOnUpstreamChanged(anyList(), any());
    }

    /**
     * A documentation failure does not replace the listener failure; it is attached as suppressed.
     */
    @ParameterizedTest
    @MethodSource("listenerAndDocFailures")
    void onApplicationEventDiscoverUpstreamListenerAndDocFailureKeepsListenerFailureTest(final Throwable listenerFailure, final Throwable docFailure) {
        when(clusterProperties.isEnabled()).thenReturn(false);
        when(applicationContext.getBeansOfType(DataChangedListener.class)).thenReturn(orderedListeners());
        dataChangedEventDispatcher.afterPropertiesSet();
        doThrow(listenerFailure).when(websocketDataChangedListener).onDiscoveryUpstreamChanged(anyList(), any());
        doThrow(docFailure).when(loadServiceDocEntry).loadDocOnUpstreamChanged(anyList(), any());
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.DISCOVER_UPSTREAM, null, new ArrayList<>());

        Throwable thrown = assertThrows(listenerFailure.getClass(),
                () -> dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent));

        assertSame(listenerFailure, thrown);
        assertArrayEquals(new Throwable[]{docFailure}, thrown.getSuppressed());
        verify(loadServiceDocEntry, times(1)).loadDocOnUpstreamChanged(anyList(), any());
    }

    /**
     * Without a listener failure, a documentation failure is propagated as before.
     */
    @ParameterizedTest
    @MethodSource("docFailures")
    void onApplicationEventDiscoverUpstreamDocFailurePropagatesTest(final Throwable docFailure) {
        when(clusterProperties.isEnabled()).thenReturn(false);
        doThrow(docFailure).when(loadServiceDocEntry).loadDocOnUpstreamChanged(anyList(), any());
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.DISCOVER_UPSTREAM, null, new ArrayList<>());

        Throwable thrown = assertThrows(docFailure.getClass(),
                () -> dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent));

        assertSame(docFailure, thrown);
        verify(zookeeperDataChangedListener, times(1)).onDiscoveryUpstreamChanged(anyList(), any());
    }

    private static Stream<Arguments> listenerAndDocFailures() {
        return Stream.of(
                Arguments.of(new IllegalStateException("listener failed"), new IllegalArgumentException("doc failed")),
                Arguments.of(new LinkageError("listener failed"), new IllegalArgumentException("doc failed")),
                Arguments.of(new IllegalStateException("listener failed"), new AssertionError("doc failed")),
                Arguments.of(new LinkageError("listener failed"), new AssertionError("doc failed")));
    }

    private static Stream<Throwable> docFailures() {
        return Stream.of(new IllegalArgumentException("doc failed"), new AssertionError("doc failed"));
    }

    private Map<String, DataChangedListener> orderedListeners() {
        Map<String, DataChangedListener> listenerMap = new LinkedHashMap<>();
        listenerMap.put("nacosDataChangedListener", nacosDataChangedListener);
        listenerMap.put("websocketDataChangedListener", websocketDataChangedListener);
        listenerMap.put("zookeeperDataChangedListener", zookeeperDataChangedListener);
        return listenerMap;
    }

    /**
     * Discovery events do not load documentation when no listeners are registered.
     */
    @Test
    void onApplicationEventWithoutListenersSkipsDocLoadingTest() {
        when(clusterProperties.isEnabled()).thenReturn(false);
        when(applicationContext.getBeansOfType(DataChangedListener.class)).thenReturn(Collections.emptyMap());
        dataChangedEventDispatcher.afterPropertiesSet();
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.DISCOVER_UPSTREAM, null, new ArrayList<>());

        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);

        verify(loadServiceDocEntry, never()).loadDocOnUpstreamChanged(anyList(), any());
    }

    /**
     * Discovery events do not load documentation when all listeners are skipped on a follower.
     */
    @Test
    void onApplicationEventNotMasterWithoutCacheListenersSkipsDocLoadingTest() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(false);
        when(applicationContext.getBeansOfType(DataChangedListener.class))
                .thenReturn(Collections.singletonMap("nacosDataChangedListener", nacosDataChangedListener));
        dataChangedEventDispatcher.afterPropertiesSet();
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.DISCOVER_UPSTREAM, null, new ArrayList<>());

        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);

        verify(nacosDataChangedListener, never()).onDiscoveryUpstreamChanged(anyList(), any());
        verify(loadServiceDocEntry, never()).loadDocOnUpstreamChanged(anyList(), any());
    }

    /**
     * When cluster is disabled, all listeners receive the event regardless of master status.
     */
    @Test
    void onApplicationEventClusterDisabledAllListenersNotifiedTest() {
        when(clusterProperties.isEnabled()).thenReturn(false);
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.PLUGIN, null, new ArrayList<>());
        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        verify(httpLongPollingDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
        verify(nacosDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
        verify(websocketDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
        verify(zookeeperDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
    }

    /**
     * When cluster enabled and not master, non-AbstractDataChangedListener is skipped.
     */
    @Test
    void onApplicationEventNotMasterSkipsNonAbstractListenersTest() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(false);
        List<DataChangedListener> orderedListeners = new ArrayList<>();
        orderedListeners.add(nacosDataChangedListener);
        ReflectionTestUtils.setField(dataChangedEventDispatcher, "listeners", Collections.unmodifiableList(orderedListeners));
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.PLUGIN, null, new ArrayList<>());
        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        verify(nacosDataChangedListener, never()).onPluginChanged(anyList(), any(), any());
    }

    /**
     * When shenyuClusterSelectMasterService is null, all listeners still receive the event.
     */
    @Test
    void onApplicationEventNullMasterServiceDispatchesAllTest() throws NoSuchFieldException, IllegalAccessException {
        when(clusterProperties.isEnabled()).thenReturn(true);
        Field field = DataChangedEventDispatcher.class.getDeclaredField("shenyuClusterSelectMasterService");
        field.setAccessible(true);
        field.set(dataChangedEventDispatcher, null);
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.PLUGIN, null, new ArrayList<>());
        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        verify(nacosDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
        verify(httpLongPollingDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
        verify(websocketDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
        verify(zookeeperDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
    }

    /**
     * When not master, the event is forwarded once and push listeners are skipped,
     * while AbstractDataChangedListener listeners run regardless of their position
     * in the listener iteration order.
     */
    @Test
    void onApplicationEventNotMasterForwardsEventAndKeepsAbstractListenersTest() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(false);
        when(clusterDataChangedEventForwarder.forward(any(DataChangedEvent.class))).thenReturn(true);
        List<DataChangedListener> orderedListeners = new ArrayList<>();
        orderedListeners.add(nacosDataChangedListener);
        orderedListeners.add(httpLongPollingDataChangedListener);
        orderedListeners.add(websocketDataChangedListener);
        ReflectionTestUtils.setField(dataChangedEventDispatcher, "listeners", Collections.unmodifiableList(orderedListeners));
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.PLUGIN, null, new ArrayList<>());
        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        verify(clusterDataChangedEventForwarder, times(1)).forward(dataChangedEvent);
        verify(httpLongPollingDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
        verify(nacosDataChangedListener, never()).onPluginChanged(anyList(), any(), any());
        verify(websocketDataChangedListener, never()).onPluginChanged(anyList(), any(), any());
    }

    /**
     * When not master and forwarding to the master fails, local cache listeners still run.
     */
    @Test
    void onApplicationEventNotMasterForwardFailedStillUpdatesLocalCachesTest() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(false);
        when(clusterDataChangedEventForwarder.forward(any(DataChangedEvent.class))).thenReturn(false);
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.PLUGIN, null, new ArrayList<>());
        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        verify(clusterDataChangedEventForwarder, times(1)).forward(dataChangedEvent);
        verify(httpLongPollingDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
        verify(websocketDataChangedListener, never()).onPluginChanged(anyList(), any(), any());
    }

    /**
     * When cluster is disabled, events are never forwarded even if a forwarder is present.
     */
    @Test
    void onApplicationEventStandaloneNeverForwardsTest() {
        when(clusterProperties.isEnabled()).thenReturn(false);
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.PLUGIN, null, new ArrayList<>());
        dataChangedEventDispatcher.onApplicationEvent(dataChangedEvent);
        verify(clusterDataChangedEventForwarder, never()).forward(any(DataChangedEvent.class));
        verify(websocketDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
        verify(httpLongPollingDataChangedListener, times(1)).onPluginChanged(anyList(), any(), any());
    }

    @Test
    void testTransactionDefersForwardingUntilCommit() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        when(shenyuClusterSelectMasterService.isMaster()).thenReturn(false);
        org.springframework.transaction.support.TransactionSynchronizationManager.initSynchronization();
        org.springframework.transaction.support.TransactionSynchronizationManager.setActualTransactionActive(true);
        try {
            DataChangedEvent event = new DataChangedEvent(ConfigGroupEnum.PLUGIN, null, new ArrayList<>());
            dataChangedEventDispatcher.onApplicationEvent(event);
            verify(clusterDataChangedEventForwarder, never()).forward(any());
            verify(httpLongPollingDataChangedListener, never()).onPluginChanged(anyList(), any(), any());
            org.springframework.transaction.support.TransactionSynchronizationManager.getSynchronizations()
                    .forEach(org.springframework.transaction.support.TransactionSynchronization::afterCommit);
            verify(clusterDataChangedEventForwarder).forward(event);
        } finally {
            org.springframework.transaction.support.TransactionSynchronizationManager.clear();
        }
    }

    @Test
    void testRollbackDoesNotForwardOrUpdateCache() {
        when(clusterProperties.isEnabled()).thenReturn(true);
        org.springframework.transaction.support.TransactionSynchronizationManager.initSynchronization();
        org.springframework.transaction.support.TransactionSynchronizationManager.setActualTransactionActive(true);
        try {
            dataChangedEventDispatcher.onApplicationEvent(new DataChangedEvent(ConfigGroupEnum.PLUGIN, null, new ArrayList<>()));
            org.springframework.transaction.support.TransactionSynchronizationManager.getSynchronizations()
                    .forEach(sync -> sync.afterCompletion(org.springframework.transaction.support.TransactionSynchronization.STATUS_ROLLED_BACK));
            verify(clusterDataChangedEventForwarder, never()).forward(any());
            verify(httpLongPollingDataChangedListener, never()).onPluginChanged(anyList(), any(), any());
        } finally {
            org.springframework.transaction.support.TransactionSynchronizationManager.clear();
        }
    }

}

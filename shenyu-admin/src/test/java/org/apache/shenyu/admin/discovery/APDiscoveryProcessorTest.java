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

package org.apache.shenyu.admin.discovery;

import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.model.dto.DiscoveryHandlerDTO;
import org.apache.shenyu.admin.model.dto.ProxySelectorDTO;
import org.apache.shenyu.admin.model.entity.DiscoveryDO;
import org.apache.shenyu.admin.model.entity.DiscoveryUpstreamDO;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.ProxySelectorData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.apache.shenyu.registry.api.event.ChangedEventListener;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.api.extension.RegisterExtension;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.context.ApplicationEvent;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.transaction.PlatformTransactionManager;
import org.springframework.transaction.support.TransactionSynchronizationManager;
import org.springframework.transaction.support.TransactionSynchronizationUtils;

import java.util.Collections;
import java.util.List;
import java.util.Set;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.TimeUnit;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Unit tests for {@link APDiscoveryProcessor}.
 */
@ExtendWith(MockitoExtension.class)
public final class APDiscoveryProcessorTest {

    @RegisterExtension
    private final DiscoveryRepositoryLoaderExtension repositoryLoader = new DiscoveryRepositoryLoaderExtension();

    @Mock
    private DiscoveryUpstreamMapper discoveryUpstreamMapper;

    @Mock
    private ShenyuInstanceRegisterRepository discoveryRepository;

    @Mock
    private ApplicationEventPublisher eventPublisher;

    private APDiscoveryProcessor processor;

    @BeforeEach
    public void setUp() {
        processor = new APDiscoveryProcessor(discoveryUpstreamMapper);
        processor.setApplicationEventPublisher(eventPublisher);

        repositoryLoader.stubRepositories("zookeeper", discoveryRepository);
        doNothing().when(discoveryRepository).init(any(RegisterConfig.class));
        processor.createDiscovery(discovery());
    }

    @Test
    public void testCreateProxySelectorThrowsWhenDiscoveryNotInitialized() {
        DiscoveryHandlerDTO handlerDTO = new DiscoveryHandlerDTO();
        handlerDTO.setDiscoveryId("missing-disc");
        handlerDTO.setListenerNode("/shenyu/discovery/svc");
        assertThrows(ShenyuAdminException.class,
                () -> processor.createProxySelector(handlerDTO, new ProxySelectorDTO()));
    }

    @Test
    public void testCreateProxySelectorForwardsAllEventsAndPublishesCreate() {
        DiscoveryHandlerDTO handlerDTO = new DiscoveryHandlerDTO();
        handlerDTO.setId("handler-1");
        handlerDTO.setDiscoveryId("disc-1");
        handlerDTO.setListenerNode("/shenyu/discovery/svc");
        handlerDTO.setHandler("{}");

        ProxySelectorDTO selectorDTO = new ProxySelectorDTO();
        selectorDTO.setId("sel-1");
        selectorDTO.setName("svc-selector");
        selectorDTO.setPluginName("divide");
        selectorDTO.setNamespaceId("ns-1");

        when(discoveryUpstreamMapper.selectByDiscoveryHandlerId("handler-1")).thenReturn(Collections.emptyList());

        processor.createProxySelector(handlerDTO, selectorDTO);

        ArgumentCaptor<ChangedEventListener> watcherCaptor = ArgumentCaptor.forClass(ChangedEventListener.class);
        verify(discoveryRepository, times(1)).watchInstances(eq("/shenyu/discovery/svc"), watcherCaptor.capture());

        ChangedEventListener registered = watcherCaptor.getValue();
        String payload = "{\"url\":\"127.0.0.1:8080\",\"status\":0}";
        registered.onEvent("/k", payload, ChangedEventListener.Event.ADDED);
        registered.onEvent("/k", payload, ChangedEventListener.Event.UPDATED);
        registered.onEvent("/k", payload, ChangedEventListener.Event.DELETED);
        registered.onEvent("/k", payload, ChangedEventListener.Event.IGNORED);

        verify(discoveryUpstreamMapper, times(1)).insert(any(DiscoveryUpstreamDO.class));
        verify(discoveryUpstreamMapper, times(1)).updateDiscoveryHandlerIdAndUrl(any(DiscoveryUpstreamDO.class));
        verify(discoveryUpstreamMapper, times(1)).deleteByUrl("handler-1", "127.0.0.1:8080");
        verify(discoveryUpstreamMapper, times(3)).selectByDiscoveryHandlerId("handler-1");

        ArgumentCaptor<ApplicationEvent> eventCaptor = ArgumentCaptor.forClass(ApplicationEvent.class);
        verify(eventPublisher, times(7)).publishEvent(eventCaptor.capture());
        List<DataChangedEvent> dataEvents = eventCaptor.getAllValues().stream()
                .filter(DataChangedEvent.class::isInstance)
                .map(DataChangedEvent.class::cast)
                .toList();
        assertEquals(4, dataEvents.size());
        assertEquals(ConfigGroupEnum.PROXY_SELECTOR, dataEvents.get(0).getGroupKey());
        List<?> proxySources = (List<?>) dataEvents.get(0).getSource();
        assertEquals(1, proxySources.size());
        assertEquals("sel-1", ((ProxySelectorData) proxySources.get(0)).getId());
        assertEquals(ConfigGroupEnum.DISCOVER_UPSTREAM, dataEvents.get(1).getGroupKey());
        assertEquals(ConfigGroupEnum.DISCOVER_UPSTREAM, dataEvents.get(2).getGroupKey());
        assertEquals(ConfigGroupEnum.DISCOVER_UPSTREAM, dataEvents.get(3).getGroupKey());
    }

    @Test
    public void concurrentRegistrationsShareOneWatchIncludingTheInitialEvent() throws Exception {
        DiscoveryHandlerDTO handler = new DiscoveryHandlerDTO();
        handler.setId("handler");
        handler.setHandler("{}");
        handler.setDiscoveryId("disc-1");
        handler.setListenerNode("wallet");
        ProxySelectorDTO selector = new ProxySelectorDTO();
        selector.setId("selector");
        selector.setPluginName("divide");
        selector.setNamespaceId("payments");
        String payload = "{\"url\":\"127.0.0.1:8080\",\"status\":0}";
        doAnswer(invocation -> {
            ChangedEventListener listener = invocation.getArgument(1);
            listener.onEvent("wallet", payload, ChangedEventListener.Event.ADDED);
            return null;
        }).when(discoveryRepository).watchInstances(eq("wallet"), any());

        CompletableFuture<?>[] registrations = IntStream.range(0, 8)
                .mapToObj(index -> CompletableFuture.runAsync(() -> processor.createProxySelector(handler, selector)))
                .toArray(CompletableFuture<?>[]::new);
        CompletableFuture.allOf(registrations).get(5, TimeUnit.SECONDS);

        ArgumentCaptor<ChangedEventListener> listener = ArgumentCaptor.forClass(ChangedEventListener.class);
        verify(discoveryRepository).watchInstances(eq("wallet"), listener.capture());
        verify(discoveryUpstreamMapper).insert(any());
        listener.getValue().onEvent("wallet", payload, ChangedEventListener.Event.DELETED);
        verify(discoveryUpstreamMapper).deleteByUrl("handler", "127.0.0.1:8080");
    }

    @Test
    public void testCreateProxySelectorReusesWatchedKeyWithoutRewatching() {
        DiscoveryHandlerDTO firstHandler = new DiscoveryHandlerDTO();
        firstHandler.setId("handler-2");
        firstHandler.setDiscoveryId("disc-1");
        firstHandler.setListenerNode("/shenyu/discovery/app");
        firstHandler.setHandler("{}");

        ProxySelectorDTO firstSelector = new ProxySelectorDTO();
        firstSelector.setId("sel-1");
        firstSelector.setName("app-sel-1");
        firstSelector.setPluginName("divide");
        firstSelector.setNamespaceId("ns-1");

        processor.createProxySelector(firstHandler, firstSelector);

        DiscoveryHandlerDTO secondHandler = new DiscoveryHandlerDTO();
        secondHandler.setId("handler-2");
        secondHandler.setDiscoveryId("disc-1");
        secondHandler.setListenerNode("/shenyu/discovery/app");
        secondHandler.setHandler("{}");

        ProxySelectorDTO secondSelector = new ProxySelectorDTO();
        secondSelector.setId("sel-2");
        secondSelector.setName("app-sel-2");
        secondSelector.setPluginName("divide");
        secondSelector.setNamespaceId("ns-1");

        processor.createProxySelector(secondHandler, secondSelector);

        ArgumentCaptor<ChangedEventListener> watcherCaptor = ArgumentCaptor.forClass(ChangedEventListener.class);
        verify(discoveryRepository, times(1)).watchInstances(eq("/shenyu/discovery/app"), watcherCaptor.capture());

        when(discoveryUpstreamMapper.selectByDiscoveryHandlerId("handler-2")).thenReturn(Collections.emptyList());
        watcherCaptor.getValue().onEvent("/k", "{\"url\":\"127.0.0.1:8081\",\"status\":0}", ChangedEventListener.Event.ADDED);

        ArgumentCaptor<ApplicationEvent> eventCaptor = ArgumentCaptor.forClass(ApplicationEvent.class);
        // two created selectors, the snapshot of the second and its health refresh, and two events per selector for the added instance
        verify(eventPublisher, times(8)).publishEvent(eventCaptor.capture());
        Set<String> updatedSelectors = eventCaptor.getAllValues().stream()
                .filter(DataChangedEvent.class::isInstance)
                .map(DataChangedEvent.class::cast)
                .filter(event -> ConfigGroupEnum.DISCOVER_UPSTREAM.equals(event.getGroupKey()))
                .flatMap(event -> ((List<DiscoverySyncData>) event.getSource()).stream())
                .map(DiscoverySyncData::getSelectorId)
                .collect(Collectors.toSet());
        assertEquals(Set.of("sel-1", "sel-2"), updatedSelectors);
        verify(discoveryUpstreamMapper, never()).deleteByUrl(any(), any());
    }

    @Test
    public void testRemovingOneSelectorKeepsTheSharedWatchForTheOther() {
        processor.createProxySelector(sharedHandler("handler-1"), sharedSelector("sel-1"));
        processor.createProxySelector(sharedHandler("handler-2"), sharedSelector("sel-2"));
        final ChangedEventListener watch = sharedWatch();

        processor.removeProxySelector(sharedHandler("handler-1"), sharedSelector("sel-1"));
        watch.onEvent("wallet", "{\"url\":\"127.0.0.1:8080\",\"status\":0}", ChangedEventListener.Event.ADDED);

        ArgumentCaptor<DiscoveryUpstreamDO> stored = ArgumentCaptor.forClass(DiscoveryUpstreamDO.class);
        verify(discoveryUpstreamMapper).insert(stored.capture());
        assertEquals("handler-2", stored.getValue().getDiscoveryHandlerId());
        verify(discoveryRepository, never()).unWatchInstances(any());

        processor.removeProxySelector(sharedHandler("handler-2"), sharedSelector("sel-2"));
        watch.onEvent("wallet", "{\"url\":\"127.0.0.1:8081\",\"status\":0}", ChangedEventListener.Event.ADDED);

        verify(discoveryRepository).unWatchInstances("wallet");
        verify(discoveryUpstreamMapper, times(1)).insert(any());
        assertEquals(0, processor.watchCount());
    }

    @Test
    public void testStoppedProcessorDoesNotReconcileAJoinedSelector() {
        processor = new APDiscoveryProcessor(discoveryUpstreamMapper, null, mock(PlatformTransactionManager.class), true);
        processor.setApplicationEventPublisher(eventPublisher);
        processor.createDiscovery(discovery());
        processor.createProxySelector(sharedHandler("handler-1"), sharedSelector("sel-1"));
        final ChangedEventListener watch = sharedWatch();
        watch.onEvent("wallet", "{\"url\":\"127.0.0.1:8080\",\"status\":0}", ChangedEventListener.Event.ADDED);
        TransactionSynchronizationManager.initSynchronization();
        try {
            processor.createProxySelector(sharedHandler("handler-2"), sharedSelector("sel-2"));
            watch.onEvent("wallet", "{\"url\":\"127.0.0.1:8080\",\"status\":0}", ChangedEventListener.Event.DELETED);
            processor.stop();
            clearInvocations(discoveryUpstreamMapper, eventPublisher);
            TransactionSynchronizationUtils.triggerAfterCommit();
        } finally {
            TransactionSynchronizationManager.clearSynchronization();
        }

        verifyNoInteractions(discoveryUpstreamMapper, eventPublisher);
    }

    private ChangedEventListener sharedWatch() {
        ArgumentCaptor<ChangedEventListener> listener = ArgumentCaptor.forClass(ChangedEventListener.class);
        verify(discoveryRepository).watchInstances(eq("wallet"), listener.capture());
        return listener.getValue();
    }

    private DiscoveryHandlerDTO sharedHandler(final String id) {
        DiscoveryHandlerDTO handler = new DiscoveryHandlerDTO();
        handler.setId(id);
        handler.setHandler("{}");
        handler.setDiscoveryId("disc-1");
        handler.setListenerNode("wallet");
        return handler;
    }

    private ProxySelectorDTO sharedSelector(final String id) {
        ProxySelectorDTO selector = new ProxySelectorDTO();
        selector.setId(id);
        selector.setName(id);
        selector.setPluginName("divide");
        selector.setNamespaceId("payments");
        return selector;
    }

    private DiscoveryDO discovery() {
        DiscoveryDO discoveryDO = new DiscoveryDO();
        discoveryDO.setId("disc-1");
        discoveryDO.setDiscoveryType("zookeeper");
        discoveryDO.setProps("{}");
        discoveryDO.setServerList("127.0.0.1:2181");
        return discoveryDO;
    }
}

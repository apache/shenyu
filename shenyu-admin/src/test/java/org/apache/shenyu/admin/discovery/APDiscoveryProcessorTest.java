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

import org.apache.shenyu.admin.discovery.listener.DataChangedEventListener;
import org.apache.shenyu.admin.discovery.listener.DiscoveryDataChangedEvent;
import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.model.dto.DiscoveryHandlerDTO;
import org.apache.shenyu.admin.model.dto.ProxySelectorDTO;
import org.apache.shenyu.admin.model.entity.DiscoveryDO;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.apache.shenyu.registry.api.event.ChangedEventListener;
import org.apache.shenyu.spi.ExtensionLoader;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.MockedStatic;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.context.ApplicationEventPublisher;

import java.util.Collections;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Unit tests for {@link APDiscoveryProcessor}.
 */
@ExtendWith(MockitoExtension.class)
public final class APDiscoveryProcessorTest {

    @Mock
    private DiscoveryUpstreamMapper discoveryUpstreamMapper;

    @Mock
    private ShenyuInstanceRegisterRepository discoveryRepository;

    @Mock
    private ApplicationEventPublisher eventPublisher;

    private APDiscoveryProcessor processor;

    @BeforeEach
    public void setUp() {
        processor = spy(new APDiscoveryProcessor(discoveryUpstreamMapper));
        processor.setApplicationEventPublisher(eventPublisher);

        DiscoveryDO discoveryDO = new DiscoveryDO();
        discoveryDO.setId("disc-1");
        discoveryDO.setDiscoveryType("zookeeper");
        discoveryDO.setProps("{}");
        discoveryDO.setServerList("127.0.0.1:2181");
        try (MockedStatic<ExtensionLoader> mocked = mockStatic(ExtensionLoader.class)) {
            ExtensionLoader<ShenyuInstanceRegisterRepository> loader = mock(ExtensionLoader.class);
            mocked.when(() -> ExtensionLoader.getExtensionLoader(ShenyuInstanceRegisterRepository.class,
                    ExtensionLoader.class.getClassLoader())).thenReturn(loader);
            when(loader.getExtensionClasses1()).thenReturn(Collections.singletonMap("zookeeper", ShenyuInstanceRegisterRepository.class));
            when(loader.getJoin("zookeeper")).thenReturn(discoveryRepository);
            doNothing().when(discoveryRepository).init(any(RegisterConfig.class));
            processor.createDiscovery(discoveryDO);
        }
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
        DataChangedEventListener delegateListener = mock(DataChangedEventListener.class);
        doReturn(delegateListener).when(processor).getDiscoveryDataChangedEventListener(any(), any());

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

        processor.createProxySelector(handlerDTO, selectorDTO);

        assertSame(delegateListener, processor.getChangedEventListener("disc-1", "/shenyu/discovery/svc"));

        ArgumentCaptor<ChangedEventListener> watcherCaptor = ArgumentCaptor.forClass(ChangedEventListener.class);
        verify(discoveryRepository, times(1)).watchInstances(eq("/shenyu/discovery/svc"), watcherCaptor.capture());

        ChangedEventListener registered = watcherCaptor.getValue();
        registered.onEvent("/k", "v-add", ChangedEventListener.Event.ADDED);
        registered.onEvent("/k", "v-upd", ChangedEventListener.Event.UPDATED);
        registered.onEvent("/k", "v-del", ChangedEventListener.Event.DELETED);
        registered.onEvent("/k", "v-ign", ChangedEventListener.Event.IGNORED);

        ArgumentCaptor<DiscoveryDataChangedEvent> discoveryEvents = ArgumentCaptor.forClass(DiscoveryDataChangedEvent.class);
        verify(delegateListener, times(4)).onChange(discoveryEvents.capture());
        List<DiscoveryDataChangedEvent> captured = discoveryEvents.getAllValues();
        assertEquals(DiscoveryDataChangedEvent.Event.ADDED, captured.get(0).getEvent());
        assertEquals(DiscoveryDataChangedEvent.Event.UPDATED, captured.get(1).getEvent());
        assertEquals(DiscoveryDataChangedEvent.Event.DELETED, captured.get(2).getEvent());
        assertEquals(DiscoveryDataChangedEvent.Event.IGNORED, captured.get(3).getEvent());

        ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher, times(1)).publishEvent(eventCaptor.capture());
        assertEquals(ConfigGroupEnum.PROXY_SELECTOR, eventCaptor.getValue().getGroupKey());
        assertEquals(1, eventCaptor.getValue().getSource().size());
    }

    @Test
    public void testCreateProxySelectorReusesCachedKeyWithoutRewatching() {
        DataChangedEventListener delegateListener = mock(DataChangedEventListener.class);
        doReturn(delegateListener).when(processor).getDiscoveryDataChangedEventListener(any(), any());

        DiscoveryHandlerDTO handlerDTO = new DiscoveryHandlerDTO();
        handlerDTO.setId("handler-2");
        handlerDTO.setDiscoveryId("disc-1");
        handlerDTO.setListenerNode("/shenyu/discovery/app");
        handlerDTO.setHandler("{}");

        ProxySelectorDTO firstSelector = new ProxySelectorDTO();
        firstSelector.setId("sel-1");
        firstSelector.setName("app-sel-1");
        firstSelector.setPluginName("divide");
        firstSelector.setNamespaceId("ns-1");

        processor.createProxySelector(handlerDTO, firstSelector);

        ProxySelectorDTO secondSelector = new ProxySelectorDTO();
        secondSelector.setId("sel-2");
        secondSelector.setName("app-sel-2");
        secondSelector.setPluginName("divide");
        secondSelector.setNamespaceId("ns-1");

        processor.createProxySelector(handlerDTO, secondSelector);

        verify(discoveryRepository, times(1)).watchInstances(eq("/shenyu/discovery/app"), any(ChangedEventListener.class));
        ArgumentCaptor<DiscoverySyncData> syncDataCaptor = ArgumentCaptor.forClass(DiscoverySyncData.class);
        verify(delegateListener, times(1)).addListener(syncDataCaptor.capture());
        assertEquals("sel-2", syncDataCaptor.getValue().getSelectorId());
        assertEquals("divide", syncDataCaptor.getValue().getPluginName());
    }
}

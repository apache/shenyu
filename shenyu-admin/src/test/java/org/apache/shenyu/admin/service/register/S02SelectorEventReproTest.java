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

package org.apache.shenyu.admin.service.register;

import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.mapper.NamespacePluginRelMapper;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.mapper.SelectorMapper;
import org.apache.shenyu.admin.model.entity.PluginDO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.model.vo.NamespacePluginVO;
import org.apache.shenyu.admin.service.DiscoveryService;
import org.apache.shenyu.admin.service.DiscoveryUpstreamService;
import org.apache.shenyu.admin.service.SelectorService;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Reproduction probe for S02: registration selector handle writes do not publish SELECTOR events.
 */
public final class S02SelectorEventReproTest {

    private static final String NAMESPACE = Constants.SYS_DEFAULT_NAMESPACE_ID;

    private static final String SELECTOR_ID = "s1";

    private static final String SELECTOR_NAME = "selector-register";

    private ShenyuClientRegisterDivideServiceImpl service;

    private SelectorService selectorService;

    private SelectorMapper selectorMapper;

    private PluginMapper pluginMapper;

    private NamespacePluginRelMapper namespacePluginRelMapper;

    private DiscoveryService discoveryService;

    private DiscoveryUpstreamService discoveryUpstreamService;

    private List<DataChangedEvent> events;

    @BeforeEach
    public void setUp() {
        service = spy(new ShenyuClientRegisterDivideServiceImpl());
        selectorService = mock(SelectorService.class);
        selectorMapper = mock(SelectorMapper.class);
        pluginMapper = mock(PluginMapper.class);
        namespacePluginRelMapper = mock(NamespacePluginRelMapper.class);
        discoveryService = mock(DiscoveryService.class);
        discoveryUpstreamService = mock(DiscoveryUpstreamService.class);
        final ApplicationEventPublisher eventPublisher = mock(ApplicationEventPublisher.class);
        events = new ArrayList<>();

        ReflectionTestUtils.setField(service, "selectorService", selectorService);
        ReflectionTestUtils.setField(service, "selectorMapper", selectorMapper);
        ReflectionTestUtils.setField(service, "pluginMapper", pluginMapper);
        ReflectionTestUtils.setField(service, "namespacePluginRelMapper", namespacePluginRelMapper);
        ReflectionTestUtils.setField(service, "discoveryService", discoveryService);
        ReflectionTestUtils.setField(service, "discoveryUpstreamService", discoveryUpstreamService);
        ReflectionTestUtils.setField(service, "registrationFencingGuard", mock(RegistrationFencingGuard.class));
        ReflectionTestUtils.setField(service, "eventPublisher", eventPublisher);

        doAnswer(invocation -> {
            events.add(invocation.getArgument(0));
            return null;
        }).when(eventPublisher).publishEvent(any(DataChangedEvent.class));
        doReturn(false).when(service).doSubmit(anyString(), any());

        PluginDO pluginDO = PluginDO.builder().id("p1").name("divide").build();
        when(pluginMapper.selectByName(anyString())).thenReturn(pluginDO);
        when(namespacePluginRelMapper.selectByPluginIdAndNamespaceId(anyString(), anyString())).thenReturn(new NamespacePluginVO());
        when(selectorService.buildByNameAndPluginNameAndNamespaceId(anyString(), anyString(), anyString()))
                .thenReturn(SelectorData.builder().id(SELECTOR_ID).name(SELECTOR_NAME).namespaceId(NAMESPACE).build());
        when(selectorService.updateSelectiveForRegistration(any(SelectorDO.class))).thenReturn(1);
        when(discoveryService.registerDefaultDiscovery(anyString(), anyString(), anyString())).thenReturn("handler-1");
        when(discoveryUpstreamService.findBySelectorId(SELECTOR_ID)).thenReturn(Collections.emptyList());
    }

    @Test
    public void registerUriSelectorHandleUpdateShouldPublishSelectorEvent() {
        when(selectorMapper.findByNameAndPluginNameAndNamespaceIdForUpdate(SELECTOR_NAME, "divide", NAMESPACE))
                .thenReturn(SelectorDO.builder().id(SELECTOR_ID).selectorName(SELECTOR_NAME).pluginId("p1")
                        .namespaceId(NAMESPACE).handle("[]").build());
        URIRegisterDTO uri = URIRegisterDTO.builder().protocol("http://").host("localhost").port(8080).build();

        service.doRegisterURI(SELECTOR_NAME, Collections.singletonList(uri), NAMESPACE);

        List<ConfigGroupEnum> groups = events.stream().map(DataChangedEvent::getGroupKey).collect(Collectors.toList());
        DataChangedEvent selectorEvent = events.stream()
                .filter(event -> ConfigGroupEnum.SELECTOR == event.getGroupKey())
                .findFirst().orElse(null);
        assertNotNull(selectorEvent, "Expected SELECTOR DataChangedEvent after doRegisterURI updated selector.handle; actual groups=" + groups);
        SelectorData selectorData = (SelectorData) selectorEvent.getSource().get(0);
        assertEquals(SELECTOR_ID, selectorData.getId());
        ArgumentCaptor<SelectorDO> updatedSelector = ArgumentCaptor.forClass(SelectorDO.class);
        verify(selectorService).updateSelectiveForRegistration(updatedSelector.capture());
        assertEquals(updatedSelector.getValue().getHandle(), selectorData.getHandle());
        assertNotNull(selectorData.getHandle());
    }

    @Test
    public void offlineSelectorHandleUpdateShouldPublishSelectorEvent() {
        String handle = "[{\"weight\":50,\"warmup\":10,\"protocol\":\"http://\",\"upstreamHost\":\"localhost\","
                + "\"upstreamUrl\":\"localhost:8080\",\"status\":true,\"timestamp\":1637826588267,\"gray\":false}]";
        when(selectorService.findByNameAndPluginNameAndNamespaceIdForUpdate(SELECTOR_NAME, "divide", NAMESPACE))
                .thenReturn(SelectorDO.builder().id(SELECTOR_ID).selectorName(SELECTOR_NAME).pluginId("p1")
                        .namespaceId(NAMESPACE).handle(handle).build());
        URIRegisterDTO uri = URIRegisterDTO.builder().protocol("http://").host("localhost").port(8080).build();

        service.offline(SELECTOR_NAME, Collections.singletonList(uri), NAMESPACE);

        List<ConfigGroupEnum> groups = events.stream().map(DataChangedEvent::getGroupKey).collect(Collectors.toList());
        DataChangedEvent selectorEvent = events.stream()
                .filter(event -> ConfigGroupEnum.SELECTOR == event.getGroupKey())
                .findFirst().orElse(null);
        assertNotNull(selectorEvent, "Expected SELECTOR DataChangedEvent after offline updated selector.handle; actual groups=" + groups);
        SelectorData selectorData = (SelectorData) selectorEvent.getSource().get(0);
        assertEquals(SELECTOR_ID, selectorData.getId());
        assertEquals("[]", selectorData.getHandle());
    }
}

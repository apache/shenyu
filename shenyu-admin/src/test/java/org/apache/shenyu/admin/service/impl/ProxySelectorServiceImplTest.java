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

package org.apache.shenyu.admin.service.impl;

import org.apache.shenyu.admin.discovery.DiscoveryLevel;
import org.apache.shenyu.admin.discovery.DiscoveryProcessor;
import org.apache.shenyu.admin.discovery.DiscoveryProcessorHolder;
import org.apache.shenyu.admin.exception.DiscoveryCredentialPlaceholderException;
import org.apache.shenyu.admin.exception.ValidFailException;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.mapper.DiscoveryHandlerMapper;
import org.apache.shenyu.admin.mapper.DiscoveryMapper;
import org.apache.shenyu.admin.mapper.DiscoveryRelMapper;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.mapper.ProxySelectorMapper;
import org.apache.shenyu.admin.mapper.SelectorMapper;
import org.apache.shenyu.admin.model.dto.DiscoveryDTO;
import org.apache.shenyu.admin.model.dto.DiscoveryHandlerDTO;
import org.apache.shenyu.admin.model.dto.ProxySelectorAddDTO;
import org.apache.shenyu.admin.model.dto.ProxySelectorDTO;
import org.apache.shenyu.admin.model.entity.DiscoveryDO;
import org.apache.shenyu.admin.model.entity.DiscoveryHandlerDO;
import org.apache.shenyu.admin.model.entity.DiscoveryRelDO;
import org.apache.shenyu.admin.model.entity.ProxySelectorDO;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.model.query.ProxySelectorQuery;
import org.apache.shenyu.admin.model.vo.ProxySelectorVO;
import org.apache.shenyu.admin.utils.DiscoveryPropsMasker;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.context.ApplicationEventPublisher;

import java.util.Arrays;
import java.util.Collections;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import org.mockito.ArgumentCaptor;
import org.mockito.InOrder;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.lenient;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link ProxySelectorServiceImpl} namespace validation on create.
 */
@ExtendWith(MockitoExtension.class)
public final class ProxySelectorServiceImplTest {

    @Mock
    private ProxySelectorMapper proxySelectorMapper;

    @Mock
    private DiscoveryMapper discoveryMapper;

    @Mock
    private DiscoveryRelMapper discoveryRelMapper;

    @Mock
    private DiscoveryUpstreamMapper discoveryUpstreamMapper;

    @Mock
    private DiscoveryHandlerMapper discoveryHandlerMapper;

    @Mock
    private DiscoveryProcessorHolder discoveryProcessorHolder;

    @Mock
    private DiscoveryProcessor discoveryProcessor;

    @Mock
    private ApplicationEventPublisher eventPublisher;

    @Mock
    private SelectorMapper selectorMapper;

    @InjectMocks
    private ProxySelectorServiceImpl proxySelectorService;

    @Test
    public void createRejectsDiscoveryFromAnotherNamespace() {
        final ProxySelectorAddDTO dto = buildAddDto("namespace-a", "discovery-1");
        DiscoveryDO foreignDiscovery = new DiscoveryDO();
        foreignDiscovery.setId("discovery-1");
        foreignDiscovery.setNamespaceId("namespace-b");
        foreignDiscovery.setDiscoveryType("zookeeper");
        when(proxySelectorMapper.insert(any())).thenReturn(1);
        when(discoveryMapper.selectById("discovery-1")).thenReturn(foreignDiscovery);

        assertThrows(ValidFailException.class, () -> proxySelectorService.create(dto));
        verifyNoInteractions(discoveryHandlerMapper, discoveryRelMapper);
    }

    @Test
    public void createRejectsUnknownDiscoveryId() {
        final ProxySelectorAddDTO dto = buildAddDto("namespace-a", "missing-discovery");
        when(proxySelectorMapper.insert(any())).thenReturn(1);
        when(discoveryMapper.selectById("missing-discovery")).thenReturn(null);

        assertThrows(ValidFailException.class, () -> proxySelectorService.create(dto));
        verifyNoInteractions(discoveryHandlerMapper, discoveryRelMapper);
    }

    @Test
    public void createAcceptsDiscoveryFromSameNamespace() {
        final ProxySelectorAddDTO dto = buildAddDto("namespace-a", "discovery-1");
        DiscoveryDO ownDiscovery = new DiscoveryDO();
        ownDiscovery.setId("discovery-1");
        ownDiscovery.setNamespaceId("namespace-a");
        ownDiscovery.setDiscoveryType("zookeeper");
        when(proxySelectorMapper.insert(any())).thenReturn(1);
        when(discoveryMapper.selectById("discovery-1")).thenReturn(ownDiscovery);
        lenient().when(discoveryProcessorHolder.chooseProcessor(anyString())).thenReturn(discoveryProcessor);
        lenient().when(discoveryHandlerMapper.insertSelective(any())).thenReturn(1);
        lenient().when(discoveryRelMapper.insertSelective(any())).thenReturn(1);

        assertEquals(ShenyuResultMessage.CREATE_SUCCESS, proxySelectorService.create(dto));
        ArgumentCaptor<DiscoveryHandlerDO> handlerCaptor = ArgumentCaptor.forClass(DiscoveryHandlerDO.class);
        verify(discoveryHandlerMapper).insertSelective(handlerCaptor.capture());
        assertEquals("discovery-1", handlerCaptor.getValue().getDiscoveryId());
    }

    private ProxySelectorAddDTO buildAddDto(final String namespaceId, final String discoveryId) {
        ProxySelectorAddDTO dto = new ProxySelectorAddDTO();
        dto.setName("test-proxy-selector");
        dto.setPluginName("tcp");
        dto.setNamespaceId(namespaceId);
        dto.setForwardPort(9295);
        dto.setListenerNode("/shenyu/discovery");
        dto.setProps("{}");
        dto.setHandler("");
        ProxySelectorAddDTO.Discovery discovery = new ProxySelectorAddDTO.Discovery();
        discovery.setId(discoveryId);
        discovery.setDiscoveryType("zookeeper");
        dto.setDiscovery(discovery);
        return dto;
    }

    @Test
    public void updateRejectsDiscoveryFromAnotherNamespace() {
        final ProxySelectorAddDTO dto = buildAddDto("namespace-a", "discovery-1");
        final DiscoveryRelDO relDO = new DiscoveryRelDO();
        relDO.setDiscoveryHandlerId("handler-1");
        final DiscoveryHandlerDO handlerDO = new DiscoveryHandlerDO();
        handlerDO.setId("handler-1");
        handlerDO.setDiscoveryId("discovery-1");
        final DiscoveryDO foreignDiscovery = new DiscoveryDO();
        foreignDiscovery.setId("discovery-1");
        foreignDiscovery.setNamespaceId("namespace-b");
        foreignDiscovery.setDiscoveryType("zookeeper");
        when(discoveryRelMapper.selectByProxySelectorId(any())).thenReturn(relDO);
        when(discoveryHandlerMapper.selectById("handler-1")).thenReturn(handlerDO);
        when(discoveryMapper.selectById("discovery-1")).thenReturn(foreignDiscovery);

        assertThrows(ValidFailException.class, () -> proxySelectorService.update(dto));
        verify(discoveryMapper, never()).updateSelective(any(DiscoveryDO.class));
        verifyNoInteractions(eventPublisher);
    }

    @Test
    public void updateAcceptsDiscoveryFromSameNamespace() {
        final ProxySelectorAddDTO dto = buildAddDto("namespace-a", "discovery-1");
        final DiscoveryRelDO relDO = new DiscoveryRelDO();
        relDO.setDiscoveryHandlerId("handler-1");
        final DiscoveryHandlerDO handlerDO = new DiscoveryHandlerDO();
        handlerDO.setId("handler-1");
        handlerDO.setDiscoveryId("discovery-1");
        final DiscoveryDO ownDiscovery = new DiscoveryDO();
        ownDiscovery.setId("discovery-1");
        ownDiscovery.setNamespaceId("namespace-a");
        ownDiscovery.setDiscoveryType("zookeeper");
        when(discoveryRelMapper.selectByProxySelectorId(any())).thenReturn(relDO);
        when(discoveryHandlerMapper.selectById("handler-1")).thenReturn(handlerDO);
        when(discoveryMapper.selectById("discovery-1")).thenReturn(ownDiscovery);
        lenient().when(discoveryProcessorHolder.chooseProcessor(anyString())).thenReturn(discoveryProcessor);
        lenient().when(proxySelectorMapper.update(any())).thenReturn(1);
        lenient().when(discoveryHandlerMapper.updateSelective(any())).thenReturn(1);
        lenient().when(discoveryMapper.updateSelective(any())).thenReturn(1);

        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, proxySelectorService.update(dto));
        // Without transaction synchronization, a successful update publishes immediately.
        verify(eventPublisher).publishEvent(any(DataChangedEvent.class));
    }

    @Test
    public void createRejectsAMaskedCredentialForANewDiscovery() {
        final ProxySelectorAddDTO dto = buildAddDto("namespace-a", null);
        dto.getDiscovery().setProps("{\"username\":\"nacos\",\"password\":\"******\"}");

        assertThrows(DiscoveryCredentialPlaceholderException.class, () -> proxySelectorService.create(dto));
        assertThrows(DiscoveryCredentialPlaceholderException.class, () -> proxySelectorService.bindingDiscoveryHandler(dto));

        verifyNoInteractions(proxySelectorMapper, discoveryMapper, discoveryHandlerMapper, discoveryProcessor);
    }

    @Test
    public void createAcceptsAMaskedCredentialOfAStoredDiscovery() {
        final DiscoveryDO stored = buildSelectorDiscovery("discovery-1");
        stored.setNamespaceId("namespace-a");
        when(proxySelectorMapper.insert(any())).thenReturn(1);
        when(discoveryMapper.selectById("discovery-1")).thenReturn(stored);
        when(discoveryProcessorHolder.chooseProcessor(any())).thenReturn(discoveryProcessor);
        final ProxySelectorAddDTO dto = buildAddDto("namespace-a", "discovery-1");
        dto.getDiscovery().setProps("{\"password\":\"******\"}");

        assertEquals(ShenyuResultMessage.CREATE_SUCCESS, proxySelectorService.create(dto));

        verify(discoveryMapper, never()).insertSelective(any());
        verify(discoveryMapper, never()).updateSelective(any());
    }

    @ParameterizedTest
    @CsvSource(delimiter = '|', quoteCharacter = '`', value = {
        "{\"username\":\"nacos\",\"password\":\"secret\"} | {\"username\":\"renamed\",\"password\":\"******\"} | {\"username\":\"renamed\",\"password\":\"secret\"}",
        "{\"password\":\"secret\"} | {\"password\":\"changed\"} | {\"password\":\"changed\"}",
        "{\"password\":\"secret\"} | {\"groupName\":\"******\",\"password\":\"secret\"} | {\"groupName\":\"******\",\"password\":\"secret\"}",
        "{\"password\":\"******\"} | {\"password\":\"******\"} | {\"password\":\"******\"}",
        "not-json | {\"password\":\"changed\"} | {\"password\":\"changed\"}",
        "{\"password\":\"secret\"} | |"
    })
    public void updateStoresTheSubmittedPropsWithTheStoredCredential(final String storedProps, final String submittedProps, final String expected) {
        final DiscoveryDO stored = mockStoredDiscovery(storedProps);
        when(discoveryProcessorHolder.chooseProcessor(anyString())).thenReturn(discoveryProcessor);
        final ProxySelectorAddDTO dto = buildAddDto("namespace-a", "discovery-1");
        dto.getDiscovery().setProps(submittedProps);

        proxySelectorService.update(dto);

        verify(discoveryMapper).updateSelective(stored);
        assertTrue(DiscoveryPropsMasker.propsEqual(expected, stored.getProps()), stored.getProps());
    }

    @ParameterizedTest
    @ValueSource(strings = {"{\"username\":\"nacos\"}", "not-json", ""})
    public void updateRejectsAPlaceholderWithoutAStoredCredential(final String storedProps) {
        mockStoredDiscovery(storedProps);
        final ProxySelectorAddDTO dto = buildAddDto("namespace-a", "discovery-1");
        dto.getDiscovery().setProps("{\"username\":\"nacos\",\"password\":\"******\"}");

        assertThrows(DiscoveryCredentialPlaceholderException.class, () -> proxySelectorService.update(dto));

        verify(proxySelectorMapper, never()).update(any());
        verify(discoveryMapper, never()).updateSelective(any());
    }

    private DiscoveryDO mockStoredDiscovery(final String props) {
        final DiscoveryRelDO relDO = new DiscoveryRelDO();
        relDO.setDiscoveryHandlerId("handler-1");
        final DiscoveryHandlerDO handlerDO = new DiscoveryHandlerDO();
        handlerDO.setId("handler-1");
        handlerDO.setDiscoveryId("discovery-1");
        final DiscoveryDO stored = new DiscoveryDO();
        stored.setId("discovery-1");
        stored.setNamespaceId("namespace-a");
        stored.setDiscoveryType("nacos");
        stored.setProps(props);
        when(discoveryRelMapper.selectByProxySelectorId(any())).thenReturn(relDO);
        when(discoveryHandlerMapper.selectById("handler-1")).thenReturn(handlerDO);
        when(discoveryMapper.selectById("discovery-1")).thenReturn(stored);
        return stored;
    }

    @Test
    public void listByPageMasksDiscoveryCredentials() {
        final ProxySelectorDO proxySelectorDO = new ProxySelectorDO();
        proxySelectorDO.setId("ps-1");
        proxySelectorDO.setName("tcp-selector");
        proxySelectorDO.setNamespaceId("default");
        final DiscoveryRelDO relDO = new DiscoveryRelDO();
        relDO.setProxySelectorId("ps-1");
        relDO.setDiscoveryHandlerId("handler-1");
        final DiscoveryHandlerDO handlerDO = new DiscoveryHandlerDO();
        handlerDO.setId("handler-1");
        handlerDO.setDiscoveryId("discovery-1");
        final DiscoveryDO discoveryDO = new DiscoveryDO();
        discoveryDO.setId("discovery-1");
        discoveryDO.setDiscoveryName("nacos-discovery");
        discoveryDO.setDiscoveryType("nacos");
        discoveryDO.setNamespaceId("default");
        discoveryDO.setProps("{\"username\":\"nacos\",\"password\":\"secret\"}");
        when(proxySelectorMapper.selectByQuery(any())).thenReturn(Collections.singletonList(proxySelectorDO));
        when(discoveryRelMapper.selectByProxySelectorIds(any())).thenReturn(Collections.singletonList(relDO));
        when(discoveryHandlerMapper.selectByIds(any())).thenReturn(Collections.singletonList(handlerDO));
        when(discoveryMapper.selectByIds(any())).thenReturn(Collections.singletonList(discoveryDO));
        when(discoveryUpstreamMapper.selectByDiscoveryHandlerIds(any())).thenReturn(Collections.emptyList());

        final CommonPager<ProxySelectorVO> page = proxySelectorService.listByPage(
                new ProxySelectorQuery(null, new PageParameter(1, 10), "default"));

        assertEquals(1, page.getDataList().size());
        final DiscoveryDTO discovery = page.getDataList().get(0).getDiscovery();
        assertNotNull(discovery);
        assertTrue(discovery.getProps().contains("******"));
        assertFalse(discovery.getProps().contains("secret"));
    }

    @Test
    public void deleteKeepsDiscoverySharedWithAnotherProxySelector() {
        final DiscoveryHandlerDO handlerDO = buildHandler("handler-1", "discovery-1");
        final DiscoveryHandlerDO otherHandlerDO = buildHandler("handler-2", "discovery-1");
        final ProxySelectorDO proxySelectorDO = buildProxySelector("ps-1");
        final DiscoveryDO discoveryDO = buildSelectorDiscovery("discovery-1");
        when(discoveryHandlerMapper.selectByProxySelectorId("ps-1")).thenReturn(handlerDO);
        when(proxySelectorMapper.selectById("ps-1")).thenReturn(proxySelectorDO);
        when(discoveryMapper.selectById("discovery-1")).thenReturn(discoveryDO);
        when(discoveryProcessorHolder.chooseProcessor("zookeeper")).thenReturn(discoveryProcessor);
        when(discoveryHandlerMapper.selectByDiscoveryId("discovery-1")).thenReturn(Arrays.asList(handlerDO, otherHandlerDO));
        when(discoveryHandlerMapper.delete("handler-1")).thenReturn(1);
        when(proxySelectorMapper.deleteByIds(Collections.singletonList("ps-1"))).thenReturn(1);

        assertEquals(ShenyuResultMessage.DELETE_SUCCESS, proxySelectorService.delete(Collections.singletonList("ps-1")));

        verify(discoveryProcessor, never()).removeDiscovery(any());
        verify(discoveryMapper, never()).delete(anyString(), anyString());
        final ArgumentCaptor<DiscoveryHandlerDTO> handlerCaptor = ArgumentCaptor.forClass(DiscoveryHandlerDTO.class);
        final ArgumentCaptor<ProxySelectorDTO> selectorCaptor = ArgumentCaptor.forClass(ProxySelectorDTO.class);
        verify(discoveryProcessor).removeProxySelector(handlerCaptor.capture(), selectorCaptor.capture());
        assertEquals("handler-1", handlerCaptor.getValue().getId());
        assertEquals("discovery-1", handlerCaptor.getValue().getDiscoveryId());
        assertEquals("ps-1", selectorCaptor.getValue().getId());
        verify(discoveryHandlerMapper).delete("handler-1");
        verify(discoveryUpstreamMapper).deleteByDiscoveryHandlerId("handler-1");
        verify(discoveryRelMapper).deleteByDiscoveryHandlerId("handler-1");
    }

    @Test
    public void deleteRemovesDiscoveryWhenLastProxySelectorIsDeleted() {
        final DiscoveryHandlerDO handlerDO = buildHandler("handler-1", "discovery-1");
        final ProxySelectorDO proxySelectorDO = buildProxySelector("ps-1");
        final DiscoveryDO discoveryDO = buildSelectorDiscovery("discovery-1");
        when(discoveryHandlerMapper.selectByProxySelectorId("ps-1")).thenReturn(handlerDO);
        when(proxySelectorMapper.selectById("ps-1")).thenReturn(proxySelectorDO);
        when(discoveryMapper.selectById("discovery-1")).thenReturn(discoveryDO);
        when(discoveryProcessorHolder.chooseProcessor("zookeeper")).thenReturn(discoveryProcessor);
        when(discoveryHandlerMapper.selectByDiscoveryId("discovery-1")).thenReturn(Collections.singletonList(handlerDO));
        when(discoveryHandlerMapper.delete("handler-1")).thenReturn(1);
        when(proxySelectorMapper.deleteByIds(Collections.singletonList("ps-1"))).thenReturn(1);

        assertEquals(ShenyuResultMessage.DELETE_SUCCESS, proxySelectorService.delete(Collections.singletonList("ps-1")));

        verify(discoveryProcessor).removeDiscovery(discoveryDO);
        verify(discoveryMapper).delete("discovery-1", "default");
    }

    @Test
    public void deleteKeepsSharedDiscoveryUntilLastProxySelectorInBatch() {
        final DiscoveryHandlerDO handlerDO = buildHandler("handler-1", "discovery-1");
        final DiscoveryHandlerDO otherHandlerDO = buildHandler("handler-2", "discovery-1");
        final DiscoveryDO discoveryDO = buildSelectorDiscovery("discovery-1");
        when(discoveryHandlerMapper.selectByProxySelectorId("ps-1")).thenReturn(handlerDO);
        when(discoveryHandlerMapper.selectByProxySelectorId("ps-2")).thenReturn(otherHandlerDO);
        when(proxySelectorMapper.selectById("ps-1")).thenReturn(buildProxySelector("ps-1"));
        when(proxySelectorMapper.selectById("ps-2")).thenReturn(buildProxySelector("ps-2"));
        when(discoveryMapper.selectById("discovery-1")).thenReturn(discoveryDO);
        when(discoveryProcessorHolder.chooseProcessor("zookeeper")).thenReturn(discoveryProcessor);
        when(discoveryHandlerMapper.selectByDiscoveryId("discovery-1"))
                .thenReturn(Arrays.asList(handlerDO, otherHandlerDO), Collections.singletonList(otherHandlerDO));
        when(discoveryHandlerMapper.delete("handler-1")).thenReturn(1);
        when(discoveryHandlerMapper.delete("handler-2")).thenReturn(1);
        when(proxySelectorMapper.deleteByIds(Arrays.asList("ps-1", "ps-2"))).thenReturn(2);

        assertEquals(ShenyuResultMessage.DELETE_SUCCESS, proxySelectorService.delete(Arrays.asList("ps-1", "ps-2")));

        final InOrder inOrder = inOrder(discoveryProcessor);
        inOrder.verify(discoveryProcessor, times(2)).removeProxySelector(any(DiscoveryHandlerDTO.class), any(ProxySelectorDTO.class));
        inOrder.verify(discoveryProcessor).removeDiscovery(discoveryDO);
        verify(discoveryProcessor).removeDiscovery(discoveryDO);
        verify(discoveryMapper).delete("discovery-1", "default");
        verify(discoveryHandlerMapper).delete("handler-1");
        verify(discoveryHandlerMapper).delete("handler-2");
        verify(discoveryUpstreamMapper).deleteByDiscoveryHandlerId("handler-1");
        verify(discoveryUpstreamMapper).deleteByDiscoveryHandlerId("handler-2");
        verify(discoveryRelMapper).deleteByDiscoveryHandlerId("handler-1");
        verify(discoveryRelMapper).deleteByDiscoveryHandlerId("handler-2");
    }

    private DiscoveryHandlerDO buildHandler(final String id, final String discoveryId) {
        final DiscoveryHandlerDO handlerDO = new DiscoveryHandlerDO();
        handlerDO.setId(id);
        handlerDO.setDiscoveryId(discoveryId);
        return handlerDO;
    }

    private ProxySelectorDO buildProxySelector(final String id) {
        final ProxySelectorDO proxySelectorDO = new ProxySelectorDO();
        proxySelectorDO.setId(id);
        proxySelectorDO.setNamespaceId("default");
        return proxySelectorDO;
    }

    private DiscoveryDO buildSelectorDiscovery(final String id) {
        final DiscoveryDO discoveryDO = new DiscoveryDO();
        discoveryDO.setId(id);
        discoveryDO.setDiscoveryType("zookeeper");
        discoveryDO.setDiscoveryLevel(DiscoveryLevel.SELECTOR.getCode());
        discoveryDO.setNamespaceId("default");
        return discoveryDO;
    }
}

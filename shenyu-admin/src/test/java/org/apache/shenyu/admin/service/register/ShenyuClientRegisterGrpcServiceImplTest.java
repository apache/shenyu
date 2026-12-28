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

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.model.entity.MetaDataDO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.service.DiscoveryUpstreamService;
import org.apache.shenyu.admin.service.SelectorService;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.admin.service.impl.MetaDataServiceImpl;
import org.apache.shenyu.admin.utils.CommonUpstreamUtils;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.selector.GrpcUpstream;
import org.apache.shenyu.common.dto.convert.selector.TarsUpstream;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.PluginNameAdapter;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.apache.shenyu.register.common.enums.EventType;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.InOrder;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.test.util.ReflectionTestUtils;

import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
    
/**
 * Test cases for {@link ShenyuClientRegisterGrpcServiceImpl}.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class ShenyuClientRegisterGrpcServiceImplTest {
    
    @InjectMocks
    private ShenyuClientRegisterGrpcServiceImpl shenyuClientRegisterGrpcService;
    
    @Mock
    private MetaDataServiceImpl metaDataService;

    @Test
    public void testRpcType() {
        assertEquals(RpcTypeEnum.GRPC.getName(), shenyuClientRegisterGrpcService.rpcType());
    }
    
    @Test
    public void testSelectorHandler() {
        MetaDataRegisterDTO metaDataRegisterDTO = MetaDataRegisterDTO.builder().build();
        assertEquals(StringUtils.EMPTY, shenyuClientRegisterGrpcService.selectorHandler(metaDataRegisterDTO));
    }
    
    @Test
    public void testRuleHandler() {
        assertEquals(StringUtils.EMPTY, shenyuClientRegisterGrpcService.ruleHandler());
    }
    
    @Test
    public void testRegisterMetadata() {
        MetaDataDO metaDataDO = MetaDataDO.builder().build();
        when(metaDataService.findByPathAndNamespaceId(any(), any())).thenReturn(metaDataDO);
        MetaDataRegisterDTO metaDataDTO = MetaDataRegisterDTO
                .builder()
                .path("/test")
                .namespaceId(SYS_DEFAULT_NAMESPACE_ID)
                .build();
        shenyuClientRegisterGrpcService.registerMetadata(metaDataDTO);
        verify(metaDataService).findByPathAndNamespaceId("/test", SYS_DEFAULT_NAMESPACE_ID);
        verify(metaDataService).saveOrUpdateMetaData(metaDataDO, metaDataDTO);
    }

    @Test
    public void testBuildHandle() {
        shenyuClientRegisterGrpcService = spy(shenyuClientRegisterGrpcService);

        final String returnStr = "[{upstreamUrl='localhost:8090',weight=1,status=true,timestamp=1637826588267,\"gray\":false},"
                + "{upstreamUrl='localhost:8091',weight=2,status=true,timestamp=1637826588267,\"gray\":false}]";
        final String expected = "[{\"weight\":1,\"upstreamUrl\":\"localhost:8090\",\"status\":true,\"timestamp\":1637826588267,\"gray\":false},"
                + "{\"weight\":2,\"upstreamUrl\":\"localhost:8091\",\"status\":true,\"timestamp\":1637826588267,\"gray\":false}]";

        List<URIRegisterDTO> list = new ArrayList<>();
        list.add(URIRegisterDTO.builder().appName("test1").rpcType(RpcTypeEnum.GRPC.getName()).host("localhost").port(8090).build());
        SelectorDO selectorDO = mock(SelectorDO.class);
        when(selectorDO.getHandle()).thenReturn(returnStr);
        doReturn(false).when(shenyuClientRegisterGrpcService).doSubmit(any(), any());
        String actual = shenyuClientRegisterGrpcService.buildHandle(list, selectorDO);
        List<TarsUpstream> expectedList = GsonUtils.getInstance().fromCurrentList(expected, TarsUpstream.class);
        List<TarsUpstream> actualList = GsonUtils.getInstance().fromCurrentList(actual, TarsUpstream.class);
        assertEquals(expectedList, actualList);
        List<TarsUpstream> resultList = GsonUtils.getInstance().fromCurrentList(actual, TarsUpstream.class);
        assertEquals(resultList.size(), 2);

        list.clear();
        list.add(URIRegisterDTO.builder().appName("test1").rpcType(RpcTypeEnum.GRPC.getName()).host("localhost").port(8092).build());
        selectorDO = mock(SelectorDO.class);
        when(selectorDO.getHandle()).thenReturn(returnStr);
        doReturn(false).when(shenyuClientRegisterGrpcService).doSubmit(any(), any());
        actual = shenyuClientRegisterGrpcService.buildHandle(list, selectorDO);
        resultList = GsonUtils.getInstance().fromCurrentList(actual, TarsUpstream.class);
        assertEquals(resultList.size(), 3);

        list.clear();
        list.add(URIRegisterDTO.builder().appName("test1").rpcType(RpcTypeEnum.GRPC.getName()).host("localhost").port(8090).build());
        doReturn(false).when(shenyuClientRegisterGrpcService).doSubmit(any(), any());
        selectorDO = mock(SelectorDO.class);
        actual = shenyuClientRegisterGrpcService.buildHandle(list, selectorDO);
        resultList = GsonUtils.getInstance().fromCurrentList(actual, TarsUpstream.class);
        assertEquals(resultList.size(), 1);
    }
    
    /**
     * The status change of an existing upstream should be written back into the selector handle.
     * see <a href="https://github.com/apache/shenyu/issues/6522">issue #6522</a>
     */
    @Test
    public void testBuildHandleWithStatusChanged() {
        shenyuClientRegisterGrpcService = spy(shenyuClientRegisterGrpcService);

        final String returnStr = "[{upstreamUrl='localhost:8090',weight=1,status=true,timestamp=1637826588267,\"gray\":false},"
                + "{upstreamUrl='localhost:8091',weight=2,status=true,timestamp=1637826588267,\"gray\":false}]";

        List<URIRegisterDTO> list = new ArrayList<>();
        list.add(URIRegisterDTO.builder().appName("test1").rpcType(RpcTypeEnum.GRPC.getName())
                .host("localhost").port(8090).eventType(EventType.DELETED).build());
        SelectorDO selectorDO = mock(SelectorDO.class);
        when(selectorDO.getHandle()).thenReturn(returnStr);
        doReturn(false).when(shenyuClientRegisterGrpcService).doSubmit(any(), any());
        String actual = shenyuClientRegisterGrpcService.buildHandle(list, selectorDO);

        List<GrpcUpstream> resultList = GsonUtils.getInstance().fromCurrentList(actual, GrpcUpstream.class);
        assertEquals(2, resultList.size());
        assertFalse(resultList.get(0).isStatus());
        assertTrue(resultList.get(1).isStatus());
    }

    /**
     * An offline upstream coming back online should be written back into the selector handle as well,
     * and only the re-registered one should be touched.
     * see <a href="https://github.com/apache/shenyu/issues/6522">issue #6522</a>
     */
    @Test
    public void testBuildHandleWithStatusRecovered() {
        shenyuClientRegisterGrpcService = spy(shenyuClientRegisterGrpcService);

        final String returnStr = "[{upstreamUrl='localhost:8090',weight=1,status=false,timestamp=1637826588267,\"gray\":false},"
                + "{upstreamUrl='localhost:8091',weight=2,status=false,timestamp=1637826588267,\"gray\":false}]";

        List<URIRegisterDTO> list = new ArrayList<>();
        list.add(URIRegisterDTO.builder().appName("test1").rpcType(RpcTypeEnum.GRPC.getName())
                .host("localhost").port(8090).build());
        SelectorDO selectorDO = mock(SelectorDO.class);
        when(selectorDO.getHandle()).thenReturn(returnStr);
        doReturn(false).when(shenyuClientRegisterGrpcService).doSubmit(any(), any());
        String actual = shenyuClientRegisterGrpcService.buildHandle(list, selectorDO);

        List<GrpcUpstream> resultList = GsonUtils.getInstance().fromCurrentList(actual, GrpcUpstream.class);
        assertEquals(2, resultList.size());
        assertTrue(resultList.get(0).isStatus());
        assertFalse(resultList.get(1).isStatus());
    }

    @Test
    public void testBuildGrpcUpstreamList() {
        List<URIRegisterDTO> list = new ArrayList<>();
        list.add(URIRegisterDTO.builder().appName("test1").rpcType(RpcTypeEnum.GRPC.getName()).host("localhost").port(8090).build());
        list.add(URIRegisterDTO.builder().appName("test2").rpcType(RpcTypeEnum.GRPC.getName()).host("localhost").port(8091).build());
        try {
            Method testMethod = shenyuClientRegisterGrpcService.getClass().getDeclaredMethod("buildGrpcUpstreamList", List.class);
            testMethod.setAccessible(true);
            List<TarsUpstream> result = (List<TarsUpstream>) testMethod.invoke(shenyuClientRegisterGrpcService, list);
            assertEquals(result.size(), 2);
        } catch (Exception e) {
            throw new ShenyuException(e.getCause());
        }
    }

    @Test
    public void testOfflineCancelsThePendingRetryBeforeItsTransaction() {
        final ShenyuClientRegisterGrpcServiceImpl service = spy(shenyuClientRegisterGrpcService);
        final List<URIRegisterDTO> offlineList = List.of(URIRegisterDTO.builder().host("localhost").port(8090).build());
        doReturn("").when(service).executeRegistrationTransaction(any());

        service.offline("selector", offlineList, "namespace");

        final InOrder order = inOrder(service);
        order.verify(service).cancelPendingRegistration("selector", offlineList, "namespace");
        order.verify(service).executeRegistrationTransaction(any());
    }

    @Test
    public void testFencedOfflineDoesNotWaitForThePendingRetry() {
        final ShenyuClientRegisterGrpcServiceImpl service = spy(shenyuClientRegisterGrpcService);
        final List<URIRegisterDTO> offlineList = List.of(URIRegisterDTO.builder().host("localhost").port(8090).build());
        doReturn("").when(service).executeRegistrationTransaction(any());

        service.offlineWithoutFallback("selector", offlineList, "namespace");

        verify(service, never()).cancelPendingRegistration(any(), any(), any());
        verify(service).executeRegistrationTransaction(any());
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testOfflineRemovesUpstreamFromSelectorHandle() {
        final String namespace = "namespace";
        final String selectorName = "selector";
        final String pluginName = PluginNameAdapter.rpcTypeAdapter(shenyuClientRegisterGrpcService.rpcType());
        final GrpcUpstream removed = CommonUpstreamUtils.buildDefaultGrpcUpstream("localhost", 8090, namespace);
        final GrpcUpstream kept = CommonUpstreamUtils.buildDefaultGrpcUpstream("localhost", 8091, namespace);
        final SelectorDO selectorDO = new SelectorDO();
        selectorDO.setId("selector-id");
        selectorDO.setSelectorName(selectorName);
        selectorDO.setNamespaceId(namespace);
        selectorDO.setHandle(GsonUtils.getInstance().toJson(List.of(removed, kept)));
        final SelectorData selectorData = new SelectorData();
        selectorData.setId("selector-id");
        selectorData.setName(selectorName);
        final SelectorService selectorService = mock(SelectorService.class);
        when(selectorService.findByNameAndPluginNameAndNamespaceIdForUpdate(selectorName, pluginName, namespace)).thenReturn(selectorDO);
        when(selectorService.buildByNameAndPluginNameAndNamespaceId(selectorName, pluginName, namespace)).thenReturn(selectorData);
        final DiscoveryUpstreamService discoveryUpstreamService = mock(DiscoveryUpstreamService.class);
        when(discoveryUpstreamService.findBySelectorId("selector-id")).thenReturn(Collections.emptyList());
        final ApplicationEventPublisher eventPublisher = mock(ApplicationEventPublisher.class);
        ReflectionTestUtils.setField(shenyuClientRegisterGrpcService, "selectorService", selectorService);
        ReflectionTestUtils.setField(shenyuClientRegisterGrpcService, "discoveryUpstreamService", discoveryUpstreamService);
        ReflectionTestUtils.setField(shenyuClientRegisterGrpcService, "eventPublisher", eventPublisher);
        ReflectionTestUtils.setField(shenyuClientRegisterGrpcService, "registrationFencingGuard", mock(RegistrationFencingGuard.class));
        final List<URIRegisterDTO> offlineList = List.of(URIRegisterDTO.builder()
                .host("localhost").port(8090).namespaceId(namespace).build());

        shenyuClientRegisterGrpcService.offlineWithoutFallback(selectorName, offlineList, namespace);

        final List<GrpcUpstream> remaining = GsonUtils.getInstance().fromCurrentList(selectorDO.getHandle(), GrpcUpstream.class);
        assertEquals(1, remaining.size());
        assertEquals(kept.getUpstreamUrl(), remaining.get(0).getUpstreamUrl());
        verify(selectorService).updateSelectiveForRegistration(selectorDO);
        verify(discoveryUpstreamService).deleteBySelectorIdAndUrl("selector-id", removed.getUpstreamUrl());
        final ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher, times(2)).publishEvent(eventCaptor.capture());
        final DataChangedEvent selectorEvent = eventCaptor.getAllValues().stream()
                .filter(event -> ConfigGroupEnum.SELECTOR == event.getGroupKey()).findFirst().orElseThrow();
        assertEquals(DataEventTypeEnum.UPDATE, ReflectionTestUtils.invokeMethod(selectorEvent, "getEventType"));
        final List<SelectorData> selectorDataList = (List<SelectorData>) selectorEvent.getSource();
        assertEquals(1, selectorDataList.size());
        assertEquals(selectorDO.getHandle(), selectorDataList.get(0).getHandle());
        assertTrue(eventCaptor.getAllValues().stream().anyMatch(event -> ConfigGroupEnum.DISCOVER_UPSTREAM == event.getGroupKey()));
    }

    @Test
    public void testOfflineUnknownAddressKeepsSelectorHandle() {
        final String namespace = "namespace";
        final String selectorName = "selector";
        final String pluginName = PluginNameAdapter.rpcTypeAdapter(shenyuClientRegisterGrpcService.rpcType());
        final GrpcUpstream first = CommonUpstreamUtils.buildDefaultGrpcUpstream("localhost", 8090, namespace);
        final GrpcUpstream second = CommonUpstreamUtils.buildDefaultGrpcUpstream("localhost", 8091, namespace);
        final SelectorDO selectorDO = new SelectorDO();
        selectorDO.setId("selector-id");
        selectorDO.setSelectorName(selectorName);
        selectorDO.setNamespaceId(namespace);
        final String originalHandle = GsonUtils.getInstance().toJson(List.of(first, second));
        selectorDO.setHandle(originalHandle);
        final SelectorService selectorService = mock(SelectorService.class);
        when(selectorService.findByNameAndPluginNameAndNamespaceIdForUpdate(selectorName, pluginName, namespace)).thenReturn(selectorDO);
        when(selectorService.buildByNameAndPluginNameAndNamespaceId(selectorName, pluginName, namespace)).thenReturn(new SelectorData());
        final DiscoveryUpstreamService discoveryUpstreamService = mock(DiscoveryUpstreamService.class);
        when(discoveryUpstreamService.findBySelectorId("selector-id")).thenReturn(Collections.emptyList());
        ReflectionTestUtils.setField(shenyuClientRegisterGrpcService, "selectorService", selectorService);
        ReflectionTestUtils.setField(shenyuClientRegisterGrpcService, "discoveryUpstreamService", discoveryUpstreamService);
        ReflectionTestUtils.setField(shenyuClientRegisterGrpcService, "eventPublisher", mock(ApplicationEventPublisher.class));
        ReflectionTestUtils.setField(shenyuClientRegisterGrpcService, "registrationFencingGuard", mock(RegistrationFencingGuard.class));

        shenyuClientRegisterGrpcService.offlineWithoutFallback(selectorName, List.of(URIRegisterDTO.builder()
                .host("localhost").port(8099).namespaceId(namespace).build()), namespace);

        final List<GrpcUpstream> remaining = GsonUtils.getInstance().fromCurrentList(selectorDO.getHandle(), GrpcUpstream.class);
        assertEquals(2, remaining.size());
        assertEquals(originalHandle, selectorDO.getHandle());
    }
}

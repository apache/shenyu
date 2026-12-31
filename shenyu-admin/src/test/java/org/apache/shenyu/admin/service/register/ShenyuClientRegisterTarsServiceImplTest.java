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
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.test.util.ReflectionTestUtils;

import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.List;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doReturn;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.spy;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
    
/**
 * Test cases for {@link ShenyuClientRegisterTarsServiceImpl}.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class ShenyuClientRegisterTarsServiceImplTest {
    
    @InjectMocks
    private ShenyuClientRegisterTarsServiceImpl shenyuClientRegisterTarsService;

    @Mock
    private MetaDataServiceImpl metaDataService;

    @Test
    public void testRpcType() {
        assertEquals(RpcTypeEnum.TARS.getName(), shenyuClientRegisterTarsService.rpcType());
    }
    
    @Test
    public void testSelectorHandler() {
        MetaDataRegisterDTO metaDataRegisterDTO = MetaDataRegisterDTO.builder().build();
        assertEquals(StringUtils.EMPTY, shenyuClientRegisterTarsService.selectorHandler(metaDataRegisterDTO));
    }
    
    @Test
    public void testRuleHandler() {
        assertEquals(StringUtils.EMPTY, shenyuClientRegisterTarsService.ruleHandler());
    }
    
    @Test
    public void testRegisterMetadata() {
        MetaDataDO metaDataDO = MetaDataDO.builder().build();
        String serviceName = "metaDataService";
        String methodName = "registerMetadata";
        when(metaDataService.findByServiceNameAndMethodNameAndNamespaceId(any(), any(), any())).thenReturn(metaDataDO);
        MetaDataRegisterDTO metaDataDTO = MetaDataRegisterDTO
                .builder()
                .serviceName(serviceName)
                .methodName(methodName)
                .namespaceId(SYS_DEFAULT_NAMESPACE_ID)
                .build();
        shenyuClientRegisterTarsService.registerMetadata(metaDataDTO);
        verify(metaDataService).findByServiceNameAndMethodNameAndNamespaceId(serviceName, methodName, SYS_DEFAULT_NAMESPACE_ID);
        verify(metaDataService).saveOrUpdateMetaData(metaDataDO, metaDataDTO);
    }
    
    @Test
    public void testBuildHandle() {
        shenyuClientRegisterTarsService = spy(shenyuClientRegisterTarsService);
    
        final String returnStr = "[{upstreamUrl:'localhost:8090',weight:1,warmup:10,status:true,timestamp:1637826588267,\"gray\":false},"
                + "{upstreamUrl:'localhost:8091',weight:2,warmup:10,status:true,timestamp:1637826588267,\"gray\":false}]";
        final String expected = "[{\"weight\":1,\"warmup\":10,\"upstreamUrl\":\"localhost:8090\",\"status\":true,\"timestamp\":1637826588267,\"gray\":false},"
                + "{\"weight\":2,\"warmup\":10,\"upstreamUrl\":\"localhost:8091\",\"status\":true,\"timestamp\":1637826588267,\"gray\":false}]";
        List<URIRegisterDTO> list = new ArrayList<>();
        list.add(URIRegisterDTO.builder().appName("test1").rpcType(RpcTypeEnum.TARS.getName()).host("localhost").port(8090).build());
        SelectorDO selectorDO = mock(SelectorDO.class);
        when(selectorDO.getHandle()).thenReturn(returnStr);
        doReturn(false).when(shenyuClientRegisterTarsService).doSubmit(any(), any());
        String actual = shenyuClientRegisterTarsService.buildHandle(list, selectorDO);
        List<TarsUpstream> expectedList = GsonUtils.getInstance().fromCurrentList(expected, TarsUpstream.class);
        List<TarsUpstream> actualList = GsonUtils.getInstance().fromCurrentList(actual, TarsUpstream.class);
        assertEquals(expectedList, actualList);
        List<TarsUpstream> resultList = GsonUtils.getInstance().fromCurrentList(actual, TarsUpstream.class);
        assertEquals(resultList.size(), 2);

        list.clear();
        list.add(URIRegisterDTO.builder().appName("test1").rpcType(RpcTypeEnum.TARS.getName()).host("localhost").port(8092).build());
        selectorDO = mock(SelectorDO.class);
        when(selectorDO.getHandle()).thenReturn(returnStr);
        doReturn(false).when(shenyuClientRegisterTarsService).doSubmit(any(), any());
        actual = shenyuClientRegisterTarsService.buildHandle(list, selectorDO);
        resultList = GsonUtils.getInstance().fromCurrentList(actual, TarsUpstream.class);
        assertEquals(resultList.size(), 3);

        list.clear();
        list.add(URIRegisterDTO.builder().appName("test1").rpcType(RpcTypeEnum.TARS.getName()).host("localhost").port(8090).build());
        doReturn(false).when(shenyuClientRegisterTarsService).doSubmit(any(), any());
        selectorDO = mock(SelectorDO.class);
        actual = shenyuClientRegisterTarsService.buildHandle(list, selectorDO);
        resultList = GsonUtils.getInstance().fromCurrentList(actual, TarsUpstream.class);
        assertEquals(resultList.size(), 1);
    }
    
    /**
     * The status change of an existing upstream should be written back into the selector handle.
     * see <a href="https://github.com/apache/shenyu/issues/6522">issue #6522</a>
     */
    @Test
    public void testBuildHandleWithStatusChanged() {
        shenyuClientRegisterTarsService = spy(shenyuClientRegisterTarsService);

        final String returnStr = "[{upstreamUrl:'localhost:8090',weight:1,warmup:10,status:true,timestamp:1637826588267,\"gray\":false},"
                + "{upstreamUrl:'localhost:8091',weight:2,warmup:10,status:true,timestamp:1637826588267,\"gray\":false}]";

        List<URIRegisterDTO> list = new ArrayList<>();
        list.add(URIRegisterDTO.builder().appName("test1").rpcType(RpcTypeEnum.TARS.getName())
                .host("localhost").port(8090).eventType(EventType.DELETED).build());
        SelectorDO selectorDO = mock(SelectorDO.class);
        when(selectorDO.getHandle()).thenReturn(returnStr);
        doReturn(false).when(shenyuClientRegisterTarsService).doSubmit(any(), any());
        String actual = shenyuClientRegisterTarsService.buildHandle(list, selectorDO);

        List<TarsUpstream> resultList = GsonUtils.getInstance().fromCurrentList(actual, TarsUpstream.class);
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
        shenyuClientRegisterTarsService = spy(shenyuClientRegisterTarsService);

        final String returnStr = "[{upstreamUrl:'localhost:8090',weight:1,warmup:10,status:false,timestamp:1637826588267,\"gray\":false},"
                + "{upstreamUrl:'localhost:8091',weight:2,warmup:10,status:false,timestamp:1637826588267,\"gray\":false}]";

        List<URIRegisterDTO> list = new ArrayList<>();
        list.add(URIRegisterDTO.builder().appName("test1").rpcType(RpcTypeEnum.TARS.getName())
                .host("localhost").port(8090).build());
        SelectorDO selectorDO = mock(SelectorDO.class);
        when(selectorDO.getHandle()).thenReturn(returnStr);
        doReturn(false).when(shenyuClientRegisterTarsService).doSubmit(any(), any());
        String actual = shenyuClientRegisterTarsService.buildHandle(list, selectorDO);

        List<TarsUpstream> resultList = GsonUtils.getInstance().fromCurrentList(actual, TarsUpstream.class);
        assertEquals(2, resultList.size());
        assertTrue(resultList.get(0).isStatus());
        assertFalse(resultList.get(1).isStatus());
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testOfflineRemovesUpstreamFromSelectorHandle() {
        final String namespace = "namespace";
        final String selectorName = "selector";
        final String pluginName = PluginNameAdapter.rpcTypeAdapter(shenyuClientRegisterTarsService.rpcType());
        final TarsUpstream removed = CommonUpstreamUtils.buildDefaultTarsUpstream("localhost", 8090);
        final TarsUpstream kept = CommonUpstreamUtils.buildDefaultTarsUpstream("localhost", 8091);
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
        final ApplicationEventPublisher eventPublisher = mock(ApplicationEventPublisher.class);
        ReflectionTestUtils.setField(shenyuClientRegisterTarsService, "selectorService", selectorService);
        ReflectionTestUtils.setField(shenyuClientRegisterTarsService, "discoveryUpstreamService", discoveryUpstreamService);
        ReflectionTestUtils.setField(shenyuClientRegisterTarsService, "eventPublisher", eventPublisher);
        ReflectionTestUtils.setField(shenyuClientRegisterTarsService, "registrationFencingGuard", mock(RegistrationFencingGuard.class));
        final List<URIRegisterDTO> offlineList = List.of(URIRegisterDTO.builder()
                .host("localhost").port(8090).namespaceId(namespace).build());

        shenyuClientRegisterTarsService.offline(selectorName, offlineList, namespace);

        final List<TarsUpstream> remaining = GsonUtils.getInstance().fromCurrentList(selectorDO.getHandle(), TarsUpstream.class);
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
    public void testBuildTarsUpstreamList() {
        List<URIRegisterDTO> list = new ArrayList<>();
        list.add(URIRegisterDTO.builder().appName("test1").rpcType(RpcTypeEnum.TARS.getName()).host("localhost").port(8090).build());
        list.add(URIRegisterDTO.builder().appName("test2").rpcType(RpcTypeEnum.TARS.getName()).host("localhost").port(8091).build());
        try {
            Method testMethod = shenyuClientRegisterTarsService.getClass().getDeclaredMethod("buildTarsUpstreamList", List.class);
            testMethod.setAccessible(true);
            List<TarsUpstream> result = (List<TarsUpstream>) testMethod.invoke(shenyuClientRegisterTarsService, list);
            assertEquals(result.size(), 2);
        } catch (Exception e) {
            throw new ShenyuException(e.getCause());
        }
    }
}

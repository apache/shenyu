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

import com.google.gson.internal.LinkedTreeMap;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.model.entity.MetaDataDO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.service.DiscoveryUpstreamService;
import org.apache.shenyu.admin.service.SelectorService;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.admin.service.impl.MetaDataServiceImpl;
import org.apache.shenyu.admin.service.impl.UpstreamCheckService;
import org.apache.shenyu.admin.utils.CommonUpstreamUtils;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.impl.WebSocketRuleHandle;
import org.apache.shenyu.common.dto.convert.selector.WebSocketUpstream;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.PluginNameAdapter;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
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

import java.util.Arrays;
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
 * Test cases for ShenyuClientRegisterWebSocketServiceImpl.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
class ShenyuClientRegisterWebSocketServiceImplTest {

    @InjectMocks
    private ShenyuClientRegisterWebSocketServiceImpl shenyuClientRegisterWebSocketService;

    @Mock
    private MetaDataServiceImpl metaDataService;

    @Mock
    private UpstreamCheckService upstreamCheckService;

    @Test
    public void testRpcType() {
        assertEquals(RpcTypeEnum.WEB_SOCKET.getName(), shenyuClientRegisterWebSocketService.rpcType());
    }

    @Test
    public void testSelectorHandler() {
        MetaDataRegisterDTO metaDataRegisterDTO = MetaDataRegisterDTO.builder().build();
        assertEquals(StringUtils.EMPTY, shenyuClientRegisterWebSocketService.selectorHandler(metaDataRegisterDTO));
    }

    @Test
    public void testRuleHandler() {
        assertEquals(new WebSocketRuleHandle().toJson(), shenyuClientRegisterWebSocketService.ruleHandler());
    }

    @Test
    public void testRegisterMetadata() {
        MetaDataDO metaDataDO = MetaDataDO.builder().build();
        when(metaDataService.findByPathAndNamespaceId(any(), any())).thenReturn(metaDataDO);
        MetaDataRegisterDTO metaDataDTO = MetaDataRegisterDTO.builder().registerMetaData(true).build();
        shenyuClientRegisterWebSocketService.registerMetadata(metaDataDTO);
        verify(metaDataService).saveOrUpdateMetaData(metaDataDO, metaDataDTO);
    }

    @Test
    public void testBuildHandle() {
        URIRegisterDTO dto = new URIRegisterDTO();
        dto.setPort(8080);
        dto.setHost("host");
        dto.setProtocol("http");
        List<URIRegisterDTO> uriList = Collections.singletonList(dto);
        SelectorDO selectorDO = mock(SelectorDO.class);
        when(upstreamCheckService.checkAndSubmit(any(), any())).thenReturn(true);
        WebSocketUpstream.builder().host("localhost").protocol("http").upstreamUrl("host:8080").weight(50).warmup(10)
                .status(true).build();
        List result = GsonUtils.getInstance().fromJson(shenyuClientRegisterWebSocketService.buildHandle(uriList, selectorDO), List.class);
        LinkedTreeMap<String, Object> webSocketUpstreamResult = (LinkedTreeMap<String, Object>) result.get(0);
        assertEquals(webSocketUpstreamResult.get("host"), "localhost");
        assertEquals(webSocketUpstreamResult.get("url"), "host:8080");
        assertEquals(webSocketUpstreamResult.get("weight"), 50.0);
        assertEquals(webSocketUpstreamResult.get("warmup"), 600000.0);
        assertEquals(webSocketUpstreamResult.get("upstreamHost"), "localhost");
        assertEquals(webSocketUpstreamResult.get("status"), true);

        WebSocketUpstream webSocketUpstreamnew = WebSocketUpstream.builder().host("localhost").protocol("http").upstreamUrl("host:8090").weight(50).warmup(10)
                .status(true).build();
        SelectorDO selectorDO1 = new SelectorDO();
        selectorDO1.setHandle(GsonUtils.getGson().toJson(Collections.singletonList(webSocketUpstreamnew)));
        result = GsonUtils.getInstance().fromJson(shenyuClientRegisterWebSocketService.buildHandle(uriList, selectorDO1), List.class);
        webSocketUpstreamResult = (LinkedTreeMap<String, Object>) result.get(0);
        assertEquals(webSocketUpstreamResult.get("host"), "localhost");
        assertEquals(webSocketUpstreamResult.get("url"), "host:8090");
        assertEquals(webSocketUpstreamResult.get("weight"), 50.0);
        assertEquals(webSocketUpstreamResult.get("warmup"), 10.0);
        assertEquals(webSocketUpstreamResult.get("upstreamHost"), "localhost");
        assertEquals(webSocketUpstreamResult.get("status"), true);
        webSocketUpstreamResult = (LinkedTreeMap<String, Object>) result.get(1);
        assertEquals(webSocketUpstreamResult.get("host"), "localhost");
        assertEquals(webSocketUpstreamResult.get("url"), "host:8080");
        assertEquals(webSocketUpstreamResult.get("weight"), 50.0);
        assertEquals(webSocketUpstreamResult.get("warmup"), 600000.0);
        assertEquals(webSocketUpstreamResult.get("upstreamHost"), "localhost");
        assertEquals(webSocketUpstreamResult.get("status"), true);
    }

    /**
     * An offline upstream coming back online should be written back into the selector handle as well,
     * and only the re-registered one should be touched.
     * see <a href="https://github.com/apache/shenyu/issues/6522">issue #6522</a>
     */
    @Test
    public void testBuildHandleWithStatusRecovered() {
        when(upstreamCheckService.checkAndSubmit(any(), any())).thenReturn(false);
        SelectorDO selectorDO = new SelectorDO();
        selectorDO.setHandle(GsonUtils.getInstance().toJson(Arrays.asList(
                offlineUpstream("host:8080"), offlineUpstream("host:8081"))));

        List<URIRegisterDTO> uriList = Collections.singletonList(URIRegisterDTO.builder()
                .protocol("ws://").host("host").port(8080).namespaceId(SYS_DEFAULT_NAMESPACE_ID).build());
        String actual = shenyuClientRegisterWebSocketService.buildHandle(uriList, selectorDO);

        List<WebSocketUpstream> resultList = GsonUtils.getInstance().fromCurrentList(actual, WebSocketUpstream.class);
        assertEquals(2, resultList.size());
        assertTrue(resultList.get(0).isStatus());
        assertFalse(resultList.get(1).isStatus());
    }

    private static WebSocketUpstream offlineUpstream(final String url) {
        return WebSocketUpstream.builder().host("localhost").protocol("ws://").upstreamUrl(url)
                .weight(50).warmup(10).namespaceId(SYS_DEFAULT_NAMESPACE_ID).status(false).build();
    }

    @Test
    public void testOfflineCancelsThePendingRetryBeforeItsTransaction() {
        final ShenyuClientRegisterWebSocketServiceImpl service = spy(shenyuClientRegisterWebSocketService);
        final List<URIRegisterDTO> offlineList = List.of(URIRegisterDTO.builder().host("localhost").port(8090).build());
        doReturn("").when(service).executeRegistrationTransaction(any());

        service.offline("selector", offlineList, "namespace");

        final InOrder order = inOrder(service);
        order.verify(service).cancelPendingRegistration("selector", offlineList, "namespace");
        order.verify(service).executeRegistrationTransaction(any());
    }

    @Test
    public void testFencedOfflineDoesNotWaitForThePendingRetry() {
        final ShenyuClientRegisterWebSocketServiceImpl service = spy(shenyuClientRegisterWebSocketService);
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
        final String pluginName = PluginNameAdapter.rpcTypeAdapter(shenyuClientRegisterWebSocketService.rpcType());
        final WebSocketUpstream removed = CommonUpstreamUtils.buildWebSocketUpstream("ws://", "localhost", 8090, namespace);
        final WebSocketUpstream kept = CommonUpstreamUtils.buildWebSocketUpstream("ws://", "localhost", 8091, namespace);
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
        ReflectionTestUtils.setField(shenyuClientRegisterWebSocketService, "selectorService", selectorService);
        ReflectionTestUtils.setField(shenyuClientRegisterWebSocketService, "discoveryUpstreamService", discoveryUpstreamService);
        ReflectionTestUtils.setField(shenyuClientRegisterWebSocketService, "eventPublisher", eventPublisher);
        ReflectionTestUtils.setField(shenyuClientRegisterWebSocketService, "registrationFencingGuard", mock(RegistrationFencingGuard.class));
        final List<URIRegisterDTO> offlineList = List.of(URIRegisterDTO.builder()
                .protocol("ws://").host("localhost").port(8090).namespaceId(namespace).build());

        shenyuClientRegisterWebSocketService.offlineWithoutFallback(selectorName, offlineList, namespace);

        final List<WebSocketUpstream> remaining = GsonUtils.getInstance().fromCurrentList(selectorDO.getHandle(), WebSocketUpstream.class);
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
}

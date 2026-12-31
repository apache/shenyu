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
    
package org.apache.shenyu.admin.disruptor.subscriber;
    
import org.apache.shenyu.admin.service.register.ShenyuClientRegisterService;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.apache.shenyu.register.common.enums.EventType;
import org.apache.shenyu.register.common.type.DataType;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
    
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.List;
import java.util.Map;
    
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
    
/**
 * Test cases for {@link URIRegisterExecutorSubscriber}.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public class URIRegisterExecutorSubscriberTest {
    
    @InjectMocks
    private URIRegisterExecutorSubscriber uriRegisterExecutorSubscriber;
    
    @Mock
    private Map<String, ShenyuClientRegisterService> shenyuClientRegisterService;
    
    @Test
    public void testGetType() {
        assertEquals(DataType.URI, uriRegisterExecutorSubscriber.getType());
    }
    
    @Test
    public void testExecutor() {
        List<URIRegisterDTO> list = new ArrayList<>();
        uriRegisterExecutorSubscriber.executor(list);
        assertTrue(list.isEmpty());
        list.add(URIRegisterDTO.builder().rpcType(RpcTypeEnum.HTTP.getName())
                .appName("test").contextPath("/test").namespaceId(Constants.SYS_DEFAULT_NAMESPACE_ID).build());
        ShenyuClientRegisterService service = mock(ShenyuClientRegisterService.class);
        when(shenyuClientRegisterService.get(any())).thenReturn(service);
        uriRegisterExecutorSubscriber.executor(list);
        verify(service).registerURI(any(), any(), any());
    }

    @Test
    public void testExecutorGroupsUrisByNamespace() {
        final String selectorName = "/test";
        final String firstNamespace = "namespace-a";
        final String secondNamespace = "namespace-b";
        List<URIRegisterDTO> list = new ArrayList<>();
        for (EventType eventType : EventType.values()) {
            list.add(URIRegisterDTO.builder().rpcType(RpcTypeEnum.HTTP.getName())
                    .contextPath(selectorName).namespaceId(firstNamespace).eventType(eventType).build());
            list.add(URIRegisterDTO.builder().rpcType(RpcTypeEnum.HTTP.getName())
                    .contextPath(selectorName).namespaceId(secondNamespace).eventType(eventType).build());
        }
        ShenyuClientRegisterService service = mock(ShenyuClientRegisterService.class);
        when(shenyuClientRegisterService.get(RpcTypeEnum.HTTP.getName())).thenReturn(service);

        uriRegisterExecutorSubscriber.executor(list);

        verify(service).registerURI(eq(selectorName), argThat(uris -> belongsToNamespace(uris, firstNamespace)), eq(firstNamespace));
        verify(service).registerURI(eq(selectorName), argThat(uris -> belongsToNamespace(uris, secondNamespace)), eq(secondNamespace));
        verify(service).heartbeat(eq(selectorName), argThat(uris -> belongsToNamespace(uris, firstNamespace)), eq(firstNamespace));
        verify(service).heartbeat(eq(selectorName), argThat(uris -> belongsToNamespace(uris, secondNamespace)), eq(secondNamespace));
        verify(service).offline(eq(selectorName), argThat(uris -> belongsToNamespaceAndEvent(uris, firstNamespace, EventType.OFFLINE)), eq(firstNamespace));
        verify(service).offline(eq(selectorName), argThat(uris -> belongsToNamespaceAndEvent(uris, secondNamespace, EventType.OFFLINE)), eq(secondNamespace));
        verify(service).offline(eq(selectorName), argThat(uris -> belongsToNamespaceAndEvent(uris, firstNamespace, EventType.DELETED)), eq(firstNamespace));
        verify(service).offline(eq(selectorName), argThat(uris -> belongsToNamespaceAndEvent(uris, secondNamespace, EventType.DELETED)), eq(secondNamespace));
        verify(service).draining(eq(selectorName), argThat(uris -> belongsToNamespace(uris, firstNamespace)), eq(firstNamespace));
        verify(service).draining(eq(selectorName), argThat(uris -> belongsToNamespace(uris, secondNamespace)), eq(secondNamespace));
        verify(service).notReady(eq(selectorName), argThat(uris -> belongsToNamespace(uris, firstNamespace)), eq(firstNamespace));
        verify(service).notReady(eq(selectorName), argThat(uris -> belongsToNamespace(uris, secondNamespace)), eq(secondNamespace));
        verify(service).ready(eq(selectorName), argThat(uris -> belongsToNamespace(uris, firstNamespace)), eq(firstNamespace));
        verify(service).ready(eq(selectorName), argThat(uris -> belongsToNamespace(uris, secondNamespace)), eq(secondNamespace));
    }
    
    @Test
    public void testBuildData() {
        try {
            List<URIRegisterDTO> list = new ArrayList<>();
            list.add(URIRegisterDTO.builder().appName("test1").build());
            list.add(URIRegisterDTO.builder().appName("test2").build());
            Method testMethod = uriRegisterExecutorSubscriber.getClass().getDeclaredMethod("buildData", Collection.class);
            testMethod.setAccessible(true);
            Map<String, List<URIRegisterDTO>> result = (Map) testMethod.invoke(uriRegisterExecutorSubscriber, list);
            assertEquals(2, result.size());
            
            list.add(URIRegisterDTO.builder().appName("test1").build());
            result = (Map) testMethod.invoke(uriRegisterExecutorSubscriber, list);
            assertEquals(2, result.size());
        } catch (Exception e) {
            throw new ShenyuException(e.getCause());
        }
    }

    @Test
    public void testExecutorDispatchesDeletedToOffline() {
        URIRegisterDTO deleted = URIRegisterDTO.builder().rpcType(RpcTypeEnum.HTTP.getName())
                .contextPath("/test").namespaceId(Constants.SYS_DEFAULT_NAMESPACE_ID)
                .eventType(EventType.DELETED).build();
        ShenyuClientRegisterService service = mock(ShenyuClientRegisterService.class);
        when(shenyuClientRegisterService.get(RpcTypeEnum.HTTP.getName())).thenReturn(service);

        uriRegisterExecutorSubscriber.executor(Collections.singletonList(deleted));

        verify(service).offline(eq("/test"), argThat(uris -> belongsToNamespaceAndEvent(uris, Constants.SYS_DEFAULT_NAMESPACE_ID, EventType.DELETED)),
                eq(Constants.SYS_DEFAULT_NAMESPACE_ID));
        verify(service, never()).registerURI(any(), any(), any());
    }

    private boolean belongsToNamespace(final List<URIRegisterDTO> uriList, final String namespaceId) {
        return uriList.size() == 1 && namespaceId.equals(uriList.get(0).getNamespaceId());
    }

    private boolean belongsToNamespaceAndEvent(final List<URIRegisterDTO> uriList, final String namespaceId, final EventType eventType) {
        return belongsToNamespace(uriList, namespaceId) && eventType == uriList.get(0).getEventType();
    }
}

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

package org.apache.shenyu.client.apache.dubbo;

import org.apache.dubbo.config.ApplicationConfig;
import org.apache.dubbo.config.ProtocolConfig;
import org.apache.dubbo.config.spring.ServiceBean;
import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.dubbo.common.annotation.ShenyuDubboClient;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.register.common.config.ShenyuClientConfig;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.apache.shenyu.register.common.enums.EventType;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;
import org.springframework.aop.framework.ProxyFactory;
import org.springframework.context.ApplicationContext;
import org.springframework.context.event.ContextRefreshedEvent;
import org.springframework.mock.env.MockEnvironment;

import java.util.List;
import java.util.Map;
import java.util.Properties;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class ApacheDubboServiceBeanListenerTest {

    private final ShenyuClientRegisterEventPublisher publisher = mock(ShenyuClientRegisterEventPublisher.class);

    private final ServiceBean<Object> service = mock();

    private final Properties properties = new Properties();

    @Test
    void registersProxiedServiceOncePerNamespaceUsingDubboDefaults() {
        when(service.getRef()).thenReturn(new ProxyFactory(new Catalog()).getProxy());
        when(service.getInterface()).thenReturn("example.Catalog");
        when(service.getApplication()).thenReturn(new ApplicationConfig("catalog"));
        when(service.getProtocol()).thenReturn(new ProtocolConfig("dubbo", 20880));
        properties.setProperty("port", "-1");
        ApacheDubboServiceBeanListener listener = listener();
        ContextRefreshedEvent event = refreshEvent();
        listener.onApplicationEvent(event);
        listener.onApplicationEvent(event);

        ArgumentCaptor<URIRegisterDTO> uris = ArgumentCaptor.forClass(URIRegisterDTO.class);
        verify(publisher, times(2)).publishEvent(uris.capture());
        assertEquals(List.of("east", "west"), uris.getAllValues().stream().map(URIRegisterDTO::getNamespaceId).toList());
        for (URIRegisterDTO uri : uris.getAllValues()) {
            assertEquals("catalog", uri.getAppName());
            assertEquals(20880, uri.getPort());
            assertEquals(EventType.REGISTER, uri.getEventType());
        }
        ArgumentCaptor<MetaDataRegisterDTO> metadata = ArgumentCaptor.forClass(MetaDataRegisterDTO.class);
        verify(publisher, atLeastOnce()).publishEvent(metadata.capture());
        // Wildcard scanning also sees synthetic methods added by coverage instrumentation.
        List<MetaDataRegisterDTO> registrations = metadata.getAllValues().stream()
                .filter(dto -> "find".equals(dto.getMethodName())).toList();
        assertEquals(List.of("east", "west"), registrations.stream().map(MetaDataRegisterDTO::getNamespaceId).toList());
        for (MetaDataRegisterDTO dto : registrations) {
            assertEquals("/shop/items/find", dto.getPath());
            assertEquals(dto.getPath(), dto.getRuleName());
            assertEquals("example.Catalog", dto.getServiceName());
            assertEquals("java.lang.String,int", dto.getParameterTypes());
            assertEquals(20880, dto.getPort());
        }
    }

    @Test
    void usesConfiguredEndpointAndMethodRule() {
        properties.setProperty("appName", "store");
        properties.setProperty("port", "20900");
        when(service.getRef()).thenReturn(new Orders());
        listener().onApplicationEvent(refreshEvent());

        ArgumentCaptor<MetaDataRegisterDTO> metadata = ArgumentCaptor.forClass(MetaDataRegisterDTO.class);
        verify(publisher, times(2)).publishEvent(metadata.capture());
        MetaDataRegisterDTO dto = metadata.getValue();
        assertEquals("store", dto.getAppName());
        assertEquals(20900, dto.getPort());
        assertEquals("/shop/orders/latest", dto.getPath());
        assertEquals("recent", dto.getRuleName());
        assertFalse(dto.isEnabled());
    }

    @Test
    void rejectsMissingMethod() {
        properties.setProperty("appName", "store");
        ApacheDubboServiceBeanListener listener = listener();
        ShenyuDubboClient annotation = Catalog.class.getAnnotation(ShenyuDubboClient.class);
        assertThrows(ShenyuException.class, () -> listener.buildMetaDataDTO(service, annotation, "/items", Catalog.class, null, "east"));
    }

    private ApacheDubboServiceBeanListener listener() {
        properties.setProperty("contextPath", "/shop");
        properties.setProperty("host", "127.0.0.1");
        ShenyuClientConfig.ClientPropertiesConfig dubbo = new ShenyuClientConfig.ClientPropertiesConfig();
        dubbo.setProps(properties);
        ShenyuClientConfig config = new ShenyuClientConfig();
        config.setClient(Map.of("dubbo", dubbo));
        config.setNamespace("east;west");
        try (MockedStatic<ShenyuClientRegisterEventPublisher> factory = mockStatic(ShenyuClientRegisterEventPublisher.class)) {
            factory.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            return new ApacheDubboServiceBeanListener(config, mock(ShenyuClientRegisterRepository.class));
        }
    }

    private ContextRefreshedEvent refreshEvent() {
        ApplicationContext context = mock(ApplicationContext.class);
        when(context.getBeansOfType(ServiceBean.class)).thenReturn(Map.of("service", service));
        when(context.getEnvironment()).thenReturn(new MockEnvironment());
        return new ContextRefreshedEvent(context);
    }

    @ShenyuDubboClient("/items/**")
    static class Catalog {

        public void find(final String name, final int limit) {
        }
    }

    @ShenyuDubboClient("/orders")
    static class Orders {

        @ShenyuDubboClient(path = "/latest", ruleName = "recent", enabled = false)
        public void latest() {
        }

        public void internal() {
        }
    }
}

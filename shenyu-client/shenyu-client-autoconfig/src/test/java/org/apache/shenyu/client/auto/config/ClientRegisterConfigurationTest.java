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

package org.apache.shenyu.client.auto.config;

import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.core.register.ApiBean;
import org.apache.shenyu.client.core.register.ClientRegisterConfig;
import org.apache.shenyu.client.core.register.registrar.ApiDocRegistrarImpl;
import org.apache.shenyu.client.core.register.registrar.MateDataApiRegistrarImpl;
import org.apache.shenyu.client.core.register.registrar.UriApiRegistrarImplImpl;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.register.client.api.ShenyuClientRegisterRepository;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.apache.shenyu.register.common.type.DataTypeParent;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;
import org.springframework.context.annotation.AnnotationConfigApplicationContext;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class ClientRegisterConfigurationTest {

    @Test
    void testStartsWithoutPrimaryClientRegisterConfig() {
        ShenyuClientRegisterEventPublisher publisher = mock(ShenyuClientRegisterEventPublisher.class);
        try (MockedStatic<ShenyuClientRegisterEventPublisher> singleton = mockStatic(ShenyuClientRegisterEventPublisher.class);
                AnnotationConfigApplicationContext context = new AnnotationConfigApplicationContext()) {
            singleton.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            context.register(NonPrimaryMixedProtocolsConfig.class, ClientRegisterConfiguration.class);
            context.refresh();

            assertNotNull(context.getBean(ApiDocRegistrarImpl.class));

            MateDataApiRegistrarImpl metadataRegistrar = context.getBean(MateDataApiRegistrarImpl.class);
            metadataRegistrar.register(registrableBean(RpcTypeEnum.GRPC));
            metadataRegistrar.register(registrableBean(RpcTypeEnum.WEB_SOCKET));

            UriApiRegistrarImplImpl uriRegistrar = context.getBean(UriApiRegistrarImplImpl.class);
            uriRegistrar.register(registrableBean(RpcTypeEnum.GRPC));
            uriRegistrar.register(registrableBean(RpcTypeEnum.WEB_SOCKET));

            final ArgumentCaptor<DataTypeParent> events = ArgumentCaptor.forClass(DataTypeParent.class);
            verify(publisher, times(4)).publishEvent(events.capture());

            final List<MetaDataRegisterDTO> metadata = events.getAllValues().stream()
                    .filter(MetaDataRegisterDTO.class::isInstance)
                    .map(MetaDataRegisterDTO.class::cast)
                    .toList();
            assertEquals(2, metadata.size());
            assertEquals("/grpc", metadata.get(0).getContextPath());
            assertEquals(50051, metadata.get(0).getPort());
            assertEquals("/ws", metadata.get(1).getContextPath());
            assertEquals(8001, metadata.get(1).getPort());

            final List<URIRegisterDTO> uris = events.getAllValues().stream()
                    .filter(URIRegisterDTO.class::isInstance)
                    .map(URIRegisterDTO.class::cast)
                    .toList();
            assertEquals(2, uris.size());
            assertEquals("/grpc", uris.get(0).getContextPath());
            assertEquals(50051, uris.get(0).getPort());
            assertEquals("/ws", uris.get(1).getContextPath());
            assertEquals(8001, uris.get(1).getPort());
        }
    }

    @Test
    void testStartsWithZeroClientRegisterConfigsAndFailsCleanlyOnMissingProtocol() {
        ShenyuClientRegisterEventPublisher publisher = mock(ShenyuClientRegisterEventPublisher.class);
        try (MockedStatic<ShenyuClientRegisterEventPublisher> singleton = mockStatic(ShenyuClientRegisterEventPublisher.class);
                AnnotationConfigApplicationContext context = new AnnotationConfigApplicationContext()) {
            singleton.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            context.register(RepositoryOnlyConfig.class, ClientRegisterConfiguration.class);
            context.refresh();

            MateDataApiRegistrarImpl metadataRegistrar = context.getBean(MateDataApiRegistrarImpl.class);
            IllegalStateException error = assertThrows(IllegalStateException.class, () -> metadataRegistrar.register(registrableBean(RpcTypeEnum.HTTP)));
            assertTrue(error.getMessage().contains("wired RPC types: []"));
        }
    }

    private static ApiBean registrableBean(final RpcTypeEnum rpcType) {
        ApiBean bean = new ApiBean(rpcType.getName(), "service", new Object(), "/service");
        bean.setStatus(ApiBean.Status.REGISTRABLE_BEAN);
        return bean;
    }

    private static ClientRegisterConfig mockConfig(final RpcTypeEnum rpcType, final String contextPath,
                                                   final String host, final int port, final String protocol) {
        ClientRegisterConfig config = mock(ClientRegisterConfig.class);
        when(config.getRpcTypeEnum()).thenReturn(rpcType);
        when(config.getNamespace()).thenReturn(List.of("default"));
        when(config.getContextPath()).thenReturn(contextPath);
        when(config.getAppName()).thenReturn(rpcType.getName() + "-app");
        when(config.getHost()).thenReturn(host);
        when(config.getPort()).thenReturn(port);
        when(config.getProtocol()).thenReturn(protocol);
        when(config.getAddPrefixed()).thenReturn(false);
        return config;
    }

    @Configuration(proxyBeanMethods = false)
    static class RepositoryOnlyConfig {

        @Bean
        public ShenyuClientRegisterRepository repository() {
            return mock(ShenyuClientRegisterRepository.class);
        }
    }

    @Configuration(proxyBeanMethods = false)
    static class NonPrimaryMixedProtocolsConfig extends RepositoryOnlyConfig {

        @Bean("grpcClientRegisterConfig")
        public ClientRegisterConfig grpcClientRegisterConfig() {
            return mockConfig(RpcTypeEnum.GRPC, "/grpc", "127.0.0.2", 50051, null);
        }

        @Bean("webSocketClientRegisterConfig")
        public ClientRegisterConfig webSocketClientRegisterConfig() {
            return mockConfig(RpcTypeEnum.WEB_SOCKET, "/ws", "127.0.0.3", 8001, "ws://");
        }
    }
}

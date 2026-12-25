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

package org.apache.springboot.starter.client.grpc;

import org.apache.shenyu.client.auto.config.ClientRegisterConfiguration;
import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.core.register.ShenyuClientRegisterRepositoryFactory;
import org.apache.shenyu.client.grpc.server.GrpcServerBuilder;
import org.apache.shenyu.client.grpc.server.GrpcServerRunner;
import org.apache.shenyu.client.springmvc.register.SpringMvcApiBeansExtractor;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.register.client.http.HttpClientRegisterRepository;
import org.apache.shenyu.register.common.config.ShenyuDiscoveryConfig;
import org.apache.shenyu.register.common.dto.DiscoveryConfigRegisterDTO;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.spi.ExtensionLoader;
import org.apache.shenyu.springboot.starter.client.springmvc.ShenyuSpringMvcClientConfiguration;
import org.apache.shenyu.springboot.starter.client.springmvc.ShenyuSpringMvcClientInfoRegisterConfiguration;
import org.apache.shenyu.springboot.starter.client.springmvc.ShenyuSpringMvcDiscoveryConfiguration;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedConstruction;
import org.mockito.MockedStatic;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.autoconfigure.context.ConfigurationPropertiesAutoConfiguration;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.context.event.ContextRefreshedEvent;
import org.springframework.context.support.GenericApplicationContext;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.tuple;
import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockConstruction;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class GrpcDiscoveryConfigTest {

    @Test
    void grpcOnlyRegistersItsOwnSelectorAndAddress() {
        assertGrpcDiscoveryRegistration(false);
    }

    @Test
    void grpcWithSpringMvcRegistersItsOwnSelectorAndAddress() {
        assertGrpcDiscoveryRegistration(false, ShenyuSpringMvcClientConfiguration.class);
    }

    @Test
    void mixedDiscoveryIgnoresChildAndRepeatedRefreshes() {
        assertGrpcDiscoveryRegistration(true, ShenyuSpringMvcClientConfiguration.class, ShenyuSpringMvcDiscoveryConfiguration.class);
    }

    @Test
    void excludedGrpcClientDoesNotBreakMvcDiscovery() {
        final HttpClientRegisterRepository adminRepository = mock(HttpClientRegisterRepository.class);
        final ShenyuInstanceRegisterRepository instanceRepository = mock(ShenyuInstanceRegisterRepository.class);
        ExtensionLoader<ShenyuInstanceRegisterRepository> instanceLoader = mock();
        when(instanceLoader.getJoin("nacos")).thenReturn(instanceRepository);
        try (MockedStatic<ShenyuClientRegisterRepositoryFactory> repositoryFactory = mockStatic(ShenyuClientRegisterRepositoryFactory.class);
                MockedStatic<ShenyuClientRegisterEventPublisher> publisherFactory = mockStatic(ShenyuClientRegisterEventPublisher.class);
                MockedStatic<ExtensionLoader> extensionLoader = mockStatic(ExtensionLoader.class)) {
            repositoryFactory.when(() -> ShenyuClientRegisterRepositoryFactory.newInstance(any())).thenReturn(adminRepository);
            publisherFactory.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(mock(ShenyuClientRegisterEventPublisher.class));
            extensionLoader.when(() -> ExtensionLoader.getExtensionLoader(ShenyuInstanceRegisterRepository.class)).thenReturn(instanceLoader);
            new ApplicationContextRunner()
                    .withBean(HttpClientRegisterRepository.class, () -> adminRepository, definition -> definition.setPrimary(true))
                    .withBean(ShenyuDiscoveryConfig.class, GrpcDiscoveryConfigTest::discoveryConfig)
                    .withConfiguration(AutoConfigurations.of(ConfigurationPropertiesAutoConfiguration.class,
                            ShenyuSpringMvcClientConfiguration.class, ShenyuSpringMvcDiscoveryConfiguration.class,
                            ShenyuGrpcDiscoveryConfiguration.class))
                    .withPropertyValues(
                            "shenyu.register.registerType=http",
                            "shenyu.register.serverLists=http://localhost:9095",
                            "spring.application.name=discovery-test",
                            "shenyu.namespace=mvc-only-test",
                            "shenyu.discovery.register=true",
                            "shenyu.discovery.serverList=127.0.0.1:8848",
                            "shenyu.client.http.props[host]=127.0.0.1",
                            "shenyu.client.http.props[port]=8080",
                            "shenyu.client.http.props[contextPath]=/api")
                    .run(context -> {
                        assertNull(context.getStartupFailure());
                        assertThat(context).doesNotHaveBean(ShenyuGrpcDiscoveryConfiguration.class);
                        ArgumentCaptor<DiscoveryConfigRegisterDTO> discovery = ArgumentCaptor.forClass(DiscoveryConfigRegisterDTO.class);
                        ArgumentCaptor<InstanceEntity> instance = ArgumentCaptor.forClass(InstanceEntity.class);
                        verify(adminRepository).doPersistDiscoveryConfig(discovery.capture());
                        verify(instanceRepository).persistInstance(instance.capture());
                        assertAll(
                                () -> assertEquals(PluginEnum.DIVIDE.getName(), discovery.getValue().getPluginName()),
                                () -> assertEquals("/api", discovery.getValue().getSelectorName()),
                                () -> assertEquals("127.0.0.1", instance.getValue().getHost()),
                                () -> assertEquals(8080, instance.getValue().getPort()));
                    });
        }
    }

    @Test
    void excludedMvcClientDoesNotRegisterDivideDiscoveryOrMvcExtractor() {
        final HttpClientRegisterRepository adminRepository = mock(HttpClientRegisterRepository.class);
        final ShenyuInstanceRegisterRepository instanceRepository = mock(ShenyuInstanceRegisterRepository.class);
        ExtensionLoader<ShenyuInstanceRegisterRepository> instanceLoader = mock();
        when(instanceLoader.getJoin("nacos")).thenReturn(instanceRepository);
        try (MockedStatic<ShenyuClientRegisterRepositoryFactory> repositoryFactory = mockStatic(ShenyuClientRegisterRepositoryFactory.class);
                MockedStatic<ShenyuClientRegisterEventPublisher> publisherFactory = mockStatic(ShenyuClientRegisterEventPublisher.class);
                MockedStatic<ExtensionLoader> extensionLoader = mockStatic(ExtensionLoader.class);
                MockedConstruction<GrpcServerRunner> serverRunner = mockConstruction(GrpcServerRunner.class)) {
            repositoryFactory.when(() -> ShenyuClientRegisterRepositoryFactory.newInstance(any())).thenReturn(adminRepository);
            publisherFactory.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(mock(ShenyuClientRegisterEventPublisher.class));
            extensionLoader.when(() -> ExtensionLoader.getExtensionLoader(ShenyuInstanceRegisterRepository.class)).thenReturn(instanceLoader);
            new ApplicationContextRunner()
                    .withUserConfiguration(ClientRegisterConfiguration.class)
                    .withBean(HttpClientRegisterRepository.class, () -> adminRepository, definition -> definition.setPrimary(true))
                    .withBean(ShenyuDiscoveryConfig.class, GrpcDiscoveryConfigTest::discoveryConfig)
                    .withBean(GrpcServerBuilder.class, () -> mock(GrpcServerBuilder.class))
                    .withConfiguration(AutoConfigurations.of(ConfigurationPropertiesAutoConfiguration.class,
                            ShenyuGrpcDiscoveryConfiguration.class, ShenyuGrpcClientConfiguration.class,
                            ShenyuSpringMvcDiscoveryConfiguration.class, ShenyuSpringMvcClientInfoRegisterConfiguration.class))
                    .withPropertyValues(
                            "shenyu.register.registerType=http",
                            "shenyu.register.serverLists=http://localhost:9095",
                            "spring.application.name=discovery-test",
                            "shenyu.namespace=grpc-only-test",
                            "shenyu.discovery.register=true",
                            "shenyu.discovery.serverList=127.0.0.1:8848",
                            "shenyu.client.grpc.props[host]=127.0.0.2",
                            "shenyu.client.grpc.props[port]=50051",
                            "shenyu.client.grpc.props[ipAndPort]=127.0.0.2:50051",
                            "shenyu.client.grpc.props[contextPath]=/grpc")
                    .run(context -> {
                        assertNull(context.getStartupFailure());
                        assertThat(context)
                                .doesNotHaveBean(ShenyuSpringMvcDiscoveryConfiguration.class)
                                .doesNotHaveBean(SpringMvcApiBeansExtractor.class);
                        ArgumentCaptor<DiscoveryConfigRegisterDTO> discovery = ArgumentCaptor.forClass(DiscoveryConfigRegisterDTO.class);
                        ArgumentCaptor<InstanceEntity> instance = ArgumentCaptor.forClass(InstanceEntity.class);
                        verify(adminRepository).doPersistDiscoveryConfig(discovery.capture());
                        verify(instanceRepository).persistInstance(instance.capture());
                        assertAll(
                                () -> assertEquals(PluginEnum.GRPC.getName(), discovery.getValue().getPluginName()),
                                () -> assertEquals("/grpc", discovery.getValue().getSelectorName()),
                                () -> assertEquals("127.0.0.2", instance.getValue().getHost()),
                                () -> assertEquals(50051, instance.getValue().getPort()));
                    });
        }
    }

    private void assertGrpcDiscoveryRegistration(final boolean mixedDiscovery, final Class<?>... additionalConfigurations) {
        HttpClientRegisterRepository adminRepository = mock(HttpClientRegisterRepository.class);
        ShenyuInstanceRegisterRepository instanceRepository = mock(ShenyuInstanceRegisterRepository.class);
        ExtensionLoader<ShenyuInstanceRegisterRepository> instanceLoader = mock();
        when(instanceLoader.getJoin("nacos")).thenReturn(instanceRepository);
        try (MockedStatic<ShenyuClientRegisterRepositoryFactory> repositoryFactory = mockStatic(ShenyuClientRegisterRepositoryFactory.class);
                MockedStatic<ShenyuClientRegisterEventPublisher> publisherFactory = mockStatic(ShenyuClientRegisterEventPublisher.class);
                MockedStatic<ExtensionLoader> extensionLoader = mockStatic(ExtensionLoader.class);
                MockedConstruction<GrpcServerRunner> serverRunner = mockConstruction(GrpcServerRunner.class)) {
            repositoryFactory.when(() -> ShenyuClientRegisterRepositoryFactory.newInstance(any())).thenReturn(adminRepository);
            publisherFactory.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(mock(ShenyuClientRegisterEventPublisher.class));
            extensionLoader.when(() -> ExtensionLoader.getExtensionLoader(ShenyuInstanceRegisterRepository.class)).thenReturn(instanceLoader);
            new ApplicationContextRunner()
                    .withBean(HttpClientRegisterRepository.class, () -> adminRepository, definition -> definition.setPrimary(true))
                    .withBean(ShenyuDiscoveryConfig.class, GrpcDiscoveryConfigTest::discoveryConfig)
                    .withBean(GrpcServerBuilder.class, () -> mock(GrpcServerBuilder.class))
                    .withConfiguration(AutoConfigurations.of(ConfigurationPropertiesAutoConfiguration.class,
                            ShenyuGrpcClientConfiguration.class, ShenyuGrpcDiscoveryConfiguration.class))
                    .withUserConfiguration(additionalConfigurations)
                    .withPropertyValues(
                            "shenyu.register.registerType=http",
                            "shenyu.register.serverLists=http://localhost:9095",
                            "spring.application.name=discovery-test",
                            "shenyu.namespace=grpc-discovery-test",
                            "shenyu.discovery.register=true",
                            "shenyu.discovery.serverList=127.0.0.1:8848",
                            "shenyu.client.http.props[host]=127.0.0.1",
                            "shenyu.client.http.props[port]=8080",
                            "shenyu.client.http.props[contextPath]=/api",
                            "shenyu.client.grpc.props[host]=127.0.0.2",
                            "shenyu.client.grpc.props[port]=50051",
                            "shenyu.client.grpc.props[ipAndPort]=127.0.0.2:50051",
                            "shenyu.client.grpc.props[contextPath]=/grpc")
                    .run(context -> {
                        assertNull(context.getStartupFailure());
                        ArgumentCaptor<DiscoveryConfigRegisterDTO> discovery = ArgumentCaptor.forClass(DiscoveryConfigRegisterDTO.class);
                        ArgumentCaptor<InstanceEntity> instance = ArgumentCaptor.forClass(InstanceEntity.class);
                        if (mixedDiscovery) {
                            try (GenericApplicationContext child = new GenericApplicationContext(context.getSourceApplicationContext())) {
                                child.refresh();
                            }
                            context.publishEvent(new ContextRefreshedEvent(context.getSourceApplicationContext()));
                            verify(instanceRepository, times(2)).init(any());
                            verify(instanceRepository, times(2)).persistInstance(instance.capture());
                            verify(adminRepository, times(2)).doPersistDiscoveryConfig(discovery.capture());
                            assertThat(discovery.getAllValues()).extracting(DiscoveryConfigRegisterDTO::getNamespaceId).containsOnly("grpc-discovery-test");
                            assertThat(instance.getAllValues()).extracting(InstanceEntity::getHost, InstanceEntity::getPort)
                                    .containsExactlyInAnyOrder(tuple("127.0.0.1", 8080), tuple("127.0.0.2", 50051));
                            assertThat(discovery.getAllValues()).extracting(DiscoveryConfigRegisterDTO::getPluginName, DiscoveryConfigRegisterDTO::getSelectorName)
                                    .containsExactlyInAnyOrder(tuple("divide", "/api"), tuple("grpc", "/grpc"));
                            return;
                        }
                        verify(adminRepository).doPersistDiscoveryConfig(discovery.capture());
                        verify(instanceRepository).persistInstance(instance.capture());
                        assertAll(
                                () -> assertEquals(PluginEnum.GRPC.getName(), discovery.getValue().getPluginName()),
                                () -> assertEquals("grpc-discovery-test", discovery.getValue().getNamespaceId()),
                                () -> assertEquals("/grpc", discovery.getValue().getSelectorName()),
                                () -> assertEquals("127.0.0.2", instance.getValue().getHost()),
                                () -> assertEquals(50051, instance.getValue().getPort()));
                    });
        }
    }

    private static ShenyuDiscoveryConfig discoveryConfig() {
        ShenyuDiscoveryConfig config = new ShenyuDiscoveryConfig();
        config.setServerList("127.0.0.1:8848");
        config.setType("nacos");
        config.setRegisterPath("/discovery-test");
        return config;
    }
}

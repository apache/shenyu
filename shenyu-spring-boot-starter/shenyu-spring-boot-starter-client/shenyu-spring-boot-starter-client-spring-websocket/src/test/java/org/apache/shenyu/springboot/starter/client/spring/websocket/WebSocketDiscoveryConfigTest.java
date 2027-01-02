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

package org.apache.shenyu.springboot.starter.client.spring.websocket;

import org.apache.shenyu.client.core.disruptor.ShenyuClientRegisterEventPublisher;
import org.apache.shenyu.client.core.register.ShenyuClientRegisterRepositoryFactory;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.register.client.http.HttpClientRegisterRepository;
import org.apache.shenyu.register.common.config.ShenyuDiscoveryConfig;
import org.apache.shenyu.register.common.dto.DiscoveryConfigRegisterDTO;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.spi.ExtensionLoader;
import org.apache.shenyu.springboot.starter.client.springmvc.ShenyuSpringMvcClientConfiguration;
import org.apache.shenyu.springboot.starter.client.springmvc.ShenyuSpringMvcDiscoveryConfiguration;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedStatic;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.autoconfigure.context.ConfigurationPropertiesAutoConfiguration;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.context.event.ContextRefreshedEvent;
import org.springframework.context.support.GenericApplicationContext;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.tuple;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class WebSocketDiscoveryConfigTest {

    @Test
    void webSocketOnlyUsesWebSocketContextPath() {
        assertWebSocketDiscoverySelector();
    }

    @Test
    void webSocketWithSpringMvcUsesWebSocketContextPath() {
        assertWebSocketDiscoverySelector(ShenyuSpringMvcClientConfiguration.class);
    }

    @Test
    void mixedDiscoveryIgnoresChildAndRepeatedRefreshes() {
        HttpClientRegisterRepository admin = mock(HttpClientRegisterRepository.class);
        ShenyuInstanceRegisterRepository instances = mock(ShenyuInstanceRegisterRepository.class);
        ExtensionLoader<ShenyuInstanceRegisterRepository> loader = mock();
        when(loader.getJoin("nacos")).thenReturn(instances);
        try (MockedStatic<ShenyuClientRegisterRepositoryFactory> factory = mockStatic(ShenyuClientRegisterRepositoryFactory.class);
                MockedStatic<ShenyuClientRegisterEventPublisher> publisher = mockStatic(ShenyuClientRegisterEventPublisher.class);
                MockedStatic<ExtensionLoader> extensions = mockStatic(ExtensionLoader.class)) {
            factory.when(() -> ShenyuClientRegisterRepositoryFactory.newInstance(any())).thenReturn(admin);
            publisher.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(mock(ShenyuClientRegisterEventPublisher.class));
            extensions.when(() -> ExtensionLoader.getExtensionLoader(ShenyuInstanceRegisterRepository.class)).thenReturn(loader);
            discoveryRunner(admin)
                    .withUserConfiguration(ShenyuSpringMvcClientConfiguration.class, ShenyuSpringMvcDiscoveryConfiguration.class)
                    .withPropertyValues("spring.application.name=test", "shenyu.discovery.register=true", "shenyu.namespace=websocket-test",
                            "shenyu.client.http.props[host]=127.0.0.1", "shenyu.client.http.props[port]=8080",
                            "shenyu.client.websocket.props[host]=127.0.0.2", "shenyu.client.websocket.props[port]=8081")
                    .run(context -> {
                        assertNull(context.getStartupFailure());
                        try (GenericApplicationContext child = new GenericApplicationContext(context.getSourceApplicationContext())) {
                            child.refresh();
                        }
                        context.publishEvent(new ContextRefreshedEvent(context.getSourceApplicationContext()));

                        ArgumentCaptor<InstanceEntity> instance = ArgumentCaptor.forClass(InstanceEntity.class);
                        ArgumentCaptor<DiscoveryConfigRegisterDTO> registration = ArgumentCaptor.forClass(DiscoveryConfigRegisterDTO.class);
                        verify(instances, times(2)).init(any());
                        verify(instances, times(2)).persistInstance(instance.capture());
                        verify(admin, times(2)).doPersistDiscoveryConfig(registration.capture());
                        assertThat(instance.getAllValues()).extracting(InstanceEntity::getHost, InstanceEntity::getPort)
                                .containsExactlyInAnyOrder(tuple("127.0.0.1", 8080), tuple("127.0.0.2", 8081));
                        assertThat(registration.getAllValues()).extracting(DiscoveryConfigRegisterDTO::getNamespaceId).containsOnly("websocket-test");
                        assertThat(registration.getAllValues()).extracting(DiscoveryConfigRegisterDTO::getPluginName, DiscoveryConfigRegisterDTO::getSelectorName)
                                .containsExactlyInAnyOrder(tuple(PluginEnum.DIVIDE.getName(), "/api"), tuple(PluginEnum.WEB_SOCKET.getName(), "/ws"));
                    });
        }
    }

    @Test
    void excludedWebSocketClientDoesNotBreakMvcDiscovery() {
        final HttpClientRegisterRepository admin = mock(HttpClientRegisterRepository.class);
        final ShenyuInstanceRegisterRepository instances = mock(ShenyuInstanceRegisterRepository.class);
        ExtensionLoader<ShenyuInstanceRegisterRepository> loader = mock();
        when(loader.getJoin("nacos")).thenReturn(instances);
        try (MockedStatic<ShenyuClientRegisterRepositoryFactory> factory = mockStatic(ShenyuClientRegisterRepositoryFactory.class);
                MockedStatic<ShenyuClientRegisterEventPublisher> publisher = mockStatic(ShenyuClientRegisterEventPublisher.class);
                MockedStatic<ExtensionLoader> extensions = mockStatic(ExtensionLoader.class)) {
            factory.when(() -> ShenyuClientRegisterRepositoryFactory.newInstance(any())).thenReturn(admin);
            publisher.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(mock(ShenyuClientRegisterEventPublisher.class));
            extensions.when(() -> ExtensionLoader.getExtensionLoader(ShenyuInstanceRegisterRepository.class)).thenReturn(loader);
            new ApplicationContextRunner()
                    .withBean(HttpClientRegisterRepository.class, () -> admin, definition -> definition.setPrimary(true))
                    .withBean(ShenyuDiscoveryConfig.class, this::discoveryConfig)
                    .withConfiguration(AutoConfigurations.of(ConfigurationPropertiesAutoConfiguration.class,
                            ShenyuSpringMvcClientConfiguration.class, ShenyuSpringMvcDiscoveryConfiguration.class,
                            ShenyuSpringWebSocketDiscoveryConfiguration.class))
                    .withPropertyValues(
                            "shenyu.register.registerType=http",
                            "shenyu.register.serverLists=http://localhost:9095",
                            "spring.application.name=test",
                            "shenyu.namespace=mvc-only-test",
                            "shenyu.discovery.register=true",
                            "shenyu.discovery.serverList=127.0.0.1:8848",
                            "shenyu.client.http.props[appName]=test",
                            "shenyu.client.http.props[contextPath]=/api",
                            "shenyu.client.http.props[host]=127.0.0.1",
                            "shenyu.client.http.props[port]=8080")
                    .run(context -> {
                        assertNull(context.getStartupFailure());
                        assertThat(context).doesNotHaveBean(ShenyuSpringWebSocketDiscoveryConfiguration.class);
                        ArgumentCaptor<InstanceEntity> instance = ArgumentCaptor.forClass(InstanceEntity.class);
                        ArgumentCaptor<DiscoveryConfigRegisterDTO> registration = ArgumentCaptor.forClass(DiscoveryConfigRegisterDTO.class);
                        verify(instances).persistInstance(instance.capture());
                        verify(admin).doPersistDiscoveryConfig(registration.capture());
                        assertEquals("127.0.0.1", instance.getValue().getHost());
                        assertEquals(8080, instance.getValue().getPort());
                        assertEquals(PluginEnum.DIVIDE.getName(), registration.getValue().getPluginName());
                        assertEquals("/api", registration.getValue().getSelectorName());
                    });
        }
    }

    @Test
    void excludedMvcClientDoesNotRegisterDivideDiscoveryAndHonorsAutoConfigOrder() {
        final HttpClientRegisterRepository admin = mock(HttpClientRegisterRepository.class);
        final ShenyuInstanceRegisterRepository instances = mock(ShenyuInstanceRegisterRepository.class);
        ExtensionLoader<ShenyuInstanceRegisterRepository> loader = mock();
        when(loader.getJoin("nacos")).thenReturn(instances);
        try (MockedStatic<ShenyuClientRegisterRepositoryFactory> factory = mockStatic(ShenyuClientRegisterRepositoryFactory.class);
                MockedStatic<ShenyuClientRegisterEventPublisher> publisher = mockStatic(ShenyuClientRegisterEventPublisher.class);
                MockedStatic<ExtensionLoader> extensions = mockStatic(ExtensionLoader.class)) {
            factory.when(() -> ShenyuClientRegisterRepositoryFactory.newInstance(any())).thenReturn(admin);
            publisher.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(mock(ShenyuClientRegisterEventPublisher.class));
            extensions.when(() -> ExtensionLoader.getExtensionLoader(ShenyuInstanceRegisterRepository.class)).thenReturn(loader);
            new ApplicationContextRunner()
                    .withBean(HttpClientRegisterRepository.class, () -> admin, definition -> definition.setPrimary(true))
                    .withBean(ShenyuDiscoveryConfig.class, this::discoveryConfig)
                    .withConfiguration(AutoConfigurations.of(ConfigurationPropertiesAutoConfiguration.class,
                            ShenyuSpringWebSocketDiscoveryConfiguration.class, ShenyuSpringWebSocketClientConfiguration.class,
                            ShenyuSpringMvcDiscoveryConfiguration.class))
                    .withPropertyValues(
                            "shenyu.register.registerType=http",
                            "shenyu.register.serverLists=http://localhost:9095",
                            "spring.application.name=test",
                            "shenyu.namespace=ws-only-test",
                            "shenyu.discovery.register=true",
                            "shenyu.discovery.serverList=127.0.0.1:8848",
                            "shenyu.client.websocket.props[appName]=test",
                            "shenyu.client.websocket.props[contextPath]=/ws",
                            "shenyu.client.websocket.props[host]=127.0.0.2",
                            "shenyu.client.websocket.props[port]=8081")
                    .run(context -> {
                        assertNull(context.getStartupFailure());
                        assertThat(context).doesNotHaveBean(ShenyuSpringMvcDiscoveryConfiguration.class);
                        ArgumentCaptor<InstanceEntity> instance = ArgumentCaptor.forClass(InstanceEntity.class);
                        ArgumentCaptor<DiscoveryConfigRegisterDTO> registration = ArgumentCaptor.forClass(DiscoveryConfigRegisterDTO.class);
                        verify(instances).persistInstance(instance.capture());
                        verify(admin).doPersistDiscoveryConfig(registration.capture());
                        assertEquals("127.0.0.2", instance.getValue().getHost());
                        assertEquals(8081, instance.getValue().getPort());
                        assertEquals(PluginEnum.WEB_SOCKET.getName(), registration.getValue().getPluginName());
                        assertEquals("/ws", registration.getValue().getSelectorName());
                    });
        }
    }

    private void assertWebSocketDiscoverySelector(final Class<?>... additionalConfigurations) {
        HttpClientRegisterRepository repository = mock(HttpClientRegisterRepository.class);
        ShenyuClientRegisterEventPublisher publisher = mock(ShenyuClientRegisterEventPublisher.class);
        try (MockedStatic<ShenyuClientRegisterRepositoryFactory> repositoryFactory = mockStatic(ShenyuClientRegisterRepositoryFactory.class);
                MockedStatic<ShenyuClientRegisterEventPublisher> publisherFactory = mockStatic(ShenyuClientRegisterEventPublisher.class)) {
            repositoryFactory.when(() -> ShenyuClientRegisterRepositoryFactory.newInstance(any())).thenReturn(repository);
            publisherFactory.when(ShenyuClientRegisterEventPublisher::getInstance).thenReturn(publisher);
            discoveryRunner(repository)
                    .withUserConfiguration(additionalConfigurations)
                    .run(context -> {
                        assertNull(context.getStartupFailure());
                        ArgumentCaptor<DiscoveryConfigRegisterDTO> registration = ArgumentCaptor.forClass(DiscoveryConfigRegisterDTO.class);
                        verify(repository).doPersistDiscoveryConfig(registration.capture());
                        assertEquals(PluginEnum.WEB_SOCKET.getName(), registration.getValue().getPluginName());
                        assertEquals("/ws", registration.getValue().getSelectorName());
                    });
        }
    }

    private ApplicationContextRunner discoveryRunner(final HttpClientRegisterRepository repository) {
        return new ApplicationContextRunner()
                .withBean(HttpClientRegisterRepository.class, () -> repository, definition -> definition.setPrimary(true))
                .withBean(ShenyuDiscoveryConfig.class, this::discoveryConfig)
                .withConfiguration(AutoConfigurations.of(ConfigurationPropertiesAutoConfiguration.class,
                        ShenyuSpringWebSocketClientConfiguration.class, ShenyuSpringWebSocketDiscoveryConfiguration.class))
                .withPropertyValues(
                        "shenyu.register.registerType=http",
                        "shenyu.register.serverLists=http://localhost:9095",
                        "shenyu.discovery.serverList=127.0.0.1:8848",
                        "shenyu.client.http.props[appName]=test",
                        "shenyu.client.http.props[contextPath]=/api",
                        "shenyu.client.websocket.props[appName]=test",
                        "shenyu.client.websocket.props[contextPath]=/ws");
    }

    private ShenyuDiscoveryConfig discoveryConfig() {
        ShenyuDiscoveryConfig config = new ShenyuDiscoveryConfig();
        config.setServerList("127.0.0.1:8848");
        config.setType("nacos");
        config.setRegisterPath("/test");
        return config;
    }
}

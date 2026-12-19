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

import org.apache.shenyu.client.core.register.ClientDiscoveryConfigRefreshedEventListener;
import org.apache.shenyu.client.core.register.ClientRegisterConfig;
import org.apache.shenyu.client.core.register.InstanceRegisterListener;
import org.apache.shenyu.client.spring.websocket.init.SpringWebSocketClientEventListener;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.register.client.http.HttpClientRegisterRepository;
import org.apache.shenyu.register.common.config.ShenyuClientConfig;
import org.apache.shenyu.register.common.config.ShenyuDiscoveryConfig;
import org.apache.shenyu.register.common.dto.DiscoveryConfigRegisterDTO;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.MockedConstruction;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;

import java.util.ArrayList;
import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockConstruction;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class ShenyuSpringWebSocketDiscoveryConfigurationTest {

    private final ShenyuDiscoveryConfig discovery = new ShenyuDiscoveryConfig();

    private final ClientRegisterConfig client = mock(ClientRegisterConfig.class);

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withConfiguration(AutoConfigurations.of(ShenyuSpringWebSocketDiscoveryConfiguration.class))
            .withPropertyValues("shenyu.register.enabled=false");

    @Test
    void testMissingDiscoveryConfiguration() {
        runner.withBean("webSocketClientRegisterConfig", ClientRegisterConfig.class, () -> client)
                .withPropertyValues("shenyu.discovery.register=true", "shenyu.discovery.serverList=registry:8848")
                .run(context -> assertThat(context).doesNotHaveBean(InstanceRegisterListener.class)
                        .doesNotHaveBean(ClientDiscoveryConfigRefreshedEventListener.class));
    }

    @Test
    void testRefreshPersistsDiscoveryWithoutInstanceRegistration() {
        final HttpClientRegisterRepository repository = mock(HttpClientRegisterRepository.class);
        when(client.getContextPath()).thenReturn("/ws");
        discovery.setType("nacos");
        discovery.setServerList("registry:8848");
        withDiscovery().withBean(HttpClientRegisterRepository.class, () -> repository)
                .withPropertyValues("shenyu.discovery.serverList=registry:8848", "shenyu.discovery.register=false")
                .run(context -> {
                    assertThat(context).hasSingleBean(ClientDiscoveryConfigRefreshedEventListener.class)
                            .doesNotHaveBean(InstanceRegisterListener.class);
                    ArgumentCaptor<DiscoveryConfigRegisterDTO> captor = ArgumentCaptor.forClass(DiscoveryConfigRegisterDTO.class);
                    verify(repository).doPersistDiscoveryConfig(captor.capture());
                    DiscoveryConfigRegisterDTO registration = captor.getValue();
                    assertThat(registration.getPluginName()).isEqualTo("websocket");
                    assertThat(registration.getSelectorName()).isEqualTo("/ws");
                    assertThat(registration.getNamespaceId()).isEqualTo("tenant");
                });
    }

    @Test
    void testDefaultProtocolAndApplicationName() {
        verifyInstance("ws://", "orders");
    }

    @Test
    void testWebSocketProtocolAndExplicitName() {
        discovery.setProtocol("https://");
        discovery.getProps().setProperty("name", "custom");
        verifyInstance("ws://", "custom");
    }

    private ApplicationContextRunner withDiscovery() {
        ShenyuClientConfig config = new ShenyuClientConfig();
        config.setNamespace("tenant");
        return runner.withBean("webSocketClientRegisterConfig", ClientRegisterConfig.class, () -> client)
                .withBean(ShenyuClientConfig.class, () -> config)
                .withBean(ShenyuDiscoveryConfig.class, () -> discovery);
    }

    private void verifyInstance(final String protocol, final String name) {
        SpringWebSocketClientEventListener listener = mock(SpringWebSocketClientEventListener.class);
        when(listener.getHost()).thenReturn("orders.test");
        when(listener.getPort()).thenReturn("8081");
        List<DiscoveryUpstreamData> upstreams = new ArrayList<>();
        // Capture the registration without installing the listener's JVM shutdown hook.
        try (MockedConstruction<InstanceRegisterListener> listeners = mockConstruction(InstanceRegisterListener.class,
                (mock, context) -> upstreams.add((DiscoveryUpstreamData) context.arguments().get(0)))) {
            withDiscovery().withBean(SpringWebSocketClientEventListener.class, () -> listener).withPropertyValues("shenyu.discovery.register=true", "spring.application.name=orders")
                    .run(context -> {
                        assertThat(context).doesNotHaveBean(ClientDiscoveryConfigRefreshedEventListener.class);
                        assertThat(listeners.constructed()).containsExactly(context.getBean("websocketInstanceRegisterListener", InstanceRegisterListener.class));
                    });
        }
        assertThat(discovery.getProps().getProperty("name")).isEqualTo(name);
        assertThat(upstreams).singleElement().satisfies(upstream -> {
            assertThat(upstream.getUrl()).isEqualTo("orders.test:8081");
            assertThat(upstream.getProtocol()).isEqualTo(protocol);
            assertThat(upstream.getNamespaceId()).isEqualTo("tenant");
            assertThat(upstream.getWeight()).isEqualTo(50);
            assertThat(upstream.getStatus()).isZero();
        });
    }
}

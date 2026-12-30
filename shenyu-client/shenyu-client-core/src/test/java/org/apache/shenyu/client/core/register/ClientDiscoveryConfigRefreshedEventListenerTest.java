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

package org.apache.shenyu.client.core.register;

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.register.client.http.HttpClientRegisterRepository;
import org.apache.shenyu.register.common.config.ShenyuClientConfig;
import org.apache.shenyu.register.common.config.ShenyuDiscoveryConfig;
import org.apache.shenyu.register.common.dto.DiscoveryConfigRegisterDTO;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.springframework.context.ApplicationContext;
import org.springframework.context.event.ContextRefreshedEvent;
import org.springframework.core.Ordered;

import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Properties;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link ClientDiscoveryConfigRefreshedEventListener}.
 */
public final class ClientDiscoveryConfigRefreshedEventListenerTest {

    private static final String REGISTER_PATH = "/shenyu/register/instance";

    private static final String SERVER_LIST = "localhost:8848";

    private static final String DISCOVERY_TYPE = "nacos";

    private static final String CONTEXT_PATH = "/test-context";

    private HttpClientRegisterRepository httpClientRegisterRepository;

    private ShenyuDiscoveryConfig shenyuDiscoveryConfig;

    private ClientRegisterConfig clientRegisterConfig;

    private ApplicationContext applicationContext;

    @BeforeEach
    public void setUp() {
        httpClientRegisterRepository = mock(HttpClientRegisterRepository.class);
        clientRegisterConfig = mock(ClientRegisterConfig.class);
        when(clientRegisterConfig.getContextPath()).thenReturn(CONTEXT_PATH);
        applicationContext = mock(ApplicationContext.class);
        shenyuDiscoveryConfig = new ShenyuDiscoveryConfig();
        shenyuDiscoveryConfig.setType(DISCOVERY_TYPE);
        shenyuDiscoveryConfig.setServerList(SERVER_LIST);
        shenyuDiscoveryConfig.setRegisterPath(REGISTER_PATH);
    }

    @Test
    public void testGetOrderIsLowestPrecedence() {
        assertEquals(Ordered.LOWEST_PRECEDENCE, newListener(null).getOrder());
    }

    @Test
    public void testDefaultNamespaceWhenNamespaceIsBlank() {
        ClientDiscoveryConfigRefreshedEventListener listener = newListener("  ");

        assertEquals(Collections.singletonList(Constants.SYS_DEFAULT_NAMESPACE_ID), listener.getNamespace());

        listener.onApplicationEvent(new ContextRefreshedEvent(applicationContext));

        DiscoveryConfigRegisterDTO dto = captureSingle();
        assertEquals(Constants.SYS_DEFAULT_NAMESPACE_ID, dto.getNamespaceId());
    }

    @Test
    public void testEveryNamespaceIsPersisted() {
        ClientDiscoveryConfigRefreshedEventListener listener = newListener("ns1;ns2;ns3");

        assertEquals(Arrays.asList("ns1", "ns2", "ns3"), listener.getNamespace());

        listener.onApplicationEvent(new ContextRefreshedEvent(applicationContext));

        ArgumentCaptor<DiscoveryConfigRegisterDTO> captor = ArgumentCaptor.forClass(DiscoveryConfigRegisterDTO.class);
        verify(httpClientRegisterRepository, times(3)).doPersistDiscoveryConfig(captor.capture());
        List<DiscoveryConfigRegisterDTO> dtos = captor.getAllValues();
        assertEquals("ns1", dtos.get(0).getNamespaceId());
        assertEquals("ns2", dtos.get(1).getNamespaceId());
        assertEquals("ns3", dtos.get(2).getNamespaceId());
    }

    @Test
    public void testRefreshRetriesFailedNamespaceWithoutReplayingSuccessfulOnes() {
        ClientDiscoveryConfigRefreshedEventListener listener = newListener("ns1;ns2;ns3");
        ContextRefreshedEvent event = new ContextRefreshedEvent(applicationContext);
        doNothing().doThrow(new ShenyuException("retry")).doNothing().when(httpClientRegisterRepository).doPersistDiscoveryConfig(any());

        assertThrows(ShenyuException.class, () -> listener.onApplicationEvent(event));
        listener.onApplicationEvent(event);
        listener.onApplicationEvent(event);

        ArgumentCaptor<DiscoveryConfigRegisterDTO> captor = ArgumentCaptor.forClass(DiscoveryConfigRegisterDTO.class);
        verify(httpClientRegisterRepository, times(4)).doPersistDiscoveryConfig(captor.capture());
        assertEquals(Arrays.asList("ns1", "ns2", "ns2", "ns3"),
                captor.getAllValues().stream().map(DiscoveryConfigRegisterDTO::getNamespaceId).toList());
    }

    @Test
    public void testPersistedDiscoveryConfigFields() {
        Properties props = new Properties();
        props.setProperty("namespace", "test");
        shenyuDiscoveryConfig.setProps(props);
        ClientDiscoveryConfigRefreshedEventListener listener = newListener("ns1");

        listener.onApplicationEvent(new ContextRefreshedEvent(applicationContext));

        DiscoveryConfigRegisterDTO dto = captureSingle();
        assertEquals("default_" + DISCOVERY_TYPE, dto.getName());
        assertEquals(CONTEXT_PATH, dto.getSelectorName());
        assertEquals("{}", dto.getHandler());
        assertEquals(REGISTER_PATH, dto.getListenerNode());
        assertEquals(SERVER_LIST, dto.getServerList());
        assertSame(props, dto.getProps());
        assertEquals(DISCOVERY_TYPE, dto.getDiscoveryType());
        assertEquals(PluginEnum.DIVIDE.getName(), dto.getPluginName());
        assertEquals("ns1", dto.getNamespaceId());
    }

    @Test
    public void testBuildDiscoveryConfigWithoutServerListThrows() {
        shenyuDiscoveryConfig.setServerList("");
        ClientDiscoveryConfigRefreshedEventListener listener = newListener("ns1");

        ShenyuException exception = assertThrows(ShenyuException.class,
            () -> listener.buildDiscoveryConfigRegisterDTO(shenyuDiscoveryConfig, "ns1"));

        assertEquals("The configuration shenyu.discovery.serverList in xml/yml cannot be null", exception.getMessage());
    }

    @Test
    public void testBuildDiscoveryConfigWithoutTypeThrows() {
        shenyuDiscoveryConfig.setType(null);
        ClientDiscoveryConfigRefreshedEventListener listener = newListener("ns1");

        ShenyuException exception = assertThrows(ShenyuException.class,
            () -> listener.buildDiscoveryConfigRegisterDTO(shenyuDiscoveryConfig, "ns1"));

        assertEquals("The configuration shenyu.discovery.type in xml/yml cannot be null", exception.getMessage());
    }

    @Test
    public void testOnApplicationEventWithoutServerListPersistsNothing() {
        shenyuDiscoveryConfig.setServerList(null);
        ClientDiscoveryConfigRefreshedEventListener listener = newListener("ns1");

        assertThrows(ShenyuException.class, () -> listener.onApplicationEvent(new ContextRefreshedEvent(applicationContext)));

        verify(httpClientRegisterRepository, never()).doPersistDiscoveryConfig(any());
    }

    private DiscoveryConfigRegisterDTO captureSingle() {
        ArgumentCaptor<DiscoveryConfigRegisterDTO> captor = ArgumentCaptor.forClass(DiscoveryConfigRegisterDTO.class);
        verify(httpClientRegisterRepository, times(1)).doPersistDiscoveryConfig(captor.capture());
        return captor.getValue();
    }

    private ClientDiscoveryConfigRefreshedEventListener newListener(final String namespace) {
        ShenyuClientConfig shenyuClientConfig = new ShenyuClientConfig();
        shenyuClientConfig.setNamespace(namespace);
        return new ClientDiscoveryConfigRefreshedEventListener(shenyuDiscoveryConfig, httpClientRegisterRepository,
                clientRegisterConfig, PluginEnum.DIVIDE, shenyuClientConfig);
    }
}

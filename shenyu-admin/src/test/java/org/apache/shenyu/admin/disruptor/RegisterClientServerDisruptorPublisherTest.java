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

package org.apache.shenyu.admin.disruptor;

import org.apache.shenyu.admin.disruptor.executor.RegisterServerConsumerExecutor.RegisterServerExecutorFactory;
import org.apache.shenyu.admin.disruptor.subscriber.DiscoveryConfigRegisterExecutorSubscriber;
import org.apache.shenyu.admin.service.DiscoveryService;
import org.apache.shenyu.admin.service.register.ClientRegisterProvisioner;
import org.apache.shenyu.admin.service.register.ShenyuClientRegisterService;
import org.apache.shenyu.disruptor.DisruptorProviderManage;
import org.apache.shenyu.disruptor.provider.DisruptorProvider;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.apache.shenyu.register.common.type.DataTypeParent;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;

import java.lang.reflect.Field;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ScheduledExecutorService;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.timeout;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link RegisterClientServerDisruptorPublisher}.
 */
@ExtendWith(MockitoExtension.class)
class RegisterClientServerDisruptorPublisherTest {

    @Mock
    private ShenyuClientRegisterService shenyuClientRegisterService;

    @Mock
    private DiscoveryService discoveryService;

    @Mock
    private DisruptorProviderManage<Collection<DataTypeParent>> mockProviderManage;

    @Mock
    private DisruptorProvider<Collection<DataTypeParent>> mockProvider;

    private RegisterClientServerDisruptorPublisher publisher;

    private Map<String, ShenyuClientRegisterService> serviceMap;

    @BeforeEach
    void setUp() {
        publisher = RegisterClientServerDisruptorPublisher.getInstance();
        serviceMap = new HashMap<>();
        serviceMap.put("http", shenyuClientRegisterService);
    }

    @AfterEach
    void tearDown() throws Exception {
        Field providerManageField = RegisterClientServerDisruptorPublisher.class.getDeclaredField("providerManage");
        providerManageField.setAccessible(true);
        Object providerManage = providerManageField.get(publisher);
        if (Objects.nonNull(providerManage)) {
            try {
                publisher.close();
            } catch (Exception ignored) {
                // Ignore exceptions during cleanup to avoid test failures
            }
        }
        providerManageField.set(publisher, null);
    }

    @Test
    void testGetInstance() {
        RegisterClientServerDisruptorPublisher instance1 = RegisterClientServerDisruptorPublisher.getInstance();
        RegisterClientServerDisruptorPublisher instance2 = RegisterClientServerDisruptorPublisher.getInstance();

        assertNotNull(instance1);
        assertSame(instance1, instance2);
    }

    @Test
    void testStart() {
        publisher.start(serviceMap, discoveryService);

        assertNotNull(getProviderManage());
    }

    @Test
    void testStartWithProvisioners() {
        ClientRegisterProvisioner provisioner = mock(ClientRegisterProvisioner.class);
        when(provisioner.supports(any())).thenReturn(true);

        publisher.start(serviceMap, discoveryService, List.of(provisioner));

        MetaDataRegisterDTO metaDTO = MetaDataRegisterDTO.builder()
                .appName("testApp")
                .path("/test/path")
                .ruleName("testRule")
                .rpcType("http")
                .namespaceId("default")
                .build();
        publisher.publish(metaDTO);

        verify(shenyuClientRegisterService, timeout(3000L)).register(metaDTO);
        verify(provisioner, timeout(3000L)).provision(metaDTO);
    }

    @Test
    void testPublishSingleData() throws Exception {
        publisher.start(serviceMap, discoveryService);
        setMockProviderManage();

        URIRegisterDTO uriDTO = URIRegisterDTO.builder()
                .contextPath("/test")
                .rpcType("http")
                .namespaceId("default")
                .build();

        publisher.publish(uriDTO);

        verify(mockProvider, times(1)).onData(any());
    }

    @Test
    void testPublishCollectionData() throws Exception {
        publisher.start(serviceMap, discoveryService);
        setMockProviderManage();

        List<DataTypeParent> dataList = new ArrayList<>();
        dataList.add(URIRegisterDTO.builder()
                .contextPath("/test1")
                .rpcType("http")
                .namespaceId("default")
                .build());
        dataList.add(URIRegisterDTO.builder()
                .contextPath("/test2")
                .rpcType("http")
                .namespaceId("default")
                .build());

        publisher.publish(dataList);

        verify(mockProvider, times(1)).onData(any());
    }

    @Test
    void testPublishMetaData() throws Exception {
        publisher.start(serviceMap, discoveryService);
        setMockProviderManage();

        MetaDataRegisterDTO metaDTO = MetaDataRegisterDTO.builder()
                .appName("testApp")
                .path("/test/path")
                .ruleName("testRule")
                .rpcType("http")
                .namespaceId("default")
                .build();

        publisher.publish(metaDTO);

        verify(mockProvider, times(1)).onData(any());
    }

    @Test
    void testClose() throws Exception {
        publisher.start(serviceMap, discoveryService);
        setMockProviderManage();

        publisher.close();

        verify(mockProvider, times(1)).shutdown();
    }

    @Test
    void testPublishEmptyCollection() throws Exception {
        publisher.start(serviceMap, discoveryService);
        setMockProviderManage();

        List<DataTypeParent> emptyList = new ArrayList<>();
        publisher.publish(emptyList);

        verify(mockProvider, times(1)).onData(any());
    }

    @Test
    void testCloseShutsDownDiscoveryConfigSubscriberExecutor() throws Exception {
        publisher.start(serviceMap, discoveryService);
        ScheduledExecutorService executorService = getDiscoveryConfigExecutor(getProviderManage());
        assertNotNull(executorService);
        try {
            publisher.close();
            assertTrue(executorService.isShutdown());
        } finally {
            executorService.shutdownNow();
        }
    }

    @Test
    void testRepeatedStartShutsDownPreviousResources() throws Exception {
        publisher.start(serviceMap, discoveryService);
        DisruptorProviderManage<Collection<DataTypeParent>> firstManage = getProviderManage();
        ScheduledExecutorService firstExecutor = getDiscoveryConfigExecutor(firstManage);
        assertNotNull(firstExecutor);
        ScheduledExecutorService secondExecutor = null;
        try {
            publisher.start(serviceMap, discoveryService);
            DisruptorProviderManage<Collection<DataTypeParent>> secondManage = getProviderManage();
            secondExecutor = getDiscoveryConfigExecutor(secondManage);
            assertNotSame(firstManage, secondManage);
            assertNotSame(firstExecutor, secondExecutor);
            assertTrue(firstExecutor.isShutdown());
        } finally {
            firstExecutor.shutdownNow();
            if (Objects.nonNull(secondExecutor)) {
                secondExecutor.shutdownNow();
            }
        }
    }

    @Test
    void testCloseBeforeStartDoesNotThrow() {
        assertDoesNotThrow(() -> publisher.close());
    }

    @Test
    void testPublishBeforeStartAndAfterCloseDoesNotThrow() {
        URIRegisterDTO uriDTO = URIRegisterDTO.builder()
                .contextPath("/test")
                .rpcType("http")
                .namespaceId("default")
                .build();
        assertDoesNotThrow(() -> publisher.publish(uriDTO));
        assertDoesNotThrow(() -> publisher.publish(Collections.singletonList(uriDTO)));

        publisher.start(serviceMap, discoveryService);
        publisher.close();

        assertDoesNotThrow(() -> publisher.publish(uriDTO));
        assertDoesNotThrow(() -> publisher.publish(Collections.singletonList(uriDTO)));
    }

    @Test
    void testCloseShutsDownSubscriberWhenProviderShutdownThrows() throws Exception {
        publisher.start(serviceMap, discoveryService);
        ScheduledExecutorService executorService = getDiscoveryConfigExecutor(getProviderManage());
        assertNotNull(executorService);
        DisruptorProviderManage<Collection<DataTypeParent>> realManage = getProviderManage();
        try {
            setMockProviderManage();
            doThrow(new IllegalStateException("shutdown failed")).when(mockProvider).shutdown();

            IllegalStateException thrown = assertThrows(IllegalStateException.class, () -> publisher.close());
            assertSame("shutdown failed", thrown.getMessage());
            assertTrue(executorService.isShutdown());
            assertDoesNotThrow(() -> publisher.close());
        } finally {
            realManage.getProvider().shutdown();
            executorService.shutdownNow();
        }
    }

    private ScheduledExecutorService getDiscoveryConfigExecutor(final DisruptorProviderManage<Collection<DataTypeParent>> manage) throws Exception {
        Field factoryField = DisruptorProviderManage.class.getDeclaredField("consumerFactory");
        factoryField.setAccessible(true);
        RegisterServerExecutorFactory factory = (RegisterServerExecutorFactory) factoryField.get(manage);
        DiscoveryConfigRegisterExecutorSubscriber subscriber = factory.getSubscribers().stream()
                .filter(DiscoveryConfigRegisterExecutorSubscriber.class::isInstance)
                .map(DiscoveryConfigRegisterExecutorSubscriber.class::cast)
                .findFirst()
                .orElse(null);
        if (Objects.isNull(subscriber)) {
            return null;
        }
        Field executorField = DiscoveryConfigRegisterExecutorSubscriber.class.getDeclaredField("executorService");
        executorField.setAccessible(true);
        return (ScheduledExecutorService) executorField.get(subscriber);
    }

    private DisruptorProviderManage<Collection<DataTypeParent>> getProviderManage() {
        try {
            Field field = RegisterClientServerDisruptorPublisher.class.getDeclaredField("providerManage");
            field.setAccessible(true);
            return (DisruptorProviderManage<Collection<DataTypeParent>>) field.get(publisher);
        } catch (Exception e) {
            return null;
        }
    }

    private void setMockProviderManage() throws Exception {
        when(mockProviderManage.getProvider()).thenReturn(mockProvider);

        Field field = RegisterClientServerDisruptorPublisher.class.getDeclaredField("providerManage");
        field.setAccessible(true);
        field.set(publisher, mockProviderManage);
    }
}

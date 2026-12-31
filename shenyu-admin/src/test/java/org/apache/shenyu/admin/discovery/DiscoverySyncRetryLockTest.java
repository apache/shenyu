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

package org.apache.shenyu.admin.discovery;

import org.apache.shenyu.admin.mapper.DiscoveryHandlerMapper;
import org.apache.shenyu.admin.mapper.DiscoveryMapper;
import org.apache.shenyu.admin.mapper.DiscoveryRelMapper;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.mapper.ProxySelectorMapper;
import org.apache.shenyu.admin.mapper.SelectorMapper;
import org.apache.shenyu.admin.model.entity.DiscoveryDO;
import org.apache.shenyu.admin.model.entity.DiscoveryHandlerDO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.admin.service.impl.DiscoveryServiceImpl;
import org.apache.shenyu.common.exception.ShenyuException;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.stubbing.Answer;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.transaction.PlatformTransactionManager;

import java.time.Duration;
import java.util.Collections;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTimeoutPreemptively;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Checks what a retry of {@link DiscoveryServiceImpl} excludes, and what it does not block.
 */
class DiscoverySyncRetryLockTest {

    private static final String NAMESPACE = "namespace";

    private static final String OTHER_NAMESPACE = "other-namespace";

    private static final Duration TIMEOUT = Duration.ofSeconds(10);

    private final DiscoveryDO discovery = DiscoveryDO.builder().id("discovery-id").discoveryType("etcd").namespaceId(NAMESPACE).build();

    private final DiscoveryDO otherDiscovery = DiscoveryDO.builder().id("other-id").discoveryType("etcd").namespaceId(OTHER_NAMESPACE).build();

    private final DiscoveryProcessor processor = mock(DiscoveryProcessor.class);

    private final CountDownLatch blocked = new CountDownLatch(1);

    private final CountDownLatch release = new CountDownLatch(1);

    private DiscoveryServiceImpl service;

    private DiscoverySyncRetryer retryer;

    @BeforeEach
    void setUp() {
        DiscoveryMapper discoveryMapper = mock(DiscoveryMapper.class);
        when(discoveryMapper.selectById("discovery-id")).thenReturn(discovery);
        when(discoveryMapper.selectAllByNamespaceId(NAMESPACE)).thenReturn(Collections.singletonList(discovery));
        when(discoveryMapper.selectAllByNamespaceId(OTHER_NAMESPACE)).thenReturn(Collections.singletonList(otherDiscovery));
        SelectorMapper selectorMapper = mock(SelectorMapper.class);
        when(selectorMapper.selectByDiscoveryId("discovery-id")).thenReturn(Collections.singletonList(
                SelectorDO.builder().id("selector-id").selectorName("selector").namespaceId(NAMESPACE).build()));
        DiscoveryHandlerMapper handlerMapper = mock(DiscoveryHandlerMapper.class);
        when(handlerMapper.selectBySelectorId("selector-id")).thenReturn(DiscoveryHandlerDO.builder().id("handler-id").discoveryId("discovery-id").build());
        DiscoveryProcessorHolder holder = mock(DiscoveryProcessorHolder.class);
        when(holder.chooseProcessor(any())).thenReturn(processor);
        service = new DiscoveryServiceImpl(discoveryMapper, mock(ProxySelectorMapper.class), mock(DiscoveryRelMapper.class),
                handlerMapper, selectorMapper, holder, mock(RegistrationFencingGuard.class), mock(PlatformTransactionManager.class),
                mock(PluginMapper.class), mock(DiscoveryUpstreamMapper.class));
        retryer = (DiscoverySyncRetryer) ReflectionTestUtils.getField(service, "syncRetryer");
    }

    @AfterEach
    void tearDown() {
        release.countDown();
        service.close();
    }

    @ParameterizedTest
    @ValueSource(strings = {"nacos", "zookeeper", "etcd"})
    void testRegistryClientInitializationRecoversAfterFailedRetry(final String registry) {
        discovery.setDiscoveryType(registry);
        doThrow(new ShenyuException("registry is down")).doThrow(new ShenyuException("registry is still down"))
                .doNothing().when(processor).createDiscovery(discovery);
        failSynchronization();
        retryer.retry();
        verify(processor, times(2)).createDiscovery(discovery);
        verify(processor, never()).createProxySelector(any(), any());

        retryer.retry();
        retryer.retry();
        verify(processor, times(3)).createDiscovery(discovery);
        verify(processor).createProxySelector(any(), any());
        verify(processor).fetchAll(any(), any());
    }

    @Test
    void testRetryDoesNotCreateAClientThatASynchronizationIsCreating() throws Exception {
        doThrow(new ShenyuException("etcd is down")).doAnswer(block()).doNothing().when(processor).createDiscovery(discovery);
        failSynchronization();
        final CompletableFuture<Void> synchronization = CompletableFuture.runAsync(() -> service.syncDataByNamespaceId(NAMESPACE));
        assertTrue(blocked.await(TIMEOUT.toSeconds(), TimeUnit.SECONDS));
        assertTimeoutPreemptively(TIMEOUT, retryer::retry);
        verify(processor, times(2)).createDiscovery(discovery);

        release.countDown();
        synchronization.get(TIMEOUT.toSeconds(), TimeUnit.SECONDS);
        retryer.retry();
        verify(processor, times(3)).createDiscovery(discovery);
        verify(processor, times(2)).fetchAll(any(), any());
    }

    @Test
    void testRetryDoesNotBlockAnotherDiscovery() throws Exception {
        doThrow(new ShenyuException("read timed out")).doAnswer(block()).when(processor).createProxySelector(any(), any());
        failSynchronization();
        final CompletableFuture<Void> retry = CompletableFuture.runAsync(retryer::retry);
        assertTrue(blocked.await(TIMEOUT.toSeconds(), TimeUnit.SECONDS));
        assertTimeoutPreemptively(TIMEOUT, () -> service.syncDataByNamespaceId(OTHER_NAMESPACE));
        verify(processor).createDiscovery(otherDiscovery);

        release.countDown();
        retry.get(TIMEOUT.toSeconds(), TimeUnit.SECONDS);
    }

    @Test
    void testReconciliationOfARetryDoesNotBlockSynchronizations() throws Exception {
        doThrow(new ShenyuException("read timed out")).doNothing().when(processor).createProxySelector(any(), any());
        doAnswer(block()).doNothing().when(processor).fetchAll(any(), any());
        failSynchronization();
        final CompletableFuture<Void> retry = CompletableFuture.runAsync(retryer::retry);
        assertTrue(blocked.await(TIMEOUT.toSeconds(), TimeUnit.SECONDS));
        assertTimeoutPreemptively(TIMEOUT, () -> service.syncDataByNamespaceId(NAMESPACE));
        verify(processor, times(2)).fetchAll(any(), any());

        release.countDown();
        retry.get(TIMEOUT.toSeconds(), TimeUnit.SECONDS);
    }

    private void failSynchronization() {
        assertThrows(ShenyuException.class, () -> service.syncDataByNamespaceId(NAMESPACE));
    }

    private Answer<Void> block() {
        return invocation -> {
            blocked.countDown();
            release.await(TIMEOUT.multipliedBy(2).toSeconds(), TimeUnit.SECONDS);
            return null;
        };
    }
}

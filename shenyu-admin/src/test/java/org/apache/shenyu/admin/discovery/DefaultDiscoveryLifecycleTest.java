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

import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.model.dto.DiscoveryHandlerDTO;
import org.apache.shenyu.admin.model.dto.ProxySelectorDTO;
import org.apache.shenyu.admin.model.entity.DiscoveryDO;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.registry.api.event.ChangedEventListener;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.RegisterExtension;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mockito.InOrder;
import org.springframework.context.ApplicationEventPublisher;

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;
import java.util.stream.IntStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

class DefaultDiscoveryLifecycleTest {

    private static final String SERVICE = "payment-wallet";

    private static final String PAYLOAD = "{\"url\":\"127.0.0.1:8080\",\"status\":0}";

    @RegisterExtension
    private final DiscoveryRepositoryLoaderExtension repositoryLoader = new DiscoveryRepositoryLoaderExtension();

    private final DiscoveryUpstreamMapper upstreamMapper = mock(DiscoveryUpstreamMapper.class);

    private final ApplicationEventPublisher publisher = mock(ApplicationEventPublisher.class);

    private final ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);

    private DefaultDiscoveryProcessor processor;

    private DiscoveryDO discovery;

    private DiscoveryHandlerDTO handler;

    private ProxySelectorDTO selector;

    @BeforeEach
    void setUp() {
        processor = new DefaultDiscoveryProcessor(upstreamMapper);
        processor.setApplicationEventPublisher(publisher);
        discovery = new DiscoveryDO();
        discovery.setId("registry");
        discovery.setDiscoveryType("nacos");
        discovery.setProps("{}");
        discovery.setServerList("127.0.0.1:8848");
        handler = new DiscoveryHandlerDTO();
        handler.setId("handler");
        handler.setDiscoveryId(discovery.getId());
        handler.setListenerNode(SERVICE);
        handler.setHandler("{}");
        selector = new ProxySelectorDTO();
        selector.setId("selector");
        selector.setPluginName("divide");
        selector.setNamespaceId("payments");
        repositoryLoader.stubRepositories("nacos", repository);
        processor.createDiscovery(discovery);
    }

    @Test
    void concurrentRegistrationsKeepOneWatchAndItsSynchronousInitialEvent() throws Exception {
        doAnswer(invocation -> {
            ChangedEventListener listener = invocation.getArgument(1);
            listener.onEvent(SERVICE, PAYLOAD, ChangedEventListener.Event.ADDED);
            return null;
        }).when(repository).watchInstances(eq(SERVICE), any());

        CompletableFuture<?>[] registrations = IntStream.range(0, 8)
                .mapToObj(index -> CompletableFuture.runAsync(() -> processor.createProxySelector(handler, selector)))
                .toArray(CompletableFuture<?>[]::new);
        CompletableFuture.allOf(registrations).get(5, TimeUnit.SECONDS);

        ArgumentCaptor<ChangedEventListener> watch = ArgumentCaptor.forClass(ChangedEventListener.class);
        verify(repository).watchInstances(eq(SERVICE), watch.capture());
        verify(upstreamMapper).insert(any());
        assertEquals(1, processor.watchCount());
        watch.getValue().onEvent(SERVICE, PAYLOAD, ChangedEventListener.Event.DELETED);
        verify(upstreamMapper).deleteByUrl("handler", "127.0.0.1:8080");
    }

    @Test
    void failedWatchCannotWriteOrPublishAfterRegistrationIsRetried() {
        List<ChangedEventListener> callbacks = new ArrayList<>();
        doAnswer(invocation -> {
            callbacks.add(invocation.getArgument(1));
            if (callbacks.size() == 1) {
                throw new ShenyuException("watch unavailable");
            }
            return null;
        }).when(repository).watchInstances(eq(SERVICE), any());

        assertThrows(ShenyuException.class, () -> processor.createProxySelector(handler, selector));
        assertEquals(0, processor.watchCount());
        callbacks.get(0).onEvent(SERVICE, PAYLOAD, ChangedEventListener.Event.ADDED);
        verifyNoInteractions(upstreamMapper, publisher);

        processor.createProxySelector(handler, selector);
        assertEquals(1, processor.watchCount());
        clearInvocations(publisher);
        callbacks.get(0).onEvent(SERVICE, PAYLOAD, ChangedEventListener.Event.ADDED);
        verifyNoInteractions(upstreamMapper, publisher);
        callbacks.get(1).onEvent(SERVICE, PAYLOAD, ChangedEventListener.Event.ADDED);
        verify(upstreamMapper).insert(any());
        verify(publisher).publishEvent(any(DataChangedEvent.class));
    }

    @Test
    void reacquiringOwnershipRejectsTheFirstTermsCallback() {
        processor.createProxySelector(handler, selector);
        ArgumentCaptor<ChangedEventListener> firstWatch = ArgumentCaptor.forClass(ChangedEventListener.class);
        verify(repository).watchInstances(eq(SERVICE), firstWatch.capture());
        processor.stop();
        verify(repository).close();
        assertEquals(0, processor.watchCount());
        clearInvocations(upstreamMapper, publisher);
        firstWatch.getValue().onEvent(SERVICE, PAYLOAD, ChangedEventListener.Event.ADDED);
        verifyNoInteractions(upstreamMapper, publisher);

        ShenyuInstanceRegisterRepository replacement = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", replacement);
        processor.createDiscovery(discovery);
        verifyNoInteractions(replacement);
        assertTrue(processor.start());
        processor.createDiscovery(discovery);
        processor.createProxySelector(handler, selector);
        ArgumentCaptor<ChangedEventListener> currentWatch = ArgumentCaptor.forClass(ChangedEventListener.class);
        verify(replacement).watchInstances(eq(SERVICE), currentWatch.capture());
        clearInvocations(upstreamMapper, publisher);

        firstWatch.getValue().onEvent(SERVICE, PAYLOAD, ChangedEventListener.Event.ADDED);
        verifyNoInteractions(upstreamMapper, publisher);
        currentWatch.getValue().onEvent(SERVICE, PAYLOAD, ChangedEventListener.Event.ADDED);
        verify(upstreamMapper).insert(any());
        verify(publisher).publishEvent(any(DataChangedEvent.class));
        processor.stop();
        verify(replacement).close();
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    void blockedWatchDoesNotBlockAnotherDiscoveryOrTheNextTerm(final boolean failLate) throws Exception {
        ShenyuInstanceRegisterRepository other = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", other);
        processor.createDiscovery(DiscoveryDO.builder().id("other").discoveryType("nacos").props("{}").build());
        DiscoveryHandlerDTO otherHandler = new DiscoveryHandlerDTO();
        otherHandler.setId("other-handler");
        otherHandler.setDiscoveryId("other");
        otherHandler.setListenerNode(SERVICE);
        otherHandler.setHandler("{}");
        CountDownLatch registering = new CountDownLatch(1);
        CountDownLatch release = new CountDownLatch(1);
        doAnswer(invocation -> {
            registering.countDown();
            assertTrue(release.await(15, TimeUnit.SECONDS));
            ChangedEventListener listener = invocation.getArgument(1);
            listener.onEvent(SERVICE, PAYLOAD, ChangedEventListener.Event.ADDED);
            if (failLate) {
                throw new ShenyuException("old registration failed");
            }
            return null;
        }).when(repository).watchInstances(eq(SERVICE), any());
        ExecutorService workers = Executors.newFixedThreadPool(2);
        try {
            final CompletableFuture<Void> blocked = CompletableFuture.runAsync(() -> processor.createProxySelector(handler, selector), workers);
            assertTrue(registering.await(5, TimeUnit.SECONDS));
            CompletableFuture.runAsync(() -> processor.createProxySelector(otherHandler, selector), workers).get(5, TimeUnit.SECONDS);
            verify(other).watchInstances(eq(SERVICE), any());
            CompletableFuture.runAsync(processor::stop, workers).get(5, TimeUnit.SECONDS);
            verify(other).close();
            assertEquals(0, processor.watchCount());
            ShenyuInstanceRegisterRepository current = mock(ShenyuInstanceRegisterRepository.class);
            repositoryLoader.stubRepositories("nacos", current);
            assertTrue(processor.start());
            processor.createDiscovery(discovery);
            CompletableFuture.runAsync(() -> processor.createProxySelector(handler, selector), workers).get(5, TimeUnit.SECONDS);
            clearInvocations(publisher);
            release.countDown();
            if (failLate) {
                ExecutionException failure = assertThrows(ExecutionException.class, () -> blocked.get(5, TimeUnit.SECONDS));
                assertEquals("old registration failed", failure.getCause().getMessage());
            } else {
                blocked.get(5, TimeUnit.SECONDS);
            }
            verify(repository).close();
            verifyNoInteractions(upstreamMapper, publisher);
            assertEquals(1, processor.watchCount());
            ArgumentCaptor<ChangedEventListener> watch = ArgumentCaptor.forClass(ChangedEventListener.class);
            verify(current).watchInstances(eq(SERVICE), watch.capture());
            watch.getValue().onEvent(SERVICE, PAYLOAD, ChangedEventListener.Event.ADDED);
            verify(upstreamMapper).insert(any());
        } finally {
            release.countDown();
            workers.shutdownNow();
            processor.stop();
        }
    }

    @Test
    void initializationFinishingAfterReelectionCannotReplaceTheNewClient() {
        processor.removeDiscovery(discovery);
        ShenyuInstanceRegisterRepository initializing = mock(ShenyuInstanceRegisterRepository.class);
        ShenyuInstanceRegisterRepository replacement = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", initializing, replacement);
        doAnswer(invocation -> {
            CompletableFuture.runAsync(processor::stop).get(5, TimeUnit.SECONDS);
            assertTrue(processor.start());
            processor.createDiscovery(discovery);
            return null;
        }).when(initializing).init(any());
        processor.createDiscovery(discovery);
        verify(initializing).close();
        assertSame(replacement, processor.getShenyuDiscoveryService(discovery.getId()));
        processor.stop();
        verify(replacement).close();
    }

    @Test
    void staleRegistryReadCannotReconcileAfterDemotionAndReelection() throws Exception {
        CountDownLatch reading = new CountDownLatch(1);
        CountDownLatch release = new CountDownLatch(1);
        when(repository.selectInstances(SERVICE)).thenAnswer(invocation -> {
            reading.countDown();
            assertTrue(release.await(10, TimeUnit.SECONDS));
            return List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8080));
        });
        ExecutorService workers = Executors.newFixedThreadPool(2);
        try {
            final CompletableFuture<Void> blocked = CompletableFuture.runAsync(() -> processor.fetchAll(handler, selector), workers);
            assertTrue(reading.await(5, TimeUnit.SECONDS));
            CompletableFuture.runAsync(processor::stop, workers).get(5, TimeUnit.SECONDS);
            assertTrue(processor.start());
            ShenyuInstanceRegisterRepository current = mock(ShenyuInstanceRegisterRepository.class);
            repositoryLoader.stubRepositories("nacos", current);
            processor.createDiscovery(discovery);
            release.countDown();
            blocked.get(5, TimeUnit.SECONDS);
            verify(repository).close();
            verifyNoInteractions(upstreamMapper, publisher);
            verify(current, never()).close();
        } finally {
            release.countDown();
            workers.shutdownNow();
            processor.stop();
        }
    }

    @Test
    void demotionDrainsInFlightWritesAndPublicationBeforeClosingTheRepository() throws Exception {
        processor.createProxySelector(handler, selector);
        ArgumentCaptor<ChangedEventListener> watch = ArgumentCaptor.forClass(ChangedEventListener.class);
        verify(repository).watchInstances(eq(SERVICE), watch.capture());
        clearInvocations(repository, publisher);
        CountDownLatch writing = new CountDownLatch(1);
        CountDownLatch releaseWrite = new CountDownLatch(1);
        when(upstreamMapper.insert(any())).thenAnswer(invocation -> {
            writing.countDown();
            assertTrue(releaseWrite.await(5, TimeUnit.SECONDS));
            return 1;
        });
        CompletableFuture<Void> callback = CompletableFuture.runAsync(() ->
                watch.getValue().onEvent(SERVICE, PAYLOAD, ChangedEventListener.Event.ADDED));
        assertTrue(writing.await(5, TimeUnit.SECONDS));
        CountDownLatch stopping = new CountDownLatch(1);
        CompletableFuture<Void> demotion = CompletableFuture.runAsync(() -> {
            stopping.countDown();
            processor.stop();
        });
        try {
            assertTrue(stopping.await(5, TimeUnit.SECONDS));
            assertThrows(TimeoutException.class, () -> demotion.get(100, TimeUnit.MILLISECONDS));
            verify(repository, never()).close();
        } finally {
            releaseWrite.countDown();
        }
        callback.get(5, TimeUnit.SECONDS);
        demotion.get(5, TimeUnit.SECONDS);
        InOrder completion = inOrder(publisher, repository);
        completion.verify(publisher).publishEvent(any(DataChangedEvent.class));
        completion.verify(repository).close();
        clearInvocations(upstreamMapper, publisher);
        watch.getValue().onEvent(SERVICE, PAYLOAD, ChangedEventListener.Event.ADDED);
        verifyNoInteractions(upstreamMapper, publisher);
    }
}

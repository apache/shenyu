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
import org.apache.shenyu.admin.model.dto.DiscoveryHandlerDTO;
import org.apache.shenyu.admin.model.dto.ProxySelectorDTO;
import org.apache.shenyu.admin.model.entity.DiscoveryDO;
import org.apache.shenyu.admin.model.entity.DiscoveryHandlerDO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.admin.service.impl.DiscoveryServiceImpl;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.registry.api.event.ChangedEventListener;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.RegisterExtension;
import org.mockito.ArgumentCaptor;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.transaction.PlatformTransactionManager;

import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.atLeastOnce;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * The lifecycle of the subscriptions of the recovered discoveries.
 *
 * <p>An Admin that loses the leadership of the cluster must not keep the subscriptions
 * of the registry, and a registry that still calls the callback of a retired term must
 * not change the configuration. The tests drive the real processor with a stubbed
 * registry, so they cover the lifecycle of the Admin and not the protocol of the
 * registry.</p>
 */
class PersistedDiscoverySubscriptionLifecycleTest {

    private static final String DISCOVERY_ID = "registry";

    private static final String SERVICE = "payment-wallet";

    private static final String OTHER_SERVICE = "payment-wallet-backup";

    @RegisterExtension
    private final DiscoveryRepositoryLoaderExtension repositoryLoader = new DiscoveryRepositoryLoaderExtension();

    private final DiscoveryUpstreamMapper upstreamMapper = mock(DiscoveryUpstreamMapper.class);

    private final ApplicationEventPublisher eventPublisher = mock(ApplicationEventPublisher.class);

    private DefaultDiscoveryProcessor processor;

    @BeforeEach
    void setUp() {
        processor = new DefaultDiscoveryProcessor(upstreamMapper, mock(RegistrationFencingGuard.class));
        processor.setApplicationEventPublisher(eventPublisher);
        processor.start();
    }

    @AfterEach
    void tearDown() {
        processor.stop();
    }

    /**
     * A failed subscription leaves no callback behind.
     *
     * <p>The callback is registered before the watch is started, so that a registry that
     * delivers the instances it already knows synchronously does not lose them. A
     * watch that fails has to roll the registration back, otherwise the next attempt
     * would reuse a callback that nobody owns.</p>
     */
    @Test
    void aFailedSubscriptionLeavesNoCallbackBehind() {
        ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", repository);
        doThrow(new ShenyuException("registry unavailable")).when(repository).watchInstances(eq(SERVICE), any());
        processor.createDiscovery(discovery());

        assertThrows(() -> processor.createProxySelector(handler(SERVICE), selector("sel-1")));
        assertEquals(0, processor.watchCount());
        assertFalse(processor.getCacheKey(DISCOVERY_ID).contains(SERVICE));
    }

    /**
     * A subscription that failed once can be started again.
     */
    @Test
    void aFailedSubscriptionCanBeStartedAgain() {
        ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", repository);
        doThrow(new ShenyuException("registry unavailable")).doNothing().when(repository).watchInstances(eq(SERVICE), any());
        processor.createDiscovery(discovery());

        assertThrows(() -> processor.createProxySelector(handler(SERVICE), selector("sel-1")));
        processor.createProxySelector(handler(SERVICE), selector("sel-1"));
        assertEquals(1, processor.watchCount());
        verify(repository, times(2)).watchInstances(eq(SERVICE), any());
    }

    /**
     * Two selectors of one service share a single watch.
     */
    @Test
    void twoSelectorsOfOneServiceShareASingleWatch() {
        ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", repository);
        processor.createDiscovery(discovery());

        processor.createProxySelector(handler(SERVICE), selector("sel-1"));
        processor.createProxySelector(handler(SERVICE), selector("sel-2"));

        verify(repository, times(1)).watchInstances(eq(SERVICE), any());
        assertEquals(1, processor.watchCount());
    }

    /**
     * A service of another discovery does not share the watch of this one.
     */
    @Test
    void aServiceOfAnotherDiscoveryHasItsOwnWatch() {
        ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", repository);
        processor.createDiscovery(discovery());
        processor.createDiscovery(otherDiscovery());

        processor.createProxySelector(handler(SERVICE), selector("sel-1"));
        processor.createProxySelector(otherHandler(SERVICE), selector("sel-2"));

        verify(repository, times(2)).watchInstances(eq(SERVICE), any());
        assertEquals(2, processor.watchCount());
    }

    /**
     * Removing one selector keeps the watch of the others.
     */
    @Test
    void removingOneSelectorKeepsTheWatchOfTheOthers() {
        ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", repository);
        processor.createDiscovery(discovery());

        processor.createProxySelector(handler(SERVICE), selector("sel-1"));
        processor.createProxySelector(handler(OTHER_SERVICE), selector("sel-2"));
        processor.removeProxySelector(handler(OTHER_SERVICE), selector("sel-2"));

        verify(repository).unWatchInstances(OTHER_SERVICE);
        assertEquals(1, processor.watchCount());
    }

    /**
     * The callback of a retired term cannot change the configuration.
     *
     * <p>The Admin loses the leadership, it wins it again and it subscribes the service
     * once more. The registry of the first term may still call its callback, and that
     * callback must not write anything, because the term that owns it has ended.</p>
     */
    @Test
    void theCallbackOfARetiredTermCannotChangeTheConfiguration() {
        ShenyuInstanceRegisterRepository firstTerm = mock(ShenyuInstanceRegisterRepository.class);
        ShenyuInstanceRegisterRepository secondTerm = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", firstTerm, secondTerm);
        processor.createDiscovery(discovery());

        processor.createProxySelector(handler(SERVICE), selector("sel-1"));
        ArgumentCaptor<ChangedEventListener> retired = ArgumentCaptor.forClass(ChangedEventListener.class);
        verify(firstTerm).watchInstances(eq(SERVICE), retired.capture());

        // the Admin loses the leadership and wins it again
        processor.stop();
        processor.start();
        processor.createDiscovery(discovery());
        processor.createProxySelector(handler(SERVICE), selector("sel-1"));
        clearInvocations(upstreamMapper, eventPublisher);

        retired.getValue().onEvent(SERVICE, "{\"url\":\"127.0.0.1:8082\",\"weight\":50,\"status\":0}", ChangedEventListener.Event.ADDED);
        verifyNoInteractions(upstreamMapper);
        verifyNoInteractions(eventPublisher);
    }

    /**
     * A callback from the retired term returns without waiting for the registry client to close.
     */
    @Test
    void theFirstTermCallbackDoesNotWaitForCloseOrPublish() throws Exception {
        ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);
        CountDownLatch closeStarted = new CountDownLatch(1);
        CountDownLatch closeMayFinish = new CountDownLatch(1);
        doAnswer(invocation -> {
            closeStarted.countDown();
            assertTrue(closeMayFinish.await(5, TimeUnit.SECONDS));
            return null;
        }).when(repository).close();
        repositoryLoader.stubRepositories("nacos", repository);
        processor.createDiscovery(discovery());
        processor.createProxySelector(handler(SERVICE), selector("sel-1"));
        ArgumentCaptor<ChangedEventListener> firstTerm = ArgumentCaptor.forClass(ChangedEventListener.class);
        verify(repository).watchInstances(eq(SERVICE), firstTerm.capture());

        firstTerm.getValue().onEvent(SERVICE, "{\"url\":\"127.0.0.1:8082\",\"weight\":50,\"status\":0}", ChangedEventListener.Event.ADDED);
        verify(upstreamMapper).insert(any());
        verify(eventPublisher, atLeastOnce()).publishEvent(any());
        clearInvocations(upstreamMapper, eventPublisher);

        verifyConcurrentOperationsDuringClose(firstTerm.getValue(), closeStarted, closeMayFinish);
        verifyNoInteractions(upstreamMapper);
        verifyNoInteractions(eventPublisher);
    }

    private void verifyConcurrentOperationsDuringClose(final ChangedEventListener callback, final CountDownLatch closeStarted,
                                                        final CountDownLatch closeMayFinish) throws Exception {
        final CompletableFuture<Void> demotion = CompletableFuture.runAsync(processor::stop);
        try {
            assertTrue(closeStarted.await(5, TimeUnit.SECONDS));
            assertFalse(processor.isActive());
            CompletableFuture.runAsync(() -> callback.onEvent(SERVICE, "{\"url\":\"127.0.0.1:8083\",\"weight\":50,\"status\":0}",
                    ChangedEventListener.Event.ADDED)).get(2, TimeUnit.SECONDS);
            CompletableFuture.runAsync(() -> processor.createProxySelector(handler(SERVICE), selector("sel-2"))).get(2, TimeUnit.SECONDS);
            assertFalse(demotion.isDone());
        } finally {
            closeMayFinish.countDown();
            demotion.get(5, TimeUnit.SECONDS);
        }
    }

    /**
     * The callback of the current term changes the configuration.
     */
    @Test
    void theCallbackOfTheCurrentTermChangesTheConfiguration() {
        ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", repository);
        when(repository.selectInstances(SERVICE)).thenReturn(List.of(new InstanceEntity(SERVICE, "127.0.0.1", 8080)));
        processor.createDiscovery(discovery());

        processor.createProxySelector(handler(SERVICE), selector("sel-1"));
        ArgumentCaptor<ChangedEventListener> current = ArgumentCaptor.forClass(ChangedEventListener.class);
        verify(repository).watchInstances(eq(SERVICE), current.capture());

        current.getValue().onEvent(SERVICE, "{\"url\":\"127.0.0.1:8082\",\"weight\":50,\"status\":0}", ChangedEventListener.Event.ADDED);
        verify(upstreamMapper).insert(any());
    }

    /**
     * The demotion waits for the callback that is running.
     *
     * <p>A callback that has already started must not write the configuration after the
     * demotion, so the demotion has to wait for it.</p>
     */
    @Test
    void theDemotionWaitsForTheRunningCallback() throws Exception {
        ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", repository);
        processor.createDiscovery(discovery());
        processor.createProxySelector(handler(SERVICE), selector("sel-1"));
        ArgumentCaptor<ChangedEventListener> current = ArgumentCaptor.forClass(ChangedEventListener.class);
        verify(repository).watchInstances(eq(SERVICE), current.capture());

        CountDownLatch callbackStarted = new CountDownLatch(1);
        CountDownLatch callbackMayFinish = new CountDownLatch(1);
        AtomicBoolean callbackFinished = new AtomicBoolean();
        doAnswerOnInsert(callbackStarted, callbackMayFinish, callbackFinished);
        doAnswer(invocation -> {
            assertTrue(callbackFinished.get(), "registry close must wait for the running callback");
            return null;
        }).when(repository).close();

        final CompletableFuture<Void> callback = CompletableFuture.runAsync(() -> current.getValue()
                .onEvent(SERVICE, "{\"url\":\"127.0.0.1:8082\",\"weight\":50,\"status\":0}", ChangedEventListener.Event.ADDED));
        assertTrue(callbackStarted.await(5, TimeUnit.SECONDS));
        final CountDownLatch demotionStarted = new CountDownLatch(1);
        final CompletableFuture<Void> demotion = CompletableFuture.runAsync(() -> {
            demotionStarted.countDown();
            processor.stop();
        });
        try {
            assertTrue(demotionStarted.await(5, TimeUnit.SECONDS));
            assertFalse(demotion.isDone());
            verify(repository, never()).close();
        } finally {
            callbackMayFinish.countDown();
            callback.get(5, TimeUnit.SECONDS);
            demotion.get(5, TimeUnit.SECONDS);
        }
        verify(repository).close();
        assertFalse(processor.isActive());
    }

    /**
     * A processor that does not own its watches does not subscribe them.
     */
    @Test
    void aProcessorThatDoesNotOwnItsWatchesDoesNotSubscribeThem() {
        ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", repository);
        processor.stop();

        processor.createDiscovery(discovery());
        processor.createProxySelector(handler(SERVICE), selector("sel-1"));

        verify(repository, never()).watchInstances(any(), any());
        assertEquals(0, processor.watchCount());
    }

    @Test
    void namespaceSyncOnStandbyDoesNotInitializeOrSubscribe() {
        RegistrationFencingGuard guard = mock(RegistrationFencingGuard.class);
        processor = new DefaultDiscoveryProcessor(upstreamMapper, guard);
        processor.setApplicationEventPublisher(eventPublisher);
        ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", repository);

        DiscoveryServiceImpl service = discoveryService();
        try {
            service.syncDataByNamespaceId("payments");
            verifyNoInteractions(repository, upstreamMapper, eventPublisher, guard);
            assertFalse(processor.isActive());
        } finally {
            service.close();
        }
    }

    @Test
    void stopEurekaDiscoveryClosesTheDefaultProcessorAndRejectsLaterSync() {
        ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", repository);
        DiscoveryServiceImpl service = discoveryService();
        try {
            processor.stop();
            service.startEurekaDiscovery(false);
            assertTrue(processor.isActive());
            service.syncDataByNamespaceId("payments");
            verify(repository).watchInstances(eq(SERVICE), any());

            service.stopEurekaDiscovery();
            verify(repository).close();
            assertFalse(processor.isActive());
            clearInvocations(repository);
            service.syncDataByNamespaceId("payments");
            verifyNoInteractions(repository);
        } finally {
            service.close();
        }
    }

    private DiscoveryServiceImpl discoveryService() {
        DiscoveryMapper discoveries = mock(DiscoveryMapper.class);
        when(discoveries.selectAllByNamespaceId("payments")).thenReturn(List.of(discovery()));
        SelectorMapper selectors = mock(SelectorMapper.class);
        when(selectors.selectByDiscoveryId(DISCOVERY_ID)).thenReturn(List.of(
                SelectorDO.builder().id("sel-1").selectorName(SERVICE).namespaceId("payments").build()));
        DiscoveryHandlerMapper handlers = mock(DiscoveryHandlerMapper.class);
        when(handlers.selectBySelectorId("sel-1")).thenReturn(DiscoveryHandlerDO.builder()
                .id("handler-1").discoveryId(DISCOVERY_ID).listenerNode(SERVICE).handler("{}").build());
        DiscoveryProcessorHolder holder = new DiscoveryProcessorHolder(processor, mock(DiscoveryProcessor.class), mock(APDiscoveryProcessor.class));
        return new DiscoveryServiceImpl(discoveries, mock(ProxySelectorMapper.class), mock(DiscoveryRelMapper.class), handlers, selectors,
                holder, mock(RegistrationFencingGuard.class), mock(PlatformTransactionManager.class), mock(PluginMapper.class), upstreamMapper);
    }

    /**
     * The demotion releases the registry client and the callbacks.
     */
    @Test
    void theDemotionReleasesTheRegistryClientAndTheCallbacks() {
        ShenyuInstanceRegisterRepository repository = mock(ShenyuInstanceRegisterRepository.class);
        repositoryLoader.stubRepositories("nacos", repository);
        processor.createDiscovery(discovery());
        processor.createProxySelector(handler(SERVICE), selector("sel-1"));
        assertEquals(1, processor.watchCount());

        processor.stop();

        verify(repository).close();
        assertFalse(processor.isActive());
        assertEquals(0, processor.watchCount());
    }

    private void doAnswerOnInsert(final CountDownLatch callbackStarted, final CountDownLatch callbackMayFinish,
                                   final AtomicBoolean callbackFinished) {
        doAnswer(invocation -> {
            callbackStarted.countDown();
            assertTrue(callbackMayFinish.await(5, TimeUnit.SECONDS));
            callbackFinished.set(true);
            return 1;
        }).when(upstreamMapper).insert(any());
    }

    private void assertThrows(final Runnable action) {
        org.junit.jupiter.api.Assertions.assertThrows(RuntimeException.class, action::run);
    }

    private DiscoveryDO discovery() {
        DiscoveryDO discoveryDO = new DiscoveryDO();
        discoveryDO.setId(DISCOVERY_ID);
        discoveryDO.setDiscoveryName("payments");
        discoveryDO.setDiscoveryType("nacos");
        discoveryDO.setServerList("127.0.0.1:8848");
        discoveryDO.setProps("{}");
        return discoveryDO;
    }

    private DiscoveryDO otherDiscovery() {
        DiscoveryDO discoveryDO = discovery();
        discoveryDO.setId("other");
        discoveryDO.setDiscoveryName("shipping");
        return discoveryDO;
    }

    private DiscoveryHandlerDTO handler(final String service) {
        DiscoveryHandlerDTO handlerDTO = new DiscoveryHandlerDTO();
        handlerDTO.setId("handler-" + service);
        handlerDTO.setDiscoveryId(DISCOVERY_ID);
        handlerDTO.setListenerNode(service);
        handlerDTO.setHandler("{}");
        return handlerDTO;
    }

    private DiscoveryHandlerDTO otherHandler(final String service) {
        DiscoveryHandlerDTO handlerDTO = handler(service);
        handlerDTO.setId("other-handler-" + service);
        handlerDTO.setDiscoveryId("other");
        return handlerDTO;
    }

    private ProxySelectorDTO selector(final String id) {
        ProxySelectorDTO proxySelectorDTO = new ProxySelectorDTO();
        proxySelectorDTO.setId(id);
        proxySelectorDTO.setName(id);
        proxySelectorDTO.setPluginName("divide");
        proxySelectorDTO.setNamespaceId("payments");
        return proxySelectorDTO;
    }
}

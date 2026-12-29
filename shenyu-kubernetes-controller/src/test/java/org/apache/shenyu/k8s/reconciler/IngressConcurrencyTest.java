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

package org.apache.shenyu.k8s.reconciler;

import io.kubernetes.client.extended.controller.reconciler.Request;
import io.kubernetes.client.informer.SharedIndexInformer;
import io.kubernetes.client.informer.cache.Indexer;
import io.kubernetes.client.openapi.ApiClient;
import io.kubernetes.client.openapi.models.CoreV1EndpointPort;
import io.kubernetes.client.openapi.models.V1EndpointAddress;
import io.kubernetes.client.openapi.models.V1EndpointSubsetBuilder;
import io.kubernetes.client.openapi.models.V1Endpoints;
import io.kubernetes.client.openapi.models.V1EndpointsBuilder;
import io.kubernetes.client.openapi.models.V1HTTPIngressPathBuilder;
import io.kubernetes.client.openapi.models.V1Ingress;
import io.kubernetes.client.openapi.models.V1IngressBackendBuilder;
import io.kubernetes.client.openapi.models.V1IngressBuilder;
import io.kubernetes.client.openapi.models.V1IngressRuleBuilder;
import io.kubernetes.client.openapi.models.V1Service;
import io.kubernetes.client.openapi.models.V1ServiceBuilder;
import io.kubernetes.client.openapi.models.V1ServicePort;
import org.apache.shenyu.common.config.ssl.ShenyuSniAsyncMapping;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.k8s.cache.IngressCache;
import org.apache.shenyu.k8s.cache.IngressSelectorCache;
import org.apache.shenyu.k8s.cache.ServiceIngressCache;
import org.apache.shenyu.k8s.common.PublishedUpstream;
import org.apache.shenyu.k8s.parser.IngressParser;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.concurrent.locks.Lock;
import java.util.concurrent.locks.LockSupport;
import java.util.concurrent.locks.ReentrantLock;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Latch-synchronized concurrency regression tests for Ingress and Endpoints reconciliation.
 */
public final class IngressConcurrencyTest {

    private static final String NS = "conc-ns";

    private static final String INGRESS = "conc-ing";

    private static final String PRIMARY = "primary-svc";

    private static final String FALLBACK = "fallback-svc";

    private static final int PORT = 8080;

    private static final long TIMEOUT_SECONDS = 5L;

    private Indexer<V1Ingress> ingressIndexer;

    private Indexer<V1Service> serviceIndexer;

    private Indexer<V1Endpoints> endpointsIndexer;

    private SharedIndexInformer<V1Service> serviceInformer;

    private SharedIndexInformer<V1Endpoints> endpointsInformer;

    private ShenyuCacheRepository repository;

    private Map<String, SelectorData> selectorStore;

    private Map<String, List<PublishedUpstream>> upstreamStore;

    private IngressReconciler ingressReconciler;

    private EndpointsReconciler endpointsReconciler;

    private ExecutorService executor;

    @BeforeEach
    @SuppressWarnings("unchecked")
    public void setUp() {
        executor = Executors.newFixedThreadPool(2);
        selectorStore = new ConcurrentHashMap<>();
        upstreamStore = new ConcurrentHashMap<>();
        SharedIndexInformer<V1Ingress> ingressInformer = mock(SharedIndexInformer.class);
        ingressIndexer = mock(Indexer.class);
        when(ingressInformer.getIndexer()).thenReturn(ingressIndexer);

        serviceInformer = mock(SharedIndexInformer.class);
        serviceIndexer = mock(Indexer.class);
        when(serviceInformer.getIndexer()).thenReturn(serviceIndexer);

        endpointsInformer = mock(SharedIndexInformer.class);
        endpointsIndexer = mock(Indexer.class);
        when(endpointsInformer.getIndexer()).thenReturn(endpointsIndexer);

        repository = mock(ShenyuCacheRepository.class);
        when(repository.findRuleDataList(anyString())).thenReturn(Collections.emptyList());
        doAnswer(inv -> {
            SelectorData data = inv.getArgument(0);
            selectorStore.put(data.getId(), data);
            return null;
        }).when(repository).saveOrUpdateSelectorData(any());
        doAnswer(inv -> {
            SelectorData data = inv.getArgument(0);
            List<PublishedUpstream> upstreams = inv.getArgument(1);
            selectorStore.put(data.getId(), data);
            upstreamStore.put(data.getId(), upstreams);
            return null;
        }).when(repository).saveOrUpdateSelectorData(any(), any());
        doAnswer(inv -> {
            SelectorData data = inv.getArgument(0);
            selectorStore.put(data.getId(), data);
            upstreamStore.put(data.getId(), Collections.emptyList());
            return null;
        }).when(repository).saveSelectorWithoutUpstreams(any());
        doAnswer(inv -> {
            String selectorId = inv.getArgument(1);
            selectorStore.remove(selectorId);
            upstreamStore.remove(selectorId);
            return null;
        }).when(repository).deleteSelectorData(anyString(), anyString());
        when(repository.findSelectorData(anyString(), anyString())).thenAnswer(inv -> selectorStore.get(inv.getArgument(1)));

        ingressReconciler = new IngressReconciler(ingressInformer, mock(SharedIndexInformer.class), repository,
                new ShenyuSniAsyncMapping(), new IngressParser(serviceInformer, endpointsInformer), mock(ApiClient.class));
        endpointsReconciler = new EndpointsReconciler(endpointsInformer, serviceInformer, repository);

        mockService(PRIMARY, PORT);
        mockService(FALLBACK, PORT);
        cleanupCaches();
    }

    @AfterEach
    public void tearDown() {
        executor.shutdownNow();
        cleanupCaches();
    }

    @Test
    public void testEndpointsRefreshRacingWithIngressDeleteNeverResurrectsSelector() throws Exception {
        mockIngress("shenyu", true);
        mockEndpoints(PRIMARY, "10.0.0.1");
        ingressReconciler.reconcile(new Request(NS, INGRESS));
        assertEquals(1, selectorStore.size());

        CountDownLatch inRefresh = new CountDownLatch(1);
        CountDownLatch releaseRefresh = new CountDownLatch(1);
        when(endpointsIndexer.getByKey(NS + "/" + PRIMARY)).thenAnswer(inv -> {
            inRefresh.countDown();
            assertTrue(releaseRefresh.await(TIMEOUT_SECONDS, TimeUnit.SECONDS));
            return endpoints(PRIMARY, "10.0.0.2");
        });

        final Future<?> refreshFuture = executor.submit(() -> endpointsReconciler.reconcile(new Request(NS, PRIMARY)));
        assertTrue(inRefresh.await(TIMEOUT_SECONDS, TimeUnit.SECONDS));

        // Delete starts while refresh is paused after reading the live selector snapshot.
        when(ingressIndexer.getByKey(NS + "/" + INGRESS)).thenReturn(null);
        final Future<?> deleteFuture = executor.submit(() -> ingressReconciler.reconcile(new Request(NS, INGRESS)));
        awaitQueuedOrDone(deleteFuture);
        releaseRefresh.countDown();
        refreshFuture.get(TIMEOUT_SECONDS, TimeUnit.SECONDS);
        deleteFuture.get(TIMEOUT_SECONDS, TimeUnit.SECONDS);

        assertTrue(selectorStore.isEmpty());
        assertNull(IngressCache.getInstance().get(NS, INGRESS));
        assertNull(IngressSelectorCache.getInstance().get(NS, INGRESS, PluginEnum.DIVIDE.getName()));
    }

    @Test
    public void testEndpointsArrivingBeforeRelationRegistrationIsStillApplied() throws Exception {
        mockIngress("shenyu", false);
        AtomicBoolean injected = new AtomicBoolean(false);
        AtomicBoolean refreshDone = new AtomicBoolean(false);
        CountDownLatch refreshStarted = new CountDownLatch(1);
        AtomicReference<Future<?>> refreshRef = new AtomicReference<>();
        when(endpointsIndexer.getByKey(NS + "/" + PRIMARY)).thenAnswer(inv -> {
            if (injected.compareAndSet(false, true)) {
                refreshRef.set(executor.submit(() -> {
                    refreshStarted.countDown();
                    endpointsReconciler.reconcile(new Request(NS, PRIMARY));
                    refreshDone.set(true);
                }));
                assertTrue(refreshStarted.await(TIMEOUT_SECONDS, TimeUnit.SECONDS));
                awaitQueuedOrDone(refreshDone);
                return endpoints(PRIMARY, "10.0.0.1");
            }
            return endpoints(PRIMARY, "10.0.0.2");
        });

        ingressReconciler.reconcile(new Request(NS, INGRESS));
        assertNotNull(refreshRef.get());
        refreshRef.get().get(TIMEOUT_SECONDS, TimeUnit.SECONDS);

        assertEquals(1, selectorStore.size());
        SelectorData selector = selectorStore.values().iterator().next();
        assertEquals("[]", selector.getHandle());
        assertTrue(upstreamStore.get(selector.getId()).stream().anyMatch(u -> ("10.0.0.2:" + PORT).equals(u.url())));
    }

    @Test
    public void testConcurrentPrimaryAndFallbackUpdatesConvergeToPrimary() throws Exception {
        mockIngress("shenyu", true);
        when(endpointsIndexer.getByKey(NS + "/" + PRIMARY)).thenReturn(null);
        mockEndpoints(FALLBACK, "10.0.0.99");
        ingressReconciler.reconcile(new Request(NS, INGRESS));
        SelectorData initialSelector = selectorStore.values().iterator().next();
        assertEquals("[]", initialSelector.getHandle());
        assertTrue(upstreamStore.get(initialSelector.getId()).stream().anyMatch(u -> ("10.0.0.99:" + PORT).equals(u.url())));

        CountDownLatch inFallbackRefresh = new CountDownLatch(1);
        CountDownLatch releaseFallbackRefresh = new CountDownLatch(1);
        when(endpointsIndexer.getByKey(NS + "/" + FALLBACK)).thenAnswer(inv -> {
            inFallbackRefresh.countDown();
            assertTrue(releaseFallbackRefresh.await(TIMEOUT_SECONDS, TimeUnit.SECONDS));
            return endpoints(FALLBACK, "10.0.0.88");
        });

        final Future<?> fallbackUpdate = executor.submit(() -> endpointsReconciler.reconcile(new Request(NS, FALLBACK)));
        assertTrue(inFallbackRefresh.await(TIMEOUT_SECONDS, TimeUnit.SECONDS));

        // Bring primary online while fallback refresh is paused after resolving fallback;
        // without the Ingress lock, primary would publish first and fallback would overwrite it.
        mockEndpoints(PRIMARY, "10.0.0.2");
        final Future<?> primaryUpdate = executor.submit(() -> endpointsReconciler.reconcile(new Request(NS, PRIMARY)));
        awaitQueuedOrDone(primaryUpdate);
        releaseFallbackRefresh.countDown();
        fallbackUpdate.get(TIMEOUT_SECONDS, TimeUnit.SECONDS);
        primaryUpdate.get(TIMEOUT_SECONDS, TimeUnit.SECONDS);

        assertEquals(1, selectorStore.size());
        SelectorData selector = selectorStore.values().iterator().next();
        assertEquals("[]", selector.getHandle());
        assertTrue(upstreamStore.get(selector.getId()).stream().anyMatch(u -> ("10.0.0.2:" + PORT).equals(u.url())));
    }

    @Test
    public void testIngressClassRemovalRacingWithEndpointsUpdateLeavesNoOrphans() throws Exception {
        mockIngress("shenyu", true);
        mockEndpoints(PRIMARY, "10.0.0.1");
        ingressReconciler.reconcile(new Request(NS, INGRESS));
        assertNotNull(IngressCache.getInstance().get(NS, INGRESS));

        CountDownLatch inRefresh = new CountDownLatch(1);
        CountDownLatch releaseRefresh = new CountDownLatch(1);
        when(endpointsIndexer.getByKey(NS + "/" + PRIMARY)).thenAnswer(inv -> {
            inRefresh.countDown();
            assertTrue(releaseRefresh.await(TIMEOUT_SECONDS, TimeUnit.SECONDS));
            return endpoints(PRIMARY, "10.0.0.2");
        });

        final Future<?> refresh = executor.submit(() -> endpointsReconciler.reconcile(new Request(NS, PRIMARY)));
        assertTrue(inRefresh.await(TIMEOUT_SECONDS, TimeUnit.SECONDS));

        mockIngress("nginx", true);
        final Future<?> classRemoval = executor.submit(() -> ingressReconciler.reconcile(new Request(NS, INGRESS)));
        awaitQueuedOrDone(classRemoval);
        releaseRefresh.countDown();
        refresh.get(TIMEOUT_SECONDS, TimeUnit.SECONDS);
        classRemoval.get(TIMEOUT_SECONDS, TimeUnit.SECONDS);

        assertTrue(selectorStore.isEmpty());
        assertNull(IngressCache.getInstance().get(NS, INGRESS));
        assertNull(IngressSelectorCache.getInstance().get(NS, INGRESS, PluginEnum.DIVIDE.getName()));
        assertTrue(ServiceIngressCache.getInstance().getIngressName(NS, PRIMARY).isEmpty());
    }

    private void awaitQueuedOrDone(final Future<?> future) {
        Lock lock = IngressLocks.get(NS, INGRESS);
        if (!(lock instanceof ReentrantLock reentrantLock)) {
            return;
        }
        long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(TIMEOUT_SECONDS);
        while (!future.isDone() && !reentrantLock.hasQueuedThreads() && System.nanoTime() < deadline) {
            LockSupport.parkNanos(TimeUnit.MILLISECONDS.toNanos(1));
        }
        assertTrue(future.isDone() || reentrantLock.hasQueuedThreads(),
                "timed out waiting for competing reconcile to finish or queue on the Ingress lock");
    }

    private void awaitQueuedOrDone(final AtomicBoolean done) {
        Lock lock = IngressLocks.get(NS, INGRESS);
        if (!(lock instanceof ReentrantLock reentrantLock)) {
            return;
        }
        long deadline = System.nanoTime() + TimeUnit.SECONDS.toNanos(TIMEOUT_SECONDS);
        while (!done.get() && !reentrantLock.hasQueuedThreads() && System.nanoTime() < deadline) {
            LockSupport.parkNanos(TimeUnit.MILLISECONDS.toNanos(1));
        }
        assertTrue(done.get() || reentrantLock.hasQueuedThreads(),
                "timed out waiting for competing refresh to finish or queue on the Ingress lock");
    }

    private void mockIngress(final String ingressClass, final boolean withFallback) {
        V1IngressBuilder builder = new V1IngressBuilder()
                .withNewMetadata().withNamespace(NS).withName(INGRESS).endMetadata()
                .withNewSpec()
                .withIngressClassName(ingressClass)
                .withRules(new V1IngressRuleBuilder().withNewHttp().withPaths(
                        new V1HTTPIngressPathBuilder().withPath("/api").withPathType("Prefix")
                                .withNewBackend().withNewService().withName(PRIMARY)
                                .withNewPort().withNumber(PORT).endPort().endService().endBackend().build())
                        .endHttp().build())
                .endSpec();
        if (withFallback) {
            builder.editSpec().withDefaultBackend(new V1IngressBackendBuilder()
                    .withNewService().withName(FALLBACK).withNewPort().withNumber(PORT).endPort().endService().build())
                    .endSpec();
        }
        when(ingressIndexer.getByKey(NS + "/" + INGRESS)).thenReturn(builder.build());
    }

    private void mockService(final String serviceName, final int port) {
        when(serviceIndexer.getByKey(NS + "/" + serviceName)).thenReturn(new V1ServiceBuilder()
                .withNewMetadata().withNamespace(NS).withName(serviceName).endMetadata()
                .withNewSpec().withPorts(new V1ServicePort().name("http").port(port).protocol("TCP")).endSpec()
                .build());
    }

    private void mockEndpoints(final String serviceName, final String ip) {
        when(endpointsIndexer.getByKey(NS + "/" + serviceName)).thenReturn(endpoints(serviceName, ip));
    }

    private static V1Endpoints endpoints(final String serviceName, final String ip) {
        return new V1EndpointsBuilder()
                .withNewMetadata().withNamespace(NS).withName(serviceName).endMetadata()
                .withSubsets(new V1EndpointSubsetBuilder()
                        .withAddresses(new V1EndpointAddress().ip(ip))
                        .withPorts(new CoreV1EndpointPort().name("http").port(PORT).protocol("TCP"))
                        .build())
                .build();
    }

    private void cleanupCaches() {
        IngressCache.getInstance().remove(NS, INGRESS);
        IngressSelectorCache.getInstance().remove(NS, INGRESS, PluginEnum.DIVIDE.getName());
        ServiceIngressCache.getInstance().removeAllIngressName(NS, PRIMARY);
        ServiceIngressCache.getInstance().removeAllIngressName(NS, FALLBACK);
    }
}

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

package org.apache.shenyu.k8s;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.k8s.common.PublishedUpstream;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.cache.UpstreamCheckTask;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonDiscoveryUpstreamDataSubscriber;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.apache.shenyu.plugin.divide.handler.DividePluginDataHandler;
import org.apache.shenyu.plugin.divide.handler.DivideUpstreamDataHandler;
import org.apache.shenyu.plugin.global.subsciber.MetaDataCacheSubscriber;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.InOrder;
import org.mockito.Mockito;
import org.springframework.context.ApplicationEventPublisher;

import java.lang.reflect.Field;
import java.sql.Timestamp;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;

/**
 * Regression tests for upstream snapshot replacement in ShenyuCacheRepository.
 *
 * <p>UpstreamCacheManager.submit merges by URL (removal only for entries explicitly marked
 * offline), so a full-snapshot save whose upstream set shrank must first drop the cached
 * list, otherwise a scaled-down backend keeps receiving traffic forever.
 */
public final class ShenyuCacheRepositoryTest {

    private static final String SELECTOR_ID = "gwapi-upstream-snapshot-test";

    private static final String DEFAULT_BACKEND_SELECTOR_ID = "1";

    private static final String UPSTREAM_A = "10.0.0.1:8189";

    private static final String UPSTREAM_B = "10.0.0.2:8189";

    private static final String HTTP_PROTOCOL = "http://";

    private static final String HTTPS_PROTOCOL = "https://";

    private static final int DEFAULT_WEIGHT = 100;

    private static final int MERGED_DEFAULT_WEIGHT = 200;

    private static final int REDUCED_WEIGHT = 50;

    private static final int WEIGHT_NINE = 9;

    private static final int WEIGHT_TEN = 10;

    private static final int WEIGHT_ELEVEN = 11;

    private static final int SATURATION_DELTA = 5;

    private static final int SORT_THREE = 3;

    private static final int SORT_FOUR = 4;

    private static final int CONCURRENCY_ROUNDS = 10;

    private static final long TIMEOUT_SECONDS = 5L;

    private static final long UPSTREAM_TIMESTAMP = 1_700_000_000_000L;

    private static final String HANDLE_WITH_TIMESTAMP = "[{\"weight\":50,\"warmup\":0,\"protocol\":\"http://\",\"upstreamHost\":\"\","
            + "\"upstreamUrl\":\"10.0.0.1:8189\",\"status\":true,\"timestamp\":" + UPSTREAM_TIMESTAMP + "}]";

    private final UpstreamCacheManager upstreamCacheManager = UpstreamCacheManager.getInstance();

    @AfterEach
    public void tearDown() {
        upstreamCacheManager.removeByKey(SELECTOR_ID);
        upstreamCacheManager.removeByKey(DEFAULT_BACKEND_SELECTOR_ID);
        BaseDataCache.getInstance().removeSelectDataByPluginName(PluginEnum.DIVIDE.getName());
        UpstreamCircuitBreaker.getInstance().resetSelector(SELECTOR_ID);
        UpstreamCircuitBreaker.getInstance().resetSelector(DEFAULT_BACKEND_SELECTOR_ID);
    }

    private ShenyuCacheRepository repository() {
        CommonDiscoveryUpstreamDataSubscriber discoverySubscriber =
                new CommonDiscoveryUpstreamDataSubscriber(List.of(new DivideUpstreamDataHandler()));
        return new ShenyuCacheRepository(Mockito.mock(CommonPluginDataSubscriber.class), discoverySubscriber,
                Mockito.mock(MetaDataSubscriber.class), Mockito.mock(MetaDataCacheSubscriber.class));
    }

    private Upstream upstream(final String url) {
        return Upstream.builder().url(url).weight(50).warmup(0).protocol("http://")
                .healthCheckEnabled(false).status(true).build();
    }

    private SelectorData selector(final String handle) {
        return SelectorData.builder()
                .id(SELECTOR_ID)
                .name("demo-route")
                .pluginName(PluginEnum.DIVIDE.getName())
                .handle(handle)
                .build();
    }

    private SelectorData selector(final String selectorId, final String handle, final int sort) {
        return SelectorData.builder()
                .id(selectorId)
                .name("demo-route")
                .pluginName(PluginEnum.DIVIDE.getName())
                .handle(handle)
                .sort(sort)
                .continued(true)
                .enabled(true)
                .build();
    }

    private String handleOf(final String... urls) {
        StringBuilder handle = new StringBuilder("[");
        for (int i = 0; i < urls.length; i++) {
            if (i > 0) {
                handle.append(",");
            }
            handle.append("{\"weight\":50,\"warmup\":0,\"protocol\":\"http://\",\"upstreamHost\":\"\",")
                    .append("\"upstreamUrl\":\"").append(urls[i]).append("\",\"status\":true,\"timestamp\":0}");
        }
        return handle.append("]").toString();
    }

    @Test
    public void testScaledDownUpstreamIsRemovedFromCache() {
        CommonDiscoveryUpstreamDataSubscriber discoverySubscriber = Mockito.spy(
                new CommonDiscoveryUpstreamDataSubscriber(List.of(new DivideUpstreamDataHandler())));
        upstreamCacheManager.submit(SELECTOR_ID, List.of(upstream("10.0.0.1:8189"), upstream("10.0.0.2:8189")));
        Assertions.assertEquals(2, upstreamCacheManager.findUpstreamListBySelectorId(SELECTOR_ID).size());

        repositoryOn(discoverySubscriber).saveOrUpdateSelectorData(selector(handleOf("10.0.0.1:8189")));

        List<Upstream> after = upstreamCacheManager.findUpstreamListBySelectorId(SELECTOR_ID);
        Assertions.assertEquals(1, after.size(), "scaled-down upstream must be evicted from the cache");
        Assertions.assertEquals("10.0.0.1:8189", after.get(0).getUrl());
        ArgumentCaptor<DiscoverySyncData> syncCaptor = ArgumentCaptor.forClass(DiscoverySyncData.class);
        Mockito.verify(discoverySubscriber).onSubscribe(syncCaptor.capture());
        Assertions.assertTrue(syncCaptor.getValue().getUpstreamDataList().stream()
                .anyMatch(data -> "10.0.0.2:8189".equals(data.getUrl()) && data.getStatus() == 1),
                "non-empty scale-down update must still emit offline marker");
    }

    @Test
    public void testUnchangedSnapshotKeepsUpstreams() {
        upstreamCacheManager.submit(SELECTOR_ID, List.of(upstream("10.0.0.1:8189")));

        repository().saveOrUpdateSelectorData(selector(handleOf("10.0.0.1:8189")));

        List<Upstream> after = upstreamCacheManager.findUpstreamListBySelectorId(SELECTOR_ID);
        Assertions.assertEquals(1, after.size());
        Assertions.assertEquals("10.0.0.1:8189", after.get(0).getUrl());
    }

    /**
     * deleteSelectorWithRules must remove every rule and then the selector even though findRuleDataList exposes
     * BaseDataCache's mutable internal list that each deleteRuleData call mutates — iterating over a copy is what
     * keeps this from throwing ConcurrentModificationException halfway through the cleanup.
     */
    @Test
    public void testDeleteSelectorWithRulesClearsRulesAndSelector() {
        CommonPluginDataSubscriber pluginSubscriber = new CommonPluginDataSubscriber(
                new ArrayList<>(), Mockito.mock(org.springframework.context.ApplicationEventPublisher.class),
                new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        ShenyuCacheRepository repository = new ShenyuCacheRepository(pluginSubscriber,
                Mockito.mock(CommonDiscoveryUpstreamDataSubscriber.class),
                Mockito.mock(MetaDataSubscriber.class), Mockito.mock(MetaDataCacheSubscriber.class));
        String selectorId = "gwapi-cascade-delete-test";
        BaseDataCache.getInstance().cacheRuleData(RuleData.builder()
                .id("rule-1").selectorId(selectorId).pluginName(PluginEnum.DIVIDE.getName()).sort(1).build());
        BaseDataCache.getInstance().cacheRuleData(RuleData.builder()
                .id("rule-2").selectorId(selectorId).pluginName(PluginEnum.DIVIDE.getName()).sort(2).build());

        repository.deleteSelectorWithRules(PluginEnum.DIVIDE.getName(), selectorId);

        Assertions.assertNull(BaseDataCache.getInstance().obtainRuleData(selectorId));
    }

    /** Request and redirect selectors carry object handles, not DivideUpstream arrays, and must not enter upstream discovery. */
    @Test
    public void testSaveOrUpdateSelectorDataForRequestAndRedirectPlugins() {
        CommonPluginDataSubscriber pluginSubscriber = Mockito.mock(CommonPluginDataSubscriber.class);
        ShenyuCacheRepository repository = new ShenyuCacheRepository(pluginSubscriber,
                Mockito.mock(CommonDiscoveryUpstreamDataSubscriber.class),
                Mockito.mock(MetaDataSubscriber.class), Mockito.mock(MetaDataCacheSubscriber.class));
        SelectorData requestSelector = SelectorData.builder()
                .id("gwapi-request-selector-test")
                .name("request-rule")
                .pluginName(PluginEnum.REQUEST.getName())
                .handle("{}")
                .build();
        SelectorData redirectSelector = SelectorData.builder()
                .id("gwapi-redirect-selector-test")
                .name("redirect-rule")
                .pluginName(PluginEnum.REDIRECT.getName())
                .handle("{\"httpStatusCode\":302}")
                .build();

        repository.saveOrUpdateSelectorData(requestSelector);
        repository.saveOrUpdateSelectorData(redirectSelector);

        Mockito.verify(pluginSubscriber).onSelectorSubscribe(requestSelector);
        Mockito.verify(pluginSubscriber).onSelectorSubscribe(redirectSelector);
    }

    /**
     * BaseDataCache.obtainRuleData returns null for a selector with no cached rules, and a first reconcile writes a
     * rule before any rule of that selector is cached, so saveOrUpdateRuleData must tolerate the empty case instead
     * of throwing NPE — that NPE aborted the Kubernetes reconciler loops and left the gateway without routing data.
     */
    @Test
    public void testSaveOrUpdateRuleDataWithUncachedSelectorSubscribesRule() {
        CommonPluginDataSubscriber pluginSubscriber = new CommonPluginDataSubscriber(
                new ArrayList<>(), Mockito.mock(org.springframework.context.ApplicationEventPublisher.class),
                new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        ShenyuCacheRepository repository = new ShenyuCacheRepository(pluginSubscriber,
                Mockito.mock(CommonDiscoveryUpstreamDataSubscriber.class),
                Mockito.mock(MetaDataSubscriber.class), Mockito.mock(MetaDataCacheSubscriber.class));
        String selectorId = "gwapi-rule-first-write-test";

        Assertions.assertDoesNotThrow(() -> repository.saveOrUpdateRuleData(RuleData.builder()
                .id("rule-1").selectorId(selectorId).pluginName(PluginEnum.DIVIDE.getName()).sort(1).build()));

        Assertions.assertEquals(1, repository.findRuleDataList(selectorId).size());
        BaseDataCache.getInstance().removeRuleDataBySelectorId(selectorId);
    }

    /** Reconcilers iterate findRuleDataList directly (e.g. */
    @Test
    public void testFindRuleDataListForUnknownSelectorIsEmpty() {
        List<RuleData> rules = repository().findRuleDataList("gwapi-no-such-selector");

        Assertions.assertNotNull(rules);
        Assertions.assertTrue(rules.isEmpty());
    }

    /**
     * HttpRouteParser writes "timestamp":0 into every upstream it resolves, so the reported creation and update
     * times of such an upstream are the current time, not the epoch.
     */
    @Test
    public void testUpstreamWithoutTimestampIsReportedAtTheCurrentTime() {
        CommonDiscoveryUpstreamDataSubscriber discoverySubscriber = Mockito.mock(CommonDiscoveryUpstreamDataSubscriber.class);
        long before = System.currentTimeMillis();

        repositoryOn(discoverySubscriber).saveOrUpdateSelectorData(selector(handleOf("10.0.0.1:8189")));

        DiscoveryUpstreamData upstreamData = reportedUpstream(discoverySubscriber);
        long after = System.currentTimeMillis();
        Assertions.assertTrue(between(upstreamData.getDateCreated().getTime(), before, after),
                "dateCreated must be the current time, was " + upstreamData.getDateCreated());
        Assertions.assertTrue(between(upstreamData.getDateUpdated().getTime(), before, after),
                "dateUpdated must be the current time, was " + upstreamData.getDateUpdated());
    }

    @Test
    public void testUpstreamWithTimestampIsReportedWithIt() {
        CommonDiscoveryUpstreamDataSubscriber discoverySubscriber = Mockito.mock(CommonDiscoveryUpstreamDataSubscriber.class);

        repositoryOn(discoverySubscriber).saveOrUpdateSelectorData(selector(HANDLE_WITH_TIMESTAMP));

        DiscoveryUpstreamData upstreamData = reportedUpstream(discoverySubscriber);
        Assertions.assertEquals(new Timestamp(UPSTREAM_TIMESTAMP), upstreamData.getDateCreated());
        Assertions.assertEquals(new Timestamp(UPSTREAM_TIMESTAMP), upstreamData.getDateUpdated());
    }

    @Test
    public void testSaveSelectorWithoutUpstreamsClearsHealthyUnhealthyBreakerAndIsIdempotent() throws Exception {
        CommonPluginDataSubscriber pluginSubscriber = new CommonPluginDataSubscriber(
                new ArrayList<>(), Mockito.mock(org.springframework.context.ApplicationEventPublisher.class),
                new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache());
        CommonDiscoveryUpstreamDataSubscriber discoverySubscriber = Mockito.spy(
                new CommonDiscoveryUpstreamDataSubscriber(List.of(new DivideUpstreamDataHandler())));
        final ShenyuCacheRepository repository = new ShenyuCacheRepository(pluginSubscriber, discoverySubscriber,
                Mockito.mock(MetaDataSubscriber.class), Mockito.mock(MetaDataCacheSubscriber.class));

        Upstream healthy = upstream("10.0.0.1:8189");
        final Upstream unhealthy = Upstream.builder().url("10.0.0.2:8189").weight(50).warmup(0).protocol("http://")
                .healthCheckEnabled(true).status(true).build();
        unhealthy.setHealthy(false);
        upstreamCacheManager.submit(SELECTOR_ID, List.of(healthy));
        Field taskField = UpstreamCacheManager.class.getDeclaredField("task");
        taskField.setAccessible(true);
        UpstreamCheckTask task = (UpstreamCheckTask) taskField.get(upstreamCacheManager);
        task.putToMap(task.getUnhealthyUpstream(), SELECTOR_ID, unhealthy);
        Assertions.assertEquals(1, upstreamCacheManager.findUpstreamListBySelectorId(SELECTOR_ID).size());
        Assertions.assertEquals(1, task.getUnhealthyUpstream().get(SELECTOR_ID).size());

        String breakerKey = UpstreamCircuitBreaker.buildKey(SELECTOR_ID, healthy);
        UpstreamCircuitBreaker.getInstance().recordFailure(breakerKey);
        UpstreamCircuitBreaker.getInstance().recordFailure(breakerKey);
        UpstreamCircuitBreaker.getInstance().recordFailure(breakerKey);
        Assertions.assertTrue(UpstreamCircuitBreaker.getInstance().isBlocking(breakerKey));

        try {
            SelectorData empty = selector("[]");
            repository.saveSelectorWithoutUpstreams(empty);

            Assertions.assertNull(upstreamCacheManager.findUpstreamListBySelectorId(SELECTOR_ID));
            List<Upstream> unhealthyAfter = task.getUnhealthyUpstream().get(SELECTOR_ID);
            Assertions.assertTrue(Objects.isNull(unhealthyAfter) || unhealthyAfter.isEmpty(),
                    "unhealthy pool must be cleared");
            Assertions.assertFalse(UpstreamCircuitBreaker.getInstance().isBlocking(breakerKey));
            Assertions.assertEquals("[]", repository.findSelectorData(PluginEnum.DIVIDE.getName(), SELECTOR_ID).getHandle());
            ArgumentCaptor<DiscoverySyncData> syncCaptor = ArgumentCaptor.forClass(DiscoverySyncData.class);
            Mockito.verify(discoverySubscriber, Mockito.times(1)).onSubscribe(syncCaptor.capture());
            Assertions.assertTrue(syncCaptor.getValue().getUpstreamDataList().isEmpty());

            repository.saveSelectorWithoutUpstreams(empty);
            Mockito.verify(discoverySubscriber, Mockito.times(1)).onSubscribe(Mockito.any());
        } finally {
            BaseDataCache.getInstance().removeSelectDataByPluginName(PluginEnum.DIVIDE.getName());
            task.getUnhealthyUpstream().remove(SELECTOR_ID);
            UpstreamCircuitBreaker.getInstance().resetSelector(SELECTOR_ID);
        }
    }

    @Test
    public void testSnapshotScaleDownRemovesStaleFromBothPoolsAndBreakerWithoutOfflineMarker() throws Exception {
        TestHarness harness = newHarness();
        UpstreamCheckTask task = upstreamCheckTask();
        PublishedUpstream first = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, DEFAULT_WEIGHT);
        PublishedUpstream second = PublishedUpstream.of(UPSTREAM_B, HTTP_PROTOCOL, DEFAULT_WEIGHT);
        try {
            harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", 1), List.of(first, second));
            Upstream cachedA = findCachedUpstream(SELECTOR_ID, UPSTREAM_A);
            Upstream cachedB = findCachedUpstream(SELECTOR_ID, UPSTREAM_B);
            Assertions.assertNotNull(cachedA);
            Assertions.assertNotNull(cachedB);

            final String breakerA = openBreaker(SELECTOR_ID, cachedA);
            final String breakerB = openBreaker(SELECTOR_ID, cachedB);
            task.putToMap(task.getUnhealthyUpstream(), SELECTOR_ID, cachedB);
            Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

            harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", 1), List.of(first));

            ArgumentCaptor<DiscoverySyncData> syncCaptor = ArgumentCaptor.forClass(DiscoverySyncData.class);
            Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(syncCaptor.capture());
            Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());
            List<DiscoveryUpstreamData> emitted = syncCaptor.getValue().getUpstreamDataList();
            Assertions.assertEquals(1, emitted.size());
            Assertions.assertEquals(UPSTREAM_A, emitted.get(0).getUrl());
            Assertions.assertEquals(0, emitted.get(0).getStatus());
            Map<String, Object> props = GsonUtils.getInstance().convertToMap(emitted.get(0).getProps());
            Assertions.assertEquals("0", String.valueOf(props.get("warmup")));
            Assertions.assertEquals("", String.valueOf(props.get("upstreamHost")));

            List<Upstream> healthyAfter = upstreamCacheManager.findUpstreamListBySelectorId(SELECTOR_ID);
            Assertions.assertEquals(1, healthyAfter.size());
            Assertions.assertEquals(UPSTREAM_A, healthyAfter.get(0).getUrl());
            List<Upstream> unhealthyAfter = task.getUnhealthyUpstream().get(SELECTOR_ID);
            Assertions.assertTrue(Objects.isNull(unhealthyAfter) || unhealthyAfter.isEmpty());
            Assertions.assertTrue(UpstreamCircuitBreaker.getInstance().isBlocking(breakerA));
            Assertions.assertFalse(UpstreamCircuitBreaker.getInstance().isBlocking(breakerB));
            Assertions.assertEquals("[]", harness.repository.findSelectorData(PluginEnum.DIVIDE.getName(), SELECTOR_ID).getHandle());
        } finally {
            task.getUnhealthyUpstream().remove(SELECTOR_ID);
        }
    }

    @Test
    public void testSnapshotScaleToZeroClearsBothPoolsBreakerAndIsIdempotent() throws Exception {
        TestHarness harness = newHarness();
        UpstreamCheckTask task = upstreamCheckTask();
        PublishedUpstream first = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, DEFAULT_WEIGHT);
        try {
            harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", 1), List.of(first));
            Upstream cachedA = findCachedUpstream(SELECTOR_ID, UPSTREAM_A);
            final String breakerA = openBreaker(SELECTOR_ID, cachedA);
            task.putToMap(task.getUnhealthyUpstream(), SELECTOR_ID, upstream(UPSTREAM_B));
            Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

            harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", 1), Collections.emptyList());

            Assertions.assertNull(upstreamCacheManager.findUpstreamListBySelectorId(SELECTOR_ID));
            List<Upstream> unhealthyAfter = task.getUnhealthyUpstream().get(SELECTOR_ID);
            Assertions.assertTrue(Objects.isNull(unhealthyAfter) || unhealthyAfter.isEmpty());
            Assertions.assertFalse(UpstreamCircuitBreaker.getInstance().isBlocking(breakerA));
            ArgumentCaptor<DiscoverySyncData> syncCaptor = ArgumentCaptor.forClass(DiscoverySyncData.class);
            Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(syncCaptor.capture());
            Assertions.assertTrue(syncCaptor.getValue().getUpstreamDataList().isEmpty());
            Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());

            harness.repository.saveSelectorWithoutUpstreams(selector(SELECTOR_ID, "[]", 1));
            harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", 1), Collections.emptyList());
            Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(Mockito.any());
            Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());
        } finally {
            task.getUnhealthyUpstream().remove(SELECTOR_ID);
        }
    }

    @Test
    public void testSnapshotOrderInsensitiveIdempotency() {
        TestHarness harness = newHarness();
        PublishedUpstream first = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, DEFAULT_WEIGHT);
        PublishedUpstream second = PublishedUpstream.of(UPSTREAM_B, HTTP_PROTOCOL, DEFAULT_WEIGHT);
        SelectorData selectorData = selector(SELECTOR_ID, "[]", 1);

        harness.repository.saveOrUpdateSelectorData(selectorData, List.of(first, first, second));
        InOrder order = Mockito.inOrder(harness.discoverySubscriber, harness.pluginSubscriber);
        ArgumentCaptor<DiscoverySyncData> initialCaptor = ArgumentCaptor.forClass(DiscoverySyncData.class);
        order.verify(harness.discoverySubscriber).onSubscribe(initialCaptor.capture());
        order.verify(harness.pluginSubscriber).onSelectorSubscribe(Mockito.any());
        List<DiscoveryUpstreamData> initialUpstreams = initialCaptor.getValue().getUpstreamDataList();
        Assertions.assertEquals(2, initialUpstreams.size());
        Assertions.assertEquals(MERGED_DEFAULT_WEIGHT, findPublishedUpstream(initialUpstreams, UPSTREAM_A).getWeight());
        Assertions.assertEquals(DEFAULT_WEIGHT, findPublishedUpstream(initialUpstreams, UPSTREAM_B).getWeight());
        Assertions.assertEquals(MERGED_DEFAULT_WEIGHT, findCachedUpstream(SELECTOR_ID, UPSTREAM_A).getWeight());

        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);
        harness.repository.saveOrUpdateSelectorData(selectorData, List.of(second, first, first));
        Mockito.verify(harness.discoverySubscriber, Mockito.never()).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());

        harness.repository.saveOrUpdateSelectorData(selectorData, List.of(first, second));
        ArgumentCaptor<DiscoverySyncData> reducedCaptor = ArgumentCaptor.forClass(DiscoverySyncData.class);
        Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(reducedCaptor.capture());
        Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());
        List<DiscoveryUpstreamData> reducedUpstreams = reducedCaptor.getValue().getUpstreamDataList();
        Assertions.assertEquals(2, reducedUpstreams.size());
        Assertions.assertEquals(DEFAULT_WEIGHT, findPublishedUpstream(reducedUpstreams, UPSTREAM_A).getWeight());
        Assertions.assertEquals(DEFAULT_WEIGHT, findCachedUpstream(SELECTOR_ID, UPSTREAM_A).getWeight());
    }

    @Test
    public void testDuplicateUpstreamWeightsStayConsistentAcrossColdStartAndUpdate() {
        TestHarness harness = newHarness();
        SelectorData selectorData = selector(SELECTOR_ID, "[]", 1);
        PublishedUpstream duplicateLow = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, 1);
        PublishedUpstream duplicateHigh = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, WEIGHT_NINE);
        PublishedUpstream sameUrlHttps = PublishedUpstream.of(UPSTREAM_A, HTTPS_PROTOCOL, WEIGHT_TEN);
        PublishedUpstream siblingInitial = PublishedUpstream.of(UPSTREAM_B, HTTP_PROTOCOL, WEIGHT_TEN);

        harness.repository.saveOrUpdateSelectorData(selectorData, List.of(duplicateLow, duplicateHigh, sameUrlHttps, siblingInitial));
        ArgumentCaptor<DiscoverySyncData> initialCaptor = ArgumentCaptor.forClass(DiscoverySyncData.class);
        Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(initialCaptor.capture());
        List<DiscoveryUpstreamData> initialUpstreams = initialCaptor.getValue().getUpstreamDataList();
        Assertions.assertEquals(SORT_THREE, initialUpstreams.size());
        Assertions.assertEquals(WEIGHT_TEN, findPublishedUpstream(initialUpstreams, HTTP_PROTOCOL, UPSTREAM_A).getWeight());
        Assertions.assertEquals(WEIGHT_TEN, findPublishedUpstream(initialUpstreams, HTTPS_PROTOCOL, UPSTREAM_A).getWeight());
        Assertions.assertEquals(WEIGHT_TEN, findPublishedUpstream(initialUpstreams, HTTP_PROTOCOL, UPSTREAM_B).getWeight());
        Assertions.assertEquals(WEIGHT_TEN, findCachedUpstream(SELECTOR_ID, HTTP_PROTOCOL, UPSTREAM_A).getWeight());
        Assertions.assertEquals(WEIGHT_TEN, findCachedUpstream(SELECTOR_ID, HTTPS_PROTOCOL, UPSTREAM_A).getWeight());
        Assertions.assertEquals(WEIGHT_TEN, findCachedUpstream(SELECTOR_ID, HTTP_PROTOCOL, UPSTREAM_B).getWeight());

        // Equivalent aggregated weight must not republish.
        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);
        PublishedUpstream equivalentCombined = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, WEIGHT_TEN);
        harness.repository.saveOrUpdateSelectorData(selectorData, List.of(equivalentCombined, sameUrlHttps, siblingInitial));
        Mockito.verify(harness.discoverySubscriber, Mockito.never()).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());

        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);
        PublishedUpstream siblingUpdated = PublishedUpstream.of(UPSTREAM_B, HTTP_PROTOCOL, WEIGHT_ELEVEN);
        harness.repository.saveOrUpdateSelectorData(selectorData, List.of(duplicateHigh, duplicateLow, sameUrlHttps, siblingUpdated));
        Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());
        Assertions.assertEquals(WEIGHT_TEN, findCachedUpstream(SELECTOR_ID, HTTP_PROTOCOL, UPSTREAM_A).getWeight());
        Assertions.assertEquals(WEIGHT_TEN, findCachedUpstream(SELECTOR_ID, HTTPS_PROTOCOL, UPSTREAM_A).getWeight());
        Assertions.assertEquals(WEIGHT_ELEVEN, findCachedUpstream(SELECTOR_ID, HTTP_PROTOCOL, UPSTREAM_B).getWeight());

        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);
        PublishedUpstream maxWeight = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, Integer.MAX_VALUE);
        PublishedUpstream deltaWeight = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, SATURATION_DELTA);
        harness.repository.saveOrUpdateSelectorData(selectorData, List.of(maxWeight, deltaWeight));
        ArgumentCaptor<DiscoverySyncData> saturatedCaptor = ArgumentCaptor.forClass(DiscoverySyncData.class);
        Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(saturatedCaptor.capture());
        Assertions.assertEquals(1, saturatedCaptor.getValue().getUpstreamDataList().size());
        Assertions.assertEquals(Integer.MAX_VALUE, saturatedCaptor.getValue().getUpstreamDataList().get(0).getWeight());
        Assertions.assertEquals(Integer.MAX_VALUE, findCachedUpstream(SELECTOR_ID, HTTP_PROTOCOL, UPSTREAM_A).getWeight());
    }

    @Test
    public void testSnapshotSkipsRepublishWhenHealthyPoolDivergesFromPublishedSet() throws Exception {
        TestHarness harness = newHarness();
        UpstreamCheckTask task = upstreamCheckTask();
        PublishedUpstream first = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, DEFAULT_WEIGHT);
        SelectorData selectorData = selector(SELECTOR_ID, "[]", 1);
        try {
            harness.repository.saveOrUpdateSelectorData(selectorData, List.of(first));
            Upstream cachedA = findCachedUpstream(SELECTOR_ID, UPSTREAM_A);
            Assertions.assertNotNull(cachedA);
            task.removeFromMap(task.getHealthyUpstream(), SELECTOR_ID, cachedA);
            task.putToMap(task.getUnhealthyUpstream(), SELECTOR_ID, cachedA);
            Assertions.assertTrue(Objects.isNull(upstreamCacheManager.findUpstreamListBySelectorId(SELECTOR_ID))
                    || upstreamCacheManager.findUpstreamListBySelectorId(SELECTOR_ID).isEmpty());
            Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

            harness.repository.saveOrUpdateSelectorData(selectorData, List.of(first));

            Mockito.verify(harness.discoverySubscriber, Mockito.never()).onSubscribe(Mockito.any());
            Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());
        } finally {
            task.getUnhealthyUpstream().remove(SELECTOR_ID);
        }
    }

    @Test
    public void testSnapshotWeightChangePublishesUpstreamsOnlyAndSortChangePublishesSelectorOnly() {
        TestHarness harness = newHarness();
        PublishedUpstream weight100 = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, DEFAULT_WEIGHT);
        PublishedUpstream weight50 = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, REDUCED_WEIGHT);

        harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", 1), List.of(weight100));
        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

        harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", 1), List.of(weight50));
        ArgumentCaptor<DiscoverySyncData> syncCaptor = ArgumentCaptor.forClass(DiscoverySyncData.class);
        Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(syncCaptor.capture());
        Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());
        Assertions.assertEquals(REDUCED_WEIGHT, syncCaptor.getValue().getUpstreamDataList().get(0).getWeight());
        Assertions.assertEquals(REDUCED_WEIGHT, findCachedUpstream(SELECTOR_ID, UPSTREAM_A).getWeight());

        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);
        harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", 2), List.of(weight50));
        Mockito.verify(harness.discoverySubscriber, Mockito.never()).onSubscribe(Mockito.any());
        ArgumentCaptor<SelectorData> selectorCaptor = ArgumentCaptor.forClass(SelectorData.class);
        Mockito.verify(harness.pluginSubscriber, Mockito.times(1)).onSelectorSubscribe(selectorCaptor.capture());
        Assertions.assertEquals(2, selectorCaptor.getValue().getSort());
    }

    @Test
    public void testDeleteAndPublicDiscoveryWriteInvalidateSnapshot() {
        TestHarness harness = newHarness();
        PublishedUpstream first = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, DEFAULT_WEIGHT);
        SelectorData selectorData = selector(SELECTOR_ID, "[]", 1);

        harness.repository.saveOrUpdateSelectorData(selectorData, List.of(first));
        harness.repository.deleteSelectorData(PluginEnum.DIVIDE.getName(), SELECTOR_ID);
        // Reinsert only the selector to isolate delete snapshot invalidation from Rule 5.
        BaseDataCache.getInstance().cacheSelectData(selectorData);
        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

        harness.repository.saveOrUpdateSelectorData(selectorData, List.of(first));
        Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());

        DiscoverySyncData externalEmpty = new DiscoverySyncData();
        externalEmpty.setSelectorId(SELECTOR_ID);
        externalEmpty.setSelectorName("demo-route");
        externalEmpty.setPluginName(PluginEnum.DIVIDE.getName());
        externalEmpty.setUpstreamDataList(Collections.emptyList());
        harness.repository.saveOrUpdateDiscoveryUpstreamData(externalEmpty);
        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

        harness.repository.saveOrUpdateSelectorData(selectorData, List.of(first));
        Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());
    }

    @Test
    public void testMissingSelectorInCacheRepublishesBothUpstreamsAndSelector() {
        TestHarness harness = newHarness();
        PublishedUpstream first = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, DEFAULT_WEIGHT);
        SelectorData selectorData = selector(SELECTOR_ID, "[]", 1);

        harness.repository.saveOrUpdateSelectorData(selectorData, List.of(first));
        BaseDataCache.getInstance().removeSelectDataByPluginName(PluginEnum.DIVIDE.getName());
        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

        harness.repository.saveOrUpdateSelectorData(selectorData, List.of(first));
        Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.times(1)).onSelectorSubscribe(Mockito.any());
    }

    @Test
    public void testFailedDiscoveryWriteInvalidatesSnapshotForRetry() {
        TestHarness harness = newHarness();
        PublishedUpstream first = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, DEFAULT_WEIGHT);
        PublishedUpstream second = PublishedUpstream.of(UPSTREAM_B, HTTP_PROTOCOL, DEFAULT_WEIGHT);
        SelectorData selectorData = selector(SELECTOR_ID, "[]", 1);

        harness.repository.saveOrUpdateSelectorData(selectorData, List.of(first));
        Mockito.doAnswer(invocation -> {
            upstreamCacheManager.submit(SELECTOR_ID, List.of(upstream(UPSTREAM_B)));
            throw new IllegalStateException("discovery write failed");
        }).when(harness.discoverySubscriber).onSubscribe(Mockito.any());

        Assertions.assertThrows(IllegalStateException.class,
                () -> harness.repository.saveOrUpdateSelectorData(selectorData, List.of(second)));

        Mockito.doCallRealMethod().when(harness.discoverySubscriber).onSubscribe(Mockito.any());
        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

        harness.repository.saveOrUpdateSelectorData(selectorData, List.of(first));
        Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());
        Assertions.assertEquals(1, upstreamCacheManager.findUpstreamListBySelectorId(SELECTOR_ID).size());
        Assertions.assertEquals(UPSTREAM_A, upstreamCacheManager.findUpstreamListBySelectorId(SELECTOR_ID).get(0).getUrl());
    }

    @Test
    public void testLegacySaveOrUpdateSelectorDataProtectsManagedSelector() {
        TestHarness harness = newHarness();
        PublishedUpstream first = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, DEFAULT_WEIGHT);

        harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", 1), List.of(first));
        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

        harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, handleOf(UPSTREAM_B), 2));
        Mockito.verify(harness.discoverySubscriber, Mockito.never()).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.times(1)).onSelectorSubscribe(Mockito.any());
        SelectorData afterNonEmptyLegacy = harness.repository.findSelectorData(PluginEnum.DIVIDE.getName(), SELECTOR_ID);
        Assertions.assertEquals(2, afterNonEmptyLegacy.getSort());
        Assertions.assertEquals("[]", afterNonEmptyLegacy.getHandle());
        Assertions.assertEquals(1, upstreamCacheManager.findUpstreamListBySelectorId(SELECTOR_ID).size());
        Assertions.assertEquals(UPSTREAM_A, upstreamCacheManager.findUpstreamListBySelectorId(SELECTOR_ID).get(0).getUrl());

        // Also protects a selector whose snapshot is explicitly empty.
        harness.repository.saveSelectorWithoutUpstreams(selector(SELECTOR_ID, "[]", 2));
        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

        harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", 3));
        Mockito.verify(harness.discoverySubscriber, Mockito.never()).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.times(1)).onSelectorSubscribe(Mockito.any());
        SelectorData afterEmptyLegacy = harness.repository.findSelectorData(PluginEnum.DIVIDE.getName(), SELECTOR_ID);
        Assertions.assertEquals(3, afterEmptyLegacy.getSort());
        Assertions.assertEquals("[]", afterEmptyLegacy.getHandle());
    }

    @Test
    public void testManagedSelectorRemainsProtectedAfterSnapshotInvalidation() {
        TestHarness harness = newHarness();
        PublishedUpstream first = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, DEFAULT_WEIGHT);
        PublishedUpstream second = PublishedUpstream.of(UPSTREAM_B, HTTP_PROTOCOL, DEFAULT_WEIGHT);

        harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", 1), List.of(first));

        // 1. Failed discovery write invalidates snapshot but keeps managed ownership.
        Mockito.doThrow(new IllegalStateException("discovery write failed"))
                .when(harness.discoverySubscriber).onSubscribe(Mockito.any());
        Assertions.assertThrows(IllegalStateException.class,
                () -> harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", 1), List.of(second)));
        Mockito.doCallRealMethod().when(harness.discoverySubscriber).onSubscribe(Mockito.any());
        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

        harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", 2));
        Mockito.verify(harness.discoverySubscriber, Mockito.never()).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.times(1)).onSelectorSubscribe(Mockito.any());
        SelectorData afterFailedWriteLegacy = harness.repository.findSelectorData(PluginEnum.DIVIDE.getName(), SELECTOR_ID);
        Assertions.assertEquals(2, afterFailedWriteLegacy.getSort());
        Assertions.assertEquals("[]", afterFailedWriteLegacy.getHandle());
        Assertions.assertEquals(UPSTREAM_A, findCachedUpstream(SELECTOR_ID, UPSTREAM_A).getUrl());

        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);
        harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", 2), List.of(first));
        Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());

        // 2. Public discovery write invalidates snapshot but keeps managed ownership.
        DiscoverySyncData externalSync = new DiscoverySyncData();
        externalSync.setSelectorId(SELECTOR_ID);
        externalSync.setSelectorName("demo-route");
        externalSync.setPluginName(PluginEnum.DIVIDE.getName());
        externalSync.setUpstreamDataList(Collections.emptyList());
        harness.repository.saveOrUpdateDiscoveryUpstreamData(externalSync);
        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

        harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", SORT_THREE));
        Mockito.verify(harness.discoverySubscriber, Mockito.never()).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.times(1)).onSelectorSubscribe(Mockito.any());
        SelectorData afterExternalWriteLegacy = harness.repository.findSelectorData(PluginEnum.DIVIDE.getName(), SELECTOR_ID);
        Assertions.assertEquals(SORT_THREE, afterExternalWriteLegacy.getSort());
        Assertions.assertEquals("[]", afterExternalWriteLegacy.getHandle());

        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);
        harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", SORT_THREE), List.of(first));
        Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());

        // 3. Evicting the selector outside the repository and recreating it via legacy save invalidates the snapshot.
        BaseDataCache.getInstance().removeSelectDataByPluginName(PluginEnum.DIVIDE.getName());
        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

        harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", SORT_THREE));
        Mockito.verify(harness.discoverySubscriber, Mockito.never()).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.times(1)).onSelectorSubscribe(Mockito.any());

        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);
        harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", SORT_THREE), List.of(first));
        Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());

        // 4. Deleting the selector releases both snapshot and managed ownership.
        harness.repository.deleteSelectorData(PluginEnum.DIVIDE.getName(), SELECTOR_ID);
        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

        String legacyHandle = handleOf(UPSTREAM_B);
        harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, legacyHandle, SORT_FOUR));
        Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.times(1)).onSelectorSubscribe(Mockito.any());
        SelectorData afterDeleteLegacy = harness.repository.findSelectorData(PluginEnum.DIVIDE.getName(), SELECTOR_ID);
        Assertions.assertEquals(SORT_FOUR, afterDeleteLegacy.getSort());
        Assertions.assertEquals(legacyHandle, afterDeleteLegacy.getHandle());
        Assertions.assertEquals(UPSTREAM_B, findCachedUpstream(SELECTOR_ID, UPSTREAM_B).getUrl());
    }

    @Test
    public void testInitialFailedPublishDoesNotLeakManagedOwnership() {
        TestHarness harness = newHarness();
        PublishedUpstream first = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, DEFAULT_WEIGHT);

        Mockito.doThrow(new IllegalStateException("initial discovery write failed"))
                .when(harness.discoverySubscriber).onSubscribe(Mockito.any());
        Assertions.assertThrows(IllegalStateException.class,
                () -> harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, "[]", 1), List.of(first)));

        Mockito.doCallRealMethod().when(harness.discoverySubscriber).onSubscribe(Mockito.any());
        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

        String legacyHandle = handleOf(UPSTREAM_B);
        harness.repository.saveOrUpdateSelectorData(selector(SELECTOR_ID, legacyHandle, 1));
        Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.times(1)).onSelectorSubscribe(Mockito.any());
        SelectorData cached = harness.repository.findSelectorData(PluginEnum.DIVIDE.getName(), SELECTOR_ID);
        Assertions.assertEquals(legacyHandle, cached.getHandle());
        Assertions.assertEquals(UPSTREAM_B, findCachedUpstream(SELECTOR_ID, UPSTREAM_B).getUrl());
    }

    @Test
    public void testDefaultBackendSelectorIdHandoffRepublishesIdenticalUpstreams() {
        TestHarness harness = newHarness();
        PublishedUpstream first = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, DEFAULT_WEIGHT);
        SelectorData ingressX = selector(DEFAULT_BACKEND_SELECTOR_ID, "[]", 1);
        final SelectorData ingressY = selector(DEFAULT_BACKEND_SELECTOR_ID, "[]", 1);

        harness.repository.saveOrUpdateSelectorData(ingressX, List.of(first));
        harness.repository.deleteSelectorData(PluginEnum.DIVIDE.getName(), DEFAULT_BACKEND_SELECTOR_ID);
        Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);

        harness.repository.saveOrUpdateSelectorData(ingressY, List.of(first));
        Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(Mockito.any());
        Mockito.verify(harness.pluginSubscriber, Mockito.times(1)).onSelectorSubscribe(Mockito.any());
        Assertions.assertEquals(1, upstreamCacheManager.findUpstreamListBySelectorId(DEFAULT_BACKEND_SELECTOR_ID).size());
        Assertions.assertEquals(UPSTREAM_A,
                upstreamCacheManager.findUpstreamListBySelectorId(DEFAULT_BACKEND_SELECTOR_ID).get(0).getUrl());
    }

    @Test
    public void testConcurrentSnapshotPublishAndDeleteStayConsistent() throws Exception {
        ExecutorService executor = Executors.newFixedThreadPool(2);
        PublishedUpstream first = PublishedUpstream.of(UPSTREAM_A, HTTP_PROTOCOL, DEFAULT_WEIGHT);
        SelectorData selectorData = selector(SELECTOR_ID, "[]", 1);
        try {
            for (int round = 0; round < CONCURRENCY_ROUNDS; round++) {
                TestHarness harness = newHarness();
                CountDownLatch start = new CountDownLatch(1);
                Future<?> publishTask = executor.submit(() -> {
                    awaitQuietly(start);
                    harness.repository.saveOrUpdateSelectorData(selectorData, List.of(first));
                });
                Future<?> deleteTask = executor.submit(() -> {
                    awaitQuietly(start);
                    harness.repository.deleteSelectorData(PluginEnum.DIVIDE.getName(), SELECTOR_ID);
                });
                start.countDown();
                publishTask.get(TIMEOUT_SECONDS, TimeUnit.SECONDS);
                deleteTask.get(TIMEOUT_SECONDS, TimeUnit.SECONDS);

                SelectorData cachedSelector = harness.repository.findSelectorData(PluginEnum.DIVIDE.getName(), SELECTOR_ID);
                List<Upstream> cachedUpstreams = upstreamCacheManager.findUpstreamListBySelectorId(SELECTOR_ID);
                Mockito.clearInvocations(harness.pluginSubscriber, harness.discoverySubscriber);
                harness.repository.saveOrUpdateSelectorData(selectorData, List.of(first));
                if (Objects.nonNull(cachedSelector)) {
                    Assertions.assertEquals("[]", cachedSelector.getHandle());
                    Assertions.assertNotNull(cachedUpstreams);
                    Assertions.assertEquals(1, cachedUpstreams.size());
                    Mockito.verify(harness.discoverySubscriber, Mockito.never()).onSubscribe(Mockito.any());
                    Mockito.verify(harness.pluginSubscriber, Mockito.never()).onSelectorSubscribe(Mockito.any());
                } else {
                    Assertions.assertTrue(Objects.isNull(cachedUpstreams) || cachedUpstreams.isEmpty());
                    Mockito.verify(harness.discoverySubscriber, Mockito.times(1)).onSubscribe(Mockito.any());
                    Mockito.verify(harness.pluginSubscriber, Mockito.times(1)).onSelectorSubscribe(Mockito.any());
                }
                harness.repository.deleteSelectorData(PluginEnum.DIVIDE.getName(), SELECTOR_ID);
            }
        } finally {
            executor.shutdownNow();
        }
    }

    private TestHarness newHarness() {
        CommonPluginDataSubscriber pluginSubscriber = Mockito.spy(new CommonPluginDataSubscriber(
                List.of(new DividePluginDataHandler()),
                Mockito.mock(ApplicationEventPublisher.class),
                new ShenyuConfig.SelectorMatchCache(), new ShenyuConfig.RuleMatchCache()));
        CommonDiscoveryUpstreamDataSubscriber discoverySubscriber = Mockito.spy(
                new CommonDiscoveryUpstreamDataSubscriber(List.of(new DivideUpstreamDataHandler())));
        ShenyuCacheRepository repository = new ShenyuCacheRepository(pluginSubscriber, discoverySubscriber,
                Mockito.mock(MetaDataSubscriber.class), Mockito.mock(MetaDataCacheSubscriber.class));
        return new TestHarness(repository, pluginSubscriber, discoverySubscriber);
    }

    private UpstreamCheckTask upstreamCheckTask() throws Exception {
        Field taskField = UpstreamCacheManager.class.getDeclaredField("task");
        taskField.setAccessible(true);
        return (UpstreamCheckTask) taskField.get(upstreamCacheManager);
    }

    private Upstream findCachedUpstream(final String selectorId, final String url) {
        List<Upstream> upstreams = upstreamCacheManager.findUpstreamListBySelectorId(selectorId);
        if (Objects.isNull(upstreams)) {
            return null;
        }
        return upstreams.stream().filter(u -> url.equals(u.getUrl())).findFirst().orElse(null);
    }

    private Upstream findCachedUpstream(final String selectorId, final String protocol, final String url) {
        List<Upstream> upstreams = upstreamCacheManager.findUpstreamListBySelectorId(selectorId);
        return upstreams.stream()
                .filter(upstream -> protocol.equals(upstream.getProtocol()) && url.equals(upstream.getUrl()))
                .findFirst()
                .orElseThrow(() -> new AssertionError("Missing cached upstream: " + protocol + url));
    }

    private DiscoveryUpstreamData findPublishedUpstream(final List<DiscoveryUpstreamData> upstreams, final String url) {
        return findPublishedUpstream(upstreams, HTTP_PROTOCOL, url);
    }

    private DiscoveryUpstreamData findPublishedUpstream(final List<DiscoveryUpstreamData> upstreams,
                                                        final String protocol, final String url) {
        return upstreams.stream()
                .filter(upstream -> protocol.equals(upstream.getProtocol()) && url.equals(upstream.getUrl()))
                .findFirst()
                .orElseThrow(() -> new AssertionError("Missing published upstream: " + protocol + url));
    }

    private String openBreaker(final String selectorId, final Upstream upstream) {
        String breakerKey = UpstreamCircuitBreaker.buildKey(selectorId, upstream);
        for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD; i++) {
            UpstreamCircuitBreaker.getInstance().recordFailure(breakerKey);
        }
        Assertions.assertTrue(UpstreamCircuitBreaker.getInstance().isBlocking(breakerKey));
        return breakerKey;
    }

    private static void awaitQuietly(final CountDownLatch latch) {
        try {
            Assertions.assertTrue(latch.await(TIMEOUT_SECONDS, TimeUnit.SECONDS));
        } catch (InterruptedException ex) {
            Thread.currentThread().interrupt();
            throw new IllegalStateException("Interrupted waiting for race start", ex);
        }
    }

    private ShenyuCacheRepository repositoryOn(final CommonDiscoveryUpstreamDataSubscriber discoverySubscriber) {
        return new ShenyuCacheRepository(Mockito.mock(CommonPluginDataSubscriber.class), discoverySubscriber,
                Mockito.mock(MetaDataSubscriber.class), Mockito.mock(MetaDataCacheSubscriber.class));
    }

    private DiscoveryUpstreamData reportedUpstream(final CommonDiscoveryUpstreamDataSubscriber discoverySubscriber) {
        ArgumentCaptor<DiscoverySyncData> captor = ArgumentCaptor.forClass(DiscoverySyncData.class);
        Mockito.verify(discoverySubscriber).onSubscribe(captor.capture());
        return captor.getValue().getUpstreamDataList().get(0);
    }

    private static boolean between(final long value, final long before, final long after) {
        return before <= value && value <= after;
    }

    private record TestHarness(ShenyuCacheRepository repository,
                               CommonPluginDataSubscriber pluginSubscriber,
                               CommonDiscoveryUpstreamDataSubscriber discoverySubscriber) {
    }
}

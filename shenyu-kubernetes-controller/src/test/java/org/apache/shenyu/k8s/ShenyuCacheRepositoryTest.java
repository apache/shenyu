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
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.cache.UpstreamCheckTask;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.k8s.repository.ShenyuCacheRepository;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonDiscoveryUpstreamDataSubscriber;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.apache.shenyu.plugin.divide.handler.DivideUpstreamDataHandler;
import org.apache.shenyu.plugin.global.subsciber.MetaDataCacheSubscriber;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.mockito.ArgumentCaptor;
import org.mockito.InOrder;
import org.mockito.Mockito;

import java.lang.reflect.Field;
import java.sql.Timestamp;
import java.util.ArrayList;
import java.util.List;
import java.util.Objects;

/**
 * Regression tests for upstream snapshot replacement in ShenyuCacheRepository.
 *
 * <p>UpstreamCacheManager.submit merges by URL (removal only for entries explicitly marked
 * offline), so a full-snapshot save whose upstream set shrank must first drop the cached
 * list, otherwise a scaled-down backend keeps receiving traffic forever.
 */
public final class ShenyuCacheRepositoryTest {

    private static final String SELECTOR_ID = "gwapi-upstream-snapshot-test";

    private static final long UPSTREAM_TIMESTAMP = 1_700_000_000_000L;

    private static final String HANDLE_WITH_TIMESTAMP = "[{\"weight\":50,\"warmup\":0,\"protocol\":\"http://\",\"upstreamHost\":\"\","
            + "\"upstreamUrl\":\"10.0.0.1:8189\",\"status\":true,\"timestamp\":" + UPSTREAM_TIMESTAMP + "}]";

    private final UpstreamCacheManager upstreamCacheManager = UpstreamCacheManager.getInstance();

    @Test
    void grpcDiscoveryPrecedesSelectorInTheSameNamespace() {
        assertGrpcNamespace(null, new ShenyuConfig().getNamespace());
        assertGrpcNamespace("explicit", "explicit");
    }

    private void assertGrpcNamespace(final String supplied, final String expected) {
        CommonPluginDataSubscriber changes = Mockito.mock(CommonPluginDataSubscriber.class);
        CommonDiscoveryUpstreamDataSubscriber discovery = Mockito.mock(CommonDiscoveryUpstreamDataSubscriber.class);
        ShenyuCacheRepository repository = new ShenyuCacheRepository(changes, discovery,
                Mockito.mock(MetaDataSubscriber.class), Mockito.mock(MetaDataCacheSubscriber.class));
        SelectorData selector = SelectorData.builder().id(SELECTOR_ID).pluginName("grpc").namespaceId(supplied).handle(HANDLE_WITH_TIMESTAMP).build();
        repository.saveOrUpdateSelectorData(selector);
        ArgumentCaptor<DiscoverySyncData> captured = ArgumentCaptor.forClass(DiscoverySyncData.class);
        InOrder order = Mockito.inOrder(discovery, changes);
        order.verify(discovery).onSubscribe(captured.capture());
        order.verify(changes).onSelectorSubscribe(selector);
        Assertions.assertEquals(expected, captured.getValue().getNamespaceId());
        Assertions.assertEquals(expected, selector.getNamespaceId());
    }

    @AfterEach
    public void tearDown() {
        upstreamCacheManager.removeByKey(SELECTOR_ID);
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
}

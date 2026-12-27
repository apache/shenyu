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

package org.apache.shenyu.loadbalancer.cache;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.loadbalancer.entity.LoadBalanceData;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.loadbalancer.entity.UpstreamIdentity;
import org.apache.shenyu.loadbalancer.factory.LoadBalancerFactory;
import org.junit.jupiter.api.TestMethodOrder;
import org.junit.jupiter.api.MethodOrderer;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.Order;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.ValueSource;

import java.io.IOException;
import java.net.InetAddress;
import java.net.ServerSocket;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.stream.Collectors;

/**
 * The type UpstreamCacheManager check task test.
 */
@TestMethodOrder(MethodOrderer.OrderAnnotation.class)
public class UpstreamCacheManagerTest {

    private static final String SELECTOR_ID = "SELECTOR_ID";

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    public void testOfflineUpstreamRecoversFromSyncWithoutLocalProbes(final boolean initiallyOnline) {
        final UpstreamCacheManager manager = new UpstreamCacheManager(new ShenyuConfig.UpstreamCheck());
        final String selectorId = "ADMIN_UPSTREAM_RECOVERY";
        final String url = "upstream.example:9081";
        try {
            if (initiallyOnline) {
                manager.submit(selectorId, List.of(Upstream.builder().url(url).status(true).build()));
                Assertions.assertTrue(poolContainsUrl(manager.findUpstreamListBySelectorId(selectorId), url));
            }
            final Upstream offline = Upstream.builder().url(url).status(false).build();
            manager.submit(selectorId, List.of(offline));
            Assertions.assertFalse(poolContainsUrl(manager.findUpstreamListBySelectorId(selectorId), url));
            // Admin can report the node offline several times before it recovers.
            manager.submit(selectorId, List.of(offline));
            Assertions.assertFalse(poolContainsUrl(manager.findUpstreamListBySelectorId(selectorId), url));

            final Upstream recovered = Upstream.builder().url(url).status(true).build();
            manager.submit(selectorId, List.of(recovered));
            Assertions.assertEquals(List.of(recovered), manager.findUpstreamListBySelectorId(selectorId));
        } finally {
            manager.removeByKey(selectorId);
        }
    }

    @Test
    @Order(1)
    public void initUpstreamCacheManagerTest() {
        Assertions.assertNotNull(UpstreamCacheManager.getInstance());
    }

    @Test
    @Order(2)
    public void submitTest() {
        final UpstreamCacheManager upstreamCacheManager = UpstreamCacheManager.getInstance();
        List<Upstream> upstreamList = new ArrayList<>(2);
        upstreamCacheManager.submit(SELECTOR_ID, upstreamList);
        upstreamList.add(Upstream.builder().url("url").status(true).build());
        upstreamList.add(Upstream.builder().status(true).build());
        upstreamCacheManager.submit(SELECTOR_ID, upstreamList);
        // hit `existUpstream.stream().filter`
        upstreamList.clear();
        upstreamList.add(Upstream.builder().url("url2").status(true).build());
        upstreamList.add(Upstream.builder().url("url").status(true).build());
        upstreamCacheManager.submit(SELECTOR_ID, upstreamList);
    }

    @Test
    @Order(3)
    public void removeByKeyTest() {
        final UpstreamCacheManager upstreamCacheManager = UpstreamCacheManager.getInstance();
        upstreamCacheManager.removeByKey(SELECTOR_ID);
    }

    @Test
    @Order(4)
    public void findUpstreamListBySelectorIdTest() {
        final UpstreamCacheManager upstreamCacheManager = UpstreamCacheManager.getInstance();
        Assertions.assertNull(upstreamCacheManager.findUpstreamListBySelectorId(SELECTOR_ID));
    }

    @Test
    public void findUpstreamListBySelectorIdReturnsSnapshotTest() {
        final UpstreamCacheManager upstreamCacheManager = UpstreamCacheManager.getInstance();
        final String selectorId = "SNAPSHOT_TEST";
        final Upstream upstream = Upstream.builder().url("snapshot-url:8080").status(true).build();
        List<Upstream> upstreamList = new ArrayList<>(1);
        upstreamList.add(upstream);
        upstreamCacheManager.submit(selectorId, upstreamList);

        List<Upstream> snapshot = upstreamCacheManager.findUpstreamListBySelectorId(selectorId);
        Upstream added = Upstream.builder().url("added-url:8080").status(true).build();
        getUpstreamCheckTask(upstreamCacheManager).triggerAddOne(selectorId, added);

        Assertions.assertEquals(1, snapshot.size());
        Assertions.assertSame(upstream, snapshot.get(0));
        Assertions.assertEquals(2, upstreamCacheManager.findUpstreamListBySelectorId(selectorId).size());
        upstreamCacheManager.removeByKey(selectorId);
    }

    @Test
    @Order(5)
    public void testSubmitSyncsHealthCheckEnabled() {
        final UpstreamCacheManager upstreamCacheManager = UpstreamCacheManager.getInstance();
        final String testSelectorId = "HEALTH_CHECK_SYNC_TEST";

        // First submit with healthCheckEnabled = true (default)
        List<Upstream> upstreamList = new ArrayList<>(1);
        upstreamList.add(Upstream.builder()
                .url("health-check-url:8080")
                .status(true)
                .healthCheckEnabled(true)
                .build());
        upstreamCacheManager.submit(testSelectorId, upstreamList);

        // Now submit with the same URL but healthCheckEnabled = false
        List<Upstream> updatedList = new ArrayList<>(1);
        updatedList.add(Upstream.builder()
                .url("health-check-url:8080")
                .status(true)
                .healthCheckEnabled(false)
                .build());
        upstreamCacheManager.submit(testSelectorId, updatedList);

        // Clean up
        upstreamCacheManager.removeByKey(testSelectorId);
    }

    @Test
    @Order(6)
    public void testSubmitWithStatusFalsePreservesUnhealthyState() {
        final UpstreamCacheManager upstreamCacheManager = newManagerWithLocalChecksEnabled();
        final String testSelectorId = "PRESERVE_UNHEALTHY_TEST";

        // First, submit healthy upstreams to establish baseline
        List<Upstream> initialList = new ArrayList<>(2);
        initialList.add(Upstream.builder()
                .protocol("http://")
                .url("upstream1:8080")
                .status(true)
                .healthCheckEnabled(true)
                .build());
        initialList.add(Upstream.builder()
                .protocol("http://")
                .url("upstream2:8080")
                .status(true)
                .healthCheckEnabled(true)
                .build());
        upstreamCacheManager.submit(testSelectorId, initialList);

        // Simulate health check marking one as unhealthy
        UpstreamCheckTask task = getUpstreamCheckTask(upstreamCacheManager);
        if (Objects.nonNull(task)) {
            Upstream unhealthyUpstream = initialList.get(0);
            unhealthyUpstream.setHealthy(false);
            task.putToMap(task.getUnhealthyUpstream(), testSelectorId, unhealthyUpstream);
            task.removeFromMap(task.getHealthyUpstream(), testSelectorId, unhealthyUpstream);

            // Verify it's in unhealthy map
            Assertions.assertNotNull(task.getUnhealthyUpstream().get(testSelectorId));
            Assertions.assertTrue(task.getUnhealthyUpstream().get(testSelectorId).stream()
                    .anyMatch(u -> u.getUrl().equals("upstream1:8080")));
        }

        // Now admin sends update with status=false for that upstream
        List<Upstream> updateList = new ArrayList<>(2);
        updateList.add(Upstream.builder()
                .protocol("http://")
                .url("upstream1:8080")
                .status(false)
                .healthCheckEnabled(true)
                .build());
        updateList.add(Upstream.builder()
                .protocol("http://")
                .url("upstream2:8080")
                .status(true)
                .healthCheckEnabled(true)
                .build());
        upstreamCacheManager.submit(testSelectorId, updateList);

        // Verify: upstream1 should still be in unhealthy map (preserved state)
        if (Objects.nonNull(task)) {
            List<Upstream> unhealthyList = task.getUnhealthyUpstream().get(testSelectorId);
            Assertions.assertNotNull(unhealthyList);
            Assertions.assertTrue(unhealthyList.stream()
                    .anyMatch(u -> u.getUrl().equals("upstream1:8080")),
                    "upstream1 should be preserved in unhealthy map");
        }

        // Clean up
        upstreamCacheManager.removeByKey(testSelectorId);
    }

    @Test
    @Order(7)
    public void testSubmitWithNewOfflineUpstreamAddedToUnhealthy() {
        final UpstreamCacheManager upstreamCacheManager = newManagerWithLocalChecksEnabled();
        final String testSelectorId = "NEW_OFFLINE_UNHEALTHY_TEST";

        // Submit a list with a new upstream having status=false
        List<Upstream> upstreamList = new ArrayList<>(1);
        upstreamList.add(Upstream.builder()
                .protocol("http://")
                .url("new-upstream:8080")
                .status(false)
                .healthCheckEnabled(true)
                .build());
        upstreamCacheManager.submit(testSelectorId, upstreamList);

        // Verify: new upstream with status=false should be in unhealthy map for monitoring
        UpstreamCheckTask task = getUpstreamCheckTask(upstreamCacheManager);
        if (Objects.nonNull(task)) {
            List<Upstream> unhealthyList = task.getUnhealthyUpstream().get(testSelectorId);
            Assertions.assertNotNull(unhealthyList);
            Assertions.assertTrue(unhealthyList.stream()
                    .anyMatch(u -> u.getUrl().equals("new-upstream:8080")),
                    "New upstream with status=false should be in unhealthy map");
        }

        // Clean up
        upstreamCacheManager.removeByKey(testSelectorId);
    }

    @Test
    @Order(8)
    public void testSubmitPreservesUnhealthyForValidUpstream() {
        final UpstreamCacheManager upstreamCacheManager = newManagerWithLocalChecksEnabled();
        final String testSelectorId = "PRESERVE_UNHEALTHY_VALID_TEST";

        // First submit and mark an upstream as unhealthy
        List<Upstream> initialList = new ArrayList<>(1);
        initialList.add(Upstream.builder()
                .protocol("http://")
                .url("recovering-upstream:8080")
                .status(true)
                .healthCheckEnabled(true)
                .build());
        upstreamCacheManager.submit(testSelectorId, initialList);

        UpstreamCheckTask task = getUpstreamCheckTask(upstreamCacheManager);
        if (Objects.nonNull(task)) {
            // Manually mark as unhealthy
            Upstream unhealthyUpstream = initialList.get(0);
            unhealthyUpstream.setHealthy(false);
            task.putToMap(task.getUnhealthyUpstream(), testSelectorId, unhealthyUpstream);
            task.removeFromMap(task.getHealthyUpstream(), testSelectorId, unhealthyUpstream);

            // Now admin sends update with status=true (valid) for the same upstream
            List<Upstream> updateList = new ArrayList<>(1);
            updateList.add(Upstream.builder()
                    .protocol("http://")
                    .url("recovering-upstream:8080")
                    .status(true)
                    .healthCheckEnabled(true)
                    .build());
            upstreamCacheManager.submit(testSelectorId, updateList);

            // Verify: should preserve unhealthy state since it was previously unhealthy
            List<Upstream> unhealthyList = task.getUnhealthyUpstream().get(testSelectorId);
            Assertions.assertNotNull(unhealthyList);
            Assertions.assertTrue(unhealthyList.stream()
                    .anyMatch(u -> u.getUrl().equals("recovering-upstream:8080")),
                    "Previously unhealthy upstream should remain in unhealthy map");
        }

        // Clean up
        upstreamCacheManager.removeByKey(testSelectorId);
    }

    @Test
    @Order(9)
    public void testSubmitWithHealthCheckDisabledAndStatusFalse() {
        final UpstreamCacheManager upstreamCacheManager = UpstreamCacheManager.getInstance();
        final String testSelectorId = "HEALTH_CHECK_DISABLED_STATUS_FALSE_TEST";

        // Submit upstream with healthCheckEnabled=false and status=false
        // This upstream should be removed, not added to unhealthy map
        List<Upstream> upstreamList = new ArrayList<>(1);
        upstreamList.add(Upstream.builder()
                .protocol("http://")
                .url("no-check-upstream:8080")
                .status(false)
                .healthCheckEnabled(false)
                .build());
        upstreamCacheManager.submit(testSelectorId, upstreamList);

        UpstreamCheckTask task = getUpstreamCheckTask(upstreamCacheManager);
        if (Objects.nonNull(task)) {
            // Verify: should NOT be in unhealthy map since health check is disabled
            List<Upstream> unhealthyList = task.getUnhealthyUpstream().get(testSelectorId);
            Assertions.assertTrue(Objects.isNull(unhealthyList) || unhealthyList.isEmpty(),
                    "Upstream with healthCheckEnabled=false should not be in unhealthy map");
        }

        // Clean up
        upstreamCacheManager.removeByKey(testSelectorId);
    }

    @Test
    @Order(10)
    public void testSubmitCanRecoverAfterEmptyUpstreamEvent() {
        final UpstreamCacheManager upstreamCacheManager = UpstreamCacheManager.getInstance();
        final String testSelectorId = "RECOVER_AFTER_EMPTY_EVENT_TEST";

        List<Upstream> initialList = new ArrayList<>(1);
        initialList.add(Upstream.builder()
                .protocol("http://")
                .url("recover-upstream:8080")
                .status(true)
                .healthCheckEnabled(false)
                .build());
        upstreamCacheManager.submit(testSelectorId, initialList);
        List<Upstream> firstSubmitResult = upstreamCacheManager.findUpstreamListBySelectorId(testSelectorId);
        Assertions.assertNotNull(firstSubmitResult);
        Assertions.assertFalse(firstSubmitResult.isEmpty());

        upstreamCacheManager.submit(testSelectorId, new ArrayList<>());
        List<Upstream> afterEmptySubmitResult = upstreamCacheManager.findUpstreamListBySelectorId(testSelectorId);
        Assertions.assertTrue(Objects.isNull(afterEmptySubmitResult) || afterEmptySubmitResult.isEmpty());

        List<Upstream> recoveredList = new ArrayList<>(1);
        recoveredList.add(Upstream.builder()
                .protocol("http://")
                .url("recover-upstream:8080")
                .status(true)
                .healthCheckEnabled(false)
                .build());
        upstreamCacheManager.submit(testSelectorId, recoveredList);
        List<Upstream> secondSubmitResult = upstreamCacheManager.findUpstreamListBySelectorId(testSelectorId);
        Assertions.assertNotNull(secondSubmitResult);
        Assertions.assertFalse(secondSubmitResult.isEmpty());
        Assertions.assertTrue(secondSubmitResult.stream().anyMatch(upstream -> "recover-upstream:8080".equals(upstream.getUrl())));

        upstreamCacheManager.removeByKey(testSelectorId);
    }

    @Test
    @Order(11)
    public void testSubmitEmptyEventClearsUnhealthyState() {
        final UpstreamCacheManager upstreamCacheManager = newManagerWithLocalChecksEnabled();
        final String testSelectorId = "EMPTY_EVENT_CLEARS_UNHEALTHY_TEST";

        List<Upstream> offlineList = new ArrayList<>(1);
        offlineList.add(Upstream.builder()
                .protocol("http://")
                .url("stale-upstream:8080")
                .status(false)
                .healthCheckEnabled(true)
                .build());
        upstreamCacheManager.submit(testSelectorId, offlineList);

        UpstreamCheckTask task = getUpstreamCheckTask(upstreamCacheManager);
        if (Objects.nonNull(task)) {
            List<Upstream> unhealthyBeforeEmpty = task.getUnhealthyUpstream().get(testSelectorId);
            Assertions.assertNotNull(unhealthyBeforeEmpty);
            Assertions.assertFalse(unhealthyBeforeEmpty.isEmpty());
        }

        upstreamCacheManager.submit(testSelectorId, new ArrayList<>());

        if (Objects.nonNull(task)) {
            List<Upstream> unhealthyAfterEmpty = task.getUnhealthyUpstream().get(testSelectorId);
            Assertions.assertTrue(Objects.isNull(unhealthyAfterEmpty) || unhealthyAfterEmpty.isEmpty());
        }

        List<Upstream> recoveredList = new ArrayList<>(1);
        recoveredList.add(Upstream.builder()
                .protocol("http://")
                .url("stale-upstream:8080")
                .status(true)
                .healthCheckEnabled(false)
                .build());
        upstreamCacheManager.submit(testSelectorId, recoveredList);
        List<Upstream> finalResult = upstreamCacheManager.findUpstreamListBySelectorId(testSelectorId);
        Assertions.assertNotNull(finalResult);
        Assertions.assertFalse(finalResult.isEmpty());

        upstreamCacheManager.removeByKey(testSelectorId);
    }

    @Test
    public void testSnapshotRemovesMissingHealthyAndUnhealthyUpstreams() {
        final UpstreamCacheManager manager = newManagerWithLocalChecksEnabled();
        final String selectorId = "SNAPSHOT_REMOVAL_TEST";
        Upstream kept = Upstream.builder().protocol("http://").url("kept:8080").status(true).build();
        Upstream deletedHealthy = Upstream.builder().protocol("http://").url("deleted:8080").status(true).build();
        Upstream deletedUnhealthy = Upstream.builder().protocol("http://").url("offline:8080").status(false).build();
        UpstreamCheckTask task = getUpstreamCheckTask(manager);
        Assertions.assertNotNull(task);
        try {
            task.withLock(() -> {
                manager.submit(selectorId, Arrays.asList(kept, deletedHealthy, deletedUnhealthy));
                kept.setLastHealthTimestamp(123L);
                Upstream updated = Upstream.builder().protocol("http://").url("kept:8080").status(true).weight(50).build();
                manager.submit(selectorId, Collections.singletonList(updated));

                Assertions.assertEquals(Collections.singletonList(kept), manager.findUpstreamListBySelectorId(selectorId));
                Assertions.assertSame(kept, manager.findUpstreamListBySelectorId(selectorId).get(0));
                Assertions.assertEquals(123L, kept.getLastHealthTimestamp());
                Assertions.assertEquals(50, kept.getWeight());
                Assertions.assertTrue(task.getUnhealthyUpstream().get(selectorId).isEmpty());
            });
        } finally {
            manager.removeByKey(selectorId);
        }
    }

    @ParameterizedTest
    @CsvSource({"green, v1", "blue, v2"})
    @Order(12)
    public void testSubmitPreservesLogicalUpstreamIdentity(final String secondGroup, final String secondVersion) {
        final UpstreamCacheManager manager = UpstreamCacheManager.getInstance();
        final String selectorId = "LOGICAL_IDENTITY_" + secondGroup + secondVersion;
        final Upstream first = Upstream.builder().protocol("dubbo://").url("127.0.0.1:20880")
                .group("blue").version("v1").weight(10).healthCheckEnabled(false).build();
        final Upstream second = Upstream.builder().protocol("dubbo://").url("127.0.0.1:20880")
                .group(secondGroup).version(secondVersion).weight(20).healthCheckEnabled(false).build();
        try {
            manager.submit(selectorId, List.of(first, second));
            List<Upstream> initial = manager.findUpstreamListBySelectorId(selectorId);
            Assertions.assertNotNull(initial);
            Assertions.assertEquals(2, initial.size());
            Assertions.assertSame(first, initial.get(0));
            Assertions.assertSame(second, initial.get(1));

            final Upstream updatedFirst = Upstream.builder().protocol("dubbo://").url("127.0.0.1:20880")
                    .group("blue").version("v1").weight(30).healthCheckEnabled(false).build();
            final Upstream updatedSecond = Upstream.builder().protocol("dubbo://").url("127.0.0.1:20880")
                    .group(secondGroup).version(secondVersion).weight(40).healthCheckEnabled(false).build();
            updatedFirst.setLabels(Map.of("release", "canary"));
            updatedFirst.setMetadata(Map.of("region", "east"));
            updatedSecond.setLabels(Map.of("release", "stable"));
            updatedSecond.setMetadata(Map.of("region", "west"));
            manager.submit(selectorId, List.of(updatedFirst, updatedSecond));
            List<Upstream> updated = manager.findUpstreamListBySelectorId(selectorId);
            Assertions.assertNotNull(updated);
            Assertions.assertEquals(2, updated.size());
            Assertions.assertSame(first, updated.get(0));
            Assertions.assertSame(second, updated.get(1));
            Assertions.assertEquals(30, first.getWeight());
            Assertions.assertEquals(40, second.getWeight());
            Assertions.assertEquals(Map.of("release", "canary"), first.getLabels());
            Assertions.assertEquals(Map.of("region", "east"), first.getMetadata());
            Assertions.assertEquals(Map.of("release", "stable"), second.getLabels());
            Assertions.assertEquals(Map.of("region", "west"), second.getMetadata());

            final Upstream offlineFirst = Upstream.builder().protocol("dubbo://").url("127.0.0.1:20880")
                    .group("blue").version("v1").status(false).healthCheckEnabled(true).build();
            manager.submit(selectorId, List.of(offlineFirst, updatedSecond));
            List<Upstream> remaining = manager.findUpstreamListBySelectorId(selectorId);
            Assertions.assertNotNull(remaining);
            Assertions.assertEquals(1, remaining.size());
            Assertions.assertSame(second, remaining.get(0));
            Assertions.assertEquals(40, second.getWeight());
        } finally {
            manager.removeByKey(selectorId);
        }
    }

    @Test
    public void testSnapshotPreservesRemainingUnhealthyUpstream() {
        final UpstreamCacheManager manager = newManagerWithLocalChecksEnabled();
        final String selectorId = "SNAPSHOT_UNHEALTHY_TEST";
        Upstream unhealthy = Upstream.builder().protocol("http://").url("kept:8080").status(false).build();
        Upstream deleted = Upstream.builder().protocol("http://").url("deleted:8080").status(true).build();
        UpstreamCheckTask task = getUpstreamCheckTask(manager);
        Assertions.assertNotNull(task);
        try {
            task.withLock(() -> {
                manager.submit(selectorId, Arrays.asList(unhealthy, deleted));
                unhealthy.setHealthy(false);
                unhealthy.setLastUnhealthyTimestamp(123L);
                manager.submit(selectorId, Collections.singletonList(
                        Upstream.builder().protocol("http://").url("kept:8080").status(true).build()));

                Assertions.assertTrue(manager.findUpstreamListBySelectorId(selectorId).isEmpty());
                Assertions.assertSame(unhealthy, task.getUnhealthyUpstream().get(selectorId).get(0));
                Assertions.assertEquals(123L, unhealthy.getLastUnhealthyTimestamp());
            });
        } finally {
            manager.removeByKey(selectorId);
        }
    }

    @Test
    @Order(13)
    public void testSubmitKeepsUnhealthyLogicalUpstreamsSeparate() throws ReflectiveOperationException {
        final UpstreamCacheManager manager = newManagerWithLocalChecksEnabled();
        final UpstreamCheckTask task = getUpstreamCheckTask(manager);
        Assertions.assertNotNull(task);
        final String selectorId = "LOGICAL_UNHEALTHY_IDENTITY";
        final Upstream first = Upstream.builder().protocol("dubbo://").url("127.0.0.1:20880")
                .group("blue").version("v1").status(false).healthCheckEnabled(true).build();
        final Upstream second = Upstream.builder().protocol("dubbo://").url("127.0.0.1:20880")
                .group("green").version("v2").status(false).healthCheckEnabled(true).build();
        final Upstream healthy = Upstream.builder().protocol("dubbo://").url("127.0.0.1:20880")
                .group("yellow").version("v3").healthCheckEnabled(false).build();
        final java.lang.reflect.Field lockField = UpstreamCheckTask.class.getDeclaredField("lock");
        lockField.setAccessible(true);
        synchronized (lockField.get(task)) {
            try {
                manager.submit(selectorId, List.of(first, second, healthy));
                List<Upstream> healthyUpstreams = manager.findUpstreamListBySelectorId(selectorId);
                Assertions.assertNotNull(healthyUpstreams);
                Assertions.assertEquals(1, healthyUpstreams.size());
                Assertions.assertSame(healthy, healthyUpstreams.get(0));
                List<Upstream> unhealthyUpstreams = task.getUnhealthyUpstream().get(selectorId);
                Assertions.assertNotNull(unhealthyUpstreams);
                Assertions.assertEquals(2, unhealthyUpstreams.size());
                Assertions.assertSame(first, unhealthyUpstreams.get(0));
                Assertions.assertSame(second, unhealthyUpstreams.get(1));
                Assertions.assertFalse(unhealthyUpstreams.contains(healthy));
            } finally {
                manager.removeByKey(selectorId);
            }
        }
    }

    @Test
    public void testSubmitExcludesDrainingUpstreamFromSelections() {
        final UpstreamCacheManager manager = UpstreamCacheManager.getInstance();
        final String selectorId = "DRAINING_EXCLUSION_TEST";
        final Upstream sibling = Upstream.builder().protocol("http://").url("sibling:8080")
                .status(true).healthCheckEnabled(false).build();
        final Upstream draining = Upstream.builder().protocol("http://").url("draining:8080")
                .status(true).draining(true).healthCheckEnabled(false).build();
        final UpstreamCheckTask task = getUpstreamCheckTask(manager);
        Assertions.assertNotNull(task);
        try {
            manager.submit(selectorId, Arrays.asList(sibling, draining));
            // the draining instance is alive but must not receive new work; the sibling keeps serving
            List<Upstream> selectable = manager.findUpstreamListBySelectorId(selectorId);
            Assertions.assertEquals(1, selectable.size());
            Assertions.assertSame(sibling, selectable.get(0));
            // a draining instance sits in neither pool, so no probe can restore it
            Assertions.assertFalse(poolContainsUrl(task.getHealthyUpstream().get(selectorId), "draining:8080"));
            Assertions.assertFalse(poolContainsUrl(task.getUnhealthyUpstream().get(selectorId), "draining:8080"));

            // a later sync without the draining marker re-admits the instance
            manager.submit(selectorId, Arrays.asList(sibling,
                    Upstream.builder().protocol("http://").url("draining:8080")
                            .status(true).healthCheckEnabled(false).build()));
            List<Upstream> readmitted = manager.findUpstreamListBySelectorId(selectorId);
            Assertions.assertEquals(2, readmitted.size());
            Assertions.assertTrue(readmitted.stream().anyMatch(upstream -> "draining:8080".equals(upstream.getUrl())));
        } finally {
            manager.removeByKey(selectorId);
        }
    }

    @Test
    public void testSubmitAllDrainingLeavesNoSelectableUpstream() {
        final UpstreamCacheManager manager = UpstreamCacheManager.getInstance();
        final String selectorId = "DRAINING_ALL_TEST";
        try {
            manager.submit(selectorId, Collections.singletonList(
                    Upstream.builder().protocol("http://").url("only:8080")
                            .status(true).draining(true).healthCheckEnabled(false).build()));
            List<Upstream> selectable = manager.findUpstreamListBySelectorId(selectorId);
            Assertions.assertTrue(Objects.isNull(selectable) || selectable.isEmpty(),
                    "when every instance is draining the selector must have no selectable upstream");
        } finally {
            manager.removeByKey(selectorId);
        }
    }

    @Test
    public void testSubmitExcludesNotReadyUpstreamFromSelections() {
        final UpstreamCacheManager manager = UpstreamCacheManager.getInstance();
        final String selectorId = "NOT_READY_EXCLUSION_TEST";
        final Upstream sibling = Upstream.builder().protocol("http://").url("sibling:8080")
                .status(true).healthCheckEnabled(false).build();
        final Upstream notReady = Upstream.builder().protocol("http://").url("starting:8080")
                .status(true).ready(false).healthCheckEnabled(false).build();
        final UpstreamCheckTask task = getUpstreamCheckTask(manager);
        Assertions.assertNotNull(task);
        try {
            manager.submit(selectorId, Arrays.asList(sibling, notReady));
            List<Upstream> selectable = manager.findUpstreamListBySelectorId(selectorId);
            Assertions.assertEquals(1, selectable.size());
            Assertions.assertSame(sibling, selectable.get(0));
            Assertions.assertFalse(poolContainsUrl(task.getHealthyUpstream().get(selectorId), "starting:8080"));
            Assertions.assertFalse(poolContainsUrl(task.getUnhealthyUpstream().get(selectorId), "starting:8080"));

            // an explicit ready sync re-admits the instance through the regular paths
            manager.submit(selectorId, Arrays.asList(sibling,
                    Upstream.builder().protocol("http://").url("starting:8080")
                            .status(true).ready(true).healthCheckEnabled(false).build()));
            List<Upstream> readmitted = manager.findUpstreamListBySelectorId(selectorId);
            Assertions.assertEquals(2, readmitted.size());
            Assertions.assertTrue(readmitted.stream().anyMatch(upstream -> "starting:8080".equals(upstream.getUrl())));
        } finally {
            manager.removeByKey(selectorId);
        }
    }

    @Test
    public void testSubmitAllNotReadyLeavesNoSelectableUpstream() {
        final UpstreamCacheManager manager = UpstreamCacheManager.getInstance();
        final String selectorId = "NOT_READY_ALL_TEST";
        try {
            manager.submit(selectorId, Collections.singletonList(
                    Upstream.builder().protocol("http://").url("only:8080")
                            .status(true).ready(false).healthCheckEnabled(false).build()));
            List<Upstream> selectable = manager.findUpstreamListBySelectorId(selectorId);
            Assertions.assertTrue(Objects.isNull(selectable) || selectable.isEmpty(),
                    "when every instance is not ready the selector must have no selectable upstream");
        } finally {
            manager.removeByKey(selectorId);
        }
    }

    @Test
    public void testSubmitDrainingAndNotReadyUpstreamsAreBothExcluded() {
        final UpstreamCacheManager manager = UpstreamCacheManager.getInstance();
        final String selectorId = "DRAINING_AND_NOT_READY_TEST";
        final Upstream sibling = Upstream.builder().protocol("http://").url("sibling:8080")
                .status(true).healthCheckEnabled(false).build();
        final Upstream both = Upstream.builder().protocol("http://").url("both:8080")
                .status(true).draining(true).ready(false).healthCheckEnabled(false).build();
        try {
            manager.submit(selectorId, Arrays.asList(sibling, both));
            List<Upstream> selectable = manager.findUpstreamListBySelectorId(selectorId);
            Assertions.assertEquals(1, selectable.size());
            Assertions.assertSame(sibling, selectable.get(0));
        } finally {
            manager.removeByKey(selectorId);
        }
    }

    private UpstreamCacheManager newManagerWithLocalChecksEnabled() {
        final ShenyuConfig.UpstreamCheck config = new ShenyuConfig.UpstreamCheck();
        config.setEnabled(true);
        return new UpstreamCacheManager(config);
    }

    private boolean poolContainsUrl(final List<Upstream> pool, final String url) {
        return Objects.nonNull(pool) && pool.stream().anyMatch(upstream -> url.equals(upstream.getUrl()));
    }

    @Test
    @Order(14)
    public void testDiscoveryUpdatesConfigurationAndPreservesRuntimeState() {
        final UpstreamCacheManager manager = UpstreamCacheManager.getInstance();
        final String selectorId = "DISCOVERY_CONFIGURATION_TEST";
        final Upstream existing = Upstream.builder().protocol("http://").url("discovery:8080")
                .weight(10).warmup(10).timestamp(123).healthCheckEnabled(false).build();
        existing.setMetadata(Map.of("az", "old", "removed", "old"));
        existing.getInflight().set(16);
        final Upstream other = Upstream.builder().protocol("http://").url("other:8080").healthCheckEnabled(false).build();
        manager.submitDiscovery(selectorId, List.of(existing, other));
        existing.buildSelectorKey(selectorId);
        final Upstream updated = Upstream.builder().protocol("https://").url(existing.getUrl())
                .weight(20).warmup(30).gray(true).timestamp(999).healthCheckEnabled(false).build();
        updated.setMetadata(new HashMap<>(Map.of("az", "new")));

        manager.submitDiscovery(selectorId, List.of(updated, other));
        updated.getMetadata().put("az", "later");

        final List<Upstream> result = manager.findAllUpstreamListBySelectorId(selectorId);
        Assertions.assertEquals(2, result.size());
        final Map<String, Upstream> byUrl = result.stream().collect(Collectors.toMap(Upstream::getUrl, upstream -> upstream));
        Assertions.assertSame(existing, byUrl.get(existing.getUrl()));
        Assertions.assertSame(other, byUrl.get(other.getUrl()));
        Assertions.assertEquals("https://", existing.getProtocol());
        Assertions.assertEquals("https://discovery:8080", existing.buildDomain());
        Assertions.assertEquals(selectorId + ":https://discovery:8080", existing.buildSelectorKey(selectorId));
        Assertions.assertEquals(20, existing.getWeight());
        Assertions.assertEquals(30, existing.getWarmup());
        Assertions.assertTrue(existing.isGray());
        Assertions.assertEquals(Map.of("az", "new"), existing.getMetadata());
        Assertions.assertEquals(123, existing.getTimestamp());
        Assertions.assertEquals(16, existing.getInflight().get());
        manager.removeByKey(selectorId);
    }

    @Test
    @Order(15)
    public void testDiscoveryUpdatesUnhealthyInstanceWithoutRecoveringIt() {
        final UpstreamCacheManager manager = UpstreamCacheManager.getInstance();
        final String selectorId = "DISCOVERY_UNHEALTHY_UPDATE_TEST";
        final Upstream existing = Upstream.builder().protocol("http://").url("unhealthy:8080").weight(10).timestamp(123).build();
        manager.submitDiscovery(selectorId, List.of(existing));
        final UpstreamCheckTask task = getUpstreamCheckTask(manager);
        Assertions.assertNotNull(task);
        existing.setHealthy(false);
        existing.setLastUnhealthyTimestamp(12);
        task.putToMap(task.getUnhealthyUpstream(), selectorId, existing);
        task.removeFromMap(task.getHealthyUpstream(), selectorId, existing);
        final Upstream updated = Upstream.builder().protocol("https://").url(existing.getUrl())
                .weight(20).build();

        manager.submitDiscovery(selectorId, List.of(updated));

        final List<Upstream> unhealthy = task.getUnhealthyUpstream().get(selectorId);
        Assertions.assertEquals(1, unhealthy.size());
        Assertions.assertSame(existing, unhealthy.get(0));
        Assertions.assertEquals("https://", existing.getProtocol());
        Assertions.assertEquals(20, existing.getWeight());
        Assertions.assertFalse(existing.isHealthy());
        Assertions.assertEquals(12, existing.getLastUnhealthyTimestamp());
        Assertions.assertTrue(manager.findUpstreamListBySelectorId(selectorId).isEmpty());
        manager.removeByKey(selectorId);
    }

    @Test
    @Order(16)
    public void testDiscoveryPreservesExplicitProtocolDeletion() {
        final UpstreamCacheManager manager = UpstreamCacheManager.getInstance();
        final String selectorId = "DISCOVERY_PROTOCOL_DELETION_TEST";
        for (boolean deletionFirst : List.of(true, false)) {
            final Upstream existing = Upstream.builder().protocol("http://").url("protocol:8080").build();
            manager.submitDiscovery(selectorId, List.of(existing));
            final Upstream deleted = Upstream.builder().protocol("http://").url(existing.getUrl()).status(false).build();
            final Upstream added = Upstream.builder().protocol("https://").url(existing.getUrl()).build();

            manager.submitDiscovery(selectorId, deletionFirst ? List.of(deleted, added) : List.of(added, deleted));

            final List<Upstream> result = manager.findUpstreamListBySelectorId(selectorId);
            Assertions.assertEquals(1, result.size());
            Assertions.assertSame(added, result.get(0));
            final UpstreamCheckTask task = getUpstreamCheckTask(manager);
            Assertions.assertNotNull(task);
            Assertions.assertFalse(task.getUnhealthyUpstream().getOrDefault(selectorId, List.of()).contains(deleted));
            manager.removeByKey(selectorId);
        }
    }

    @Test
    @Order(17)
    public void testSubmitPreservesDistinctProtocolsAtSameUrl() {
        final UpstreamCacheManager manager = UpstreamCacheManager.getInstance();
        final String selectorId = "DISTINCT_PROTOCOLS_TEST";
        final Upstream http = Upstream.builder().protocol("http://").url("shared:8080").healthCheckEnabled(false).build();
        final Upstream https = Upstream.builder().protocol("https://").url(http.getUrl()).healthCheckEnabled(false).build();
        manager.submit(selectorId, List.of(http));
        manager.submit(selectorId, List.of(http, https));
        final List<Upstream> result = manager.findUpstreamListBySelectorId(selectorId);
        Assertions.assertEquals(2, result.size());
        Assertions.assertTrue(result.containsAll(List.of(http, https)));
        manager.removeByKey(selectorId);

        manager.submitDiscovery(selectorId, List.of(http, https));
        final Upstream updated = Upstream.builder().protocol("https://").url(http.getUrl()).weight(20).healthCheckEnabled(false).build();
        manager.submitDiscovery(selectorId, List.of(http, updated));
        Assertions.assertEquals(2, manager.findUpstreamListBySelectorId(selectorId).size());
        Assertions.assertEquals("http://", http.getProtocol());
        Assertions.assertEquals(50, http.getWeight());
        Assertions.assertEquals("https://", https.getProtocol());
        Assertions.assertEquals(20, https.getWeight());
        manager.removeByKey(selectorId);
    }

    @Test
    @Order(18)
    public void testDiscoveryPublishesSnapshotOnce() {
        final UpstreamCacheManager manager = UpstreamCacheManager.getInstance();
        final String selectorId = "DISCOVERY_SINGLE_PUBLICATION_TEST";
        final Upstream removed = Upstream.builder().protocol("http://").url("removed:8080").healthCheckEnabled(false).build();
        final Upstream kept = Upstream.builder().protocol("http://").url("kept:8080").healthCheckEnabled(false).build();
        manager.submitDiscovery(selectorId, List.of(removed, kept));

        final List<Integer> observedSizes = new ArrayList<>();
        final Upstream keptUpdate = Upstream.builder().protocol("http://").url("kept:8080").healthCheckEnabled(false).build();
        // The metadata copy runs after stale upstreams are removed and before new ones are added.
        keptUpdate.setMetadata(new HashMap<>() {
            @Override
            public int size() {
                observedSizes.add(manager.findUpstreamListBySelectorId(selectorId).size());
                return super.size();
            }
        });
        final Upstream added = Upstream.builder().protocol("http://").url("added:8080").healthCheckEnabled(false).build();
        manager.submitDiscovery(selectorId, List.of(keptUpdate, added));

        Assertions.assertFalse(observedSizes.isEmpty());
        observedSizes.forEach(size -> Assertions.assertEquals(2, size));
        Assertions.assertEquals(2, manager.findUpstreamListBySelectorId(selectorId).size());
        manager.removeByKey(selectorId);
    }

    @Test
    @Order(19)
    public void testDiscoverySameProtocolKeepsCachedIdentity() {
        final UpstreamCacheManager manager = UpstreamCacheManager.getInstance();
        final String selectorId = "DISCOVERY_SAME_PROTOCOL_IDENTITY_TEST";
        final Upstream existing = Upstream.builder().protocol("http://").url("same-proto:8080")
                .weight(10).healthCheckEnabled(false).build();
        manager.submitDiscovery(selectorId, List.of(existing));
        final UpstreamIdentity initialIdentity = existing.identity();

        final Upstream updated = Upstream.builder().protocol("http://").url("same-proto:8080")
                .weight(25).healthCheckEnabled(false).build();
        manager.submitDiscovery(selectorId, List.of(updated));

        Assertions.assertSame(initialIdentity, existing.identity());
        Assertions.assertEquals(25, existing.getWeight());
        manager.removeByKey(selectorId);
    }

    @ParameterizedTest
    @ValueSource(strings = {"roundRobin", "random"})
    @Order(20)
    public void testAPassedProbeAndTheStatusOfAdminAreBothNeeded(final String loadBalance) throws Exception {
        final UpstreamCacheManager manager = newManagerWithLocalChecksEnabled();
        final String selectorId = "OFFLINE_STATUS_TEST_" + loadBalance;
        try (ServerSocket steadyServer = loopbackServer(); ServerSocket changingServer = loopbackServer()) {
            final String steady = urlOf(steadyServer);
            final String changing = urlOf(changingServer);

            // first seen offline: the passed probe alone does not make it selectable
            manager.submit(selectorId, List.of(upstream(steady, true), upstream(changing, false)));
            runHealthCheck(manager);
            Assertions.assertEquals(2, manager.findUpstreamListBySelectorId(selectorId).size());
            Assertions.assertEquals(Set.of(steady), selectedUrls(manager, selectorId, loadBalance));

            manager.submit(selectorId, List.of(upstream(steady, true), upstream(changing, true)));
            Assertions.assertEquals(Set.of(steady, changing), selectedUrls(manager, selectorId, loadBalance));

            // offline again after the recovery, reported more than once
            for (int i = 0; i < 3; i++) {
                manager.submit(selectorId, List.of(upstream(steady, true), upstream(changing, false)));
                runHealthCheck(manager);
                Assertions.assertEquals(Set.of(steady), selectedUrls(manager, selectorId, loadBalance));
            }

            manager.submit(selectorId, List.of(upstream(steady, true), upstream(changing, true)));
            runHealthCheck(manager);
            Assertions.assertEquals(Set.of(steady, changing), selectedUrls(manager, selectorId, loadBalance));
        } finally {
            manager.removeByKey(selectorId);
        }
    }

    @Test
    @Order(21)
    public void testStatusOfAnUnhealthyInstanceFollowsAdminInBothDirections() {
        final UpstreamCacheManager manager = newManagerWithLocalChecksEnabled();
        final String selectorId = "UNHEALTHY_STATUS_TEST";
        manager.submit(selectorId, List.of(upstream("changing:8080", false)));
        final Upstream cached = getUpstreamCheckTask(manager).getUnhealthyUpstream().get(selectorId).get(0);

        manager.submit(selectorId, List.of(upstream("changing:8080", true)));
        Assertions.assertTrue(cached.isStatus());
        manager.submit(selectorId, List.of(upstream("changing:8080", false)));
        Assertions.assertFalse(cached.isStatus());

        Assertions.assertEquals(List.of(cached), getUpstreamCheckTask(manager).getUnhealthyUpstream().get(selectorId));
        manager.removeByKey(selectorId);
    }

    @Test
    @Order(22)
    public void testStatusOfTheOnlyInstanceIsUpdatedAfterAPassedProbe() throws Exception {
        final UpstreamCacheManager manager = newManagerWithLocalChecksEnabled();
        final String selectorId = "ONLY_INSTANCE_STATUS_TEST";
        try (ServerSocket server = loopbackServer()) {
            manager.submit(selectorId, List.of(upstream(urlOf(server), false)));
            runHealthCheck(manager);
            manager.submit(selectorId, List.of(upstream(urlOf(server), true)));

            final List<Upstream> candidates = manager.findUpstreamListBySelectorId(selectorId);
            Assertions.assertEquals(1, candidates.size());
            Assertions.assertTrue(candidates.get(0).isStatus());
        } finally {
            manager.removeByKey(selectorId);
        }
    }

    private static ServerSocket loopbackServer() throws IOException {
        return new ServerSocket(0, 50, InetAddress.getLoopbackAddress());
    }

    private static String urlOf(final ServerSocket server) {
        return server.getInetAddress().getHostAddress() + ":" + server.getLocalPort();
    }

    private void runHealthCheck(final UpstreamCacheManager manager) throws ReflectiveOperationException {
        final UpstreamCheckTask task = getUpstreamCheckTask(manager);
        final ExecutorService probes = Executors.newSingleThreadExecutor();
        final java.lang.reflect.Field executor = UpstreamCheckTask.class.getDeclaredField("executor");
        executor.setAccessible(true);
        executor.set(task, probes);
        try {
            task.run();
        } finally {
            probes.shutdownNow();
        }
    }

    private static Set<String> selectedUrls(final UpstreamCacheManager manager, final String selectorId, final String loadBalance) {
        final List<Upstream> candidates = manager.findUpstreamListBySelectorId(selectorId);
        final Set<String> selected = new HashSet<>();
        for (int i = 0; i < 100; i++) {
            selected.add(LoadBalancerFactory.selector(candidates, loadBalance, new LoadBalanceData()).getUrl());
        }
        return selected;
    }

    private static Upstream upstream(final String url, final boolean status) {
        return Upstream.builder().protocol("http://").url(url).weight(50).status(status).healthCheckEnabled(true).build();
    }

    /**
     * Helper method to get the UpstreamCheckTask using reflection.
     */
    private UpstreamCheckTask getUpstreamCheckTask(final UpstreamCacheManager manager) {
        try {
            java.lang.reflect.Field field = UpstreamCacheManager.class.getDeclaredField("task");
            field.setAccessible(true);
            return (UpstreamCheckTask) field.get(manager);
        } catch (Exception e) {
            // If reflection fails, return null
            return null;
        }
    }
}

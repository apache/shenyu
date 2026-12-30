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

import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.awaitility.Awaitility;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.TestReporter;
import org.junit.jupiter.api.Timeout;

import java.io.IOException;
import java.lang.reflect.Field;
import java.net.ServerSocket;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.BlockingQueue;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.Executor;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.LinkedBlockingQueue;
import java.util.concurrent.TimeUnit;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.core.Is.is;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * The type Upstream check task test.
 */
public class UpstreamCheckTaskTest {

    /**
     *  Here to set interval with 50s to avoid running the second time.
     */
    private final UpstreamCheckTask healthCheckTask = new UpstreamCheckTask(50000);

    @Test
    public void testBatchPublishesOnceAndIgnoresUnchangedMembership() {
        List<String> changed = new ArrayList<>();
        UpstreamCheckTask task = new UpstreamCheckTask(50000, changed::add);
        Upstream first = Upstream.builder().url("first").build();
        task.withBatch(() -> {
            task.triggerAddOne("s", first);
            task.triggerAddOne("s", Upstream.builder().url("second").build());
            assertTrue(changed.isEmpty());
            assertNull(task.getHealthySnapshot("s"));
        });
        assertEquals(2, task.getHealthySnapshot("s").size());
        assertEquals(List.of("s"), changed);
        changed.clear();
        task.triggerAddOne("s", first);
        task.triggerRemoveOne("s", Upstream.builder().url("absent").build());
        task.putToMap(task.getUnhealthyUpstream(), "s", first);
        assertTrue(changed.isEmpty());
        task.triggerRemoveAll("s");
        assertEquals(List.of("s"), changed);
    }

    @Test
    public void testFailedBatchStillPublishesCompletedChanges() {
        List<String> changed = new ArrayList<>();
        UpstreamCheckTask task = new UpstreamCheckTask(50000, changed::add);
        assertThrows(IllegalStateException.class, () -> task.withBatch(() -> {
            task.triggerAddOne("s", Upstream.builder().url("first").build());
            throw new IllegalStateException("interrupted update");
        }));
        assertEquals(List.of("s"), changed);
        task.triggerRemoveAll("s");
        assertEquals(List.of("s", "s"), changed);
    }

    @Test
    public void testHealthRoundPublishesRecoveredNodesOnce() throws ReflectiveOperationException {
        List<String> changed = new ArrayList<>();
        UpstreamCheckTask task = new UpstreamCheckTask(50000, changed::add);
        ExecutorService checks = Executors.newSingleThreadExecutor();
        Field executor = UpstreamCheckTask.class.getDeclaredField("executor");
        executor.setAccessible(true);
        executor.set(task, checks);
        try {
            task.putToMap(task.getUnhealthyUpstream(), "s", Upstream.builder().url("first").healthCheckEnabled(false).build());
            task.putToMap(task.getUnhealthyUpstream(), "s", Upstream.builder().url("second").healthCheckEnabled(false).build());
            task.run();
            assertEquals(List.of("s"), changed);
            assertEquals(2, task.getHealthyUpstreamListBySelectorId("s").size());
            task.run();
            assertEquals(List.of("s"), changed);
        } finally {
            checks.shutdownNow();
        }
    }

    /**
     * Test run.
     */
    @Test
    @Timeout(30000)
    public void testRun() throws IOException {
        // Mock selectorId1~selectorId4 to let it coverage 4 branch of `HealthCheckTask#check` method.
        final String selectorId1 = "s1";
        SelectorData selectorData1 = mock(SelectorData.class);
        final String selectorId2 = "s2";
        SelectorData selectorData2 = mock(SelectorData.class);
        final String selectorId3 = "s3";
        SelectorData selectorData3 = mock(SelectorData.class);
        final String selectorId4 = "s4";
        SelectorData selectorData4 = mock(SelectorData.class);
        Upstream upstream = mock(Upstream.class);
        when(selectorData1.getId()).thenReturn(selectorId1);
        when(selectorData2.getId()).thenReturn(selectorId2);
        when(selectorData3.getId()).thenReturn(selectorId3);
        when(selectorData4.getId()).thenReturn(selectorId4);

        /*
          Let it coverage line 165~175
          We should use powermock or mockito to mock static method of `UpstreamCheckUtils.checkUrl`,
          But mocked static method is not valid across thread. Because `UpstreamCheckUtils.checkUrl` is called in
          HealthCheckTask inner thread pool, but mocked in current thread. So we turn to do like below.
         */
        when(upstream.getUrl()).thenReturn("");
        when(upstream.isHealthy()).thenReturn(true).thenReturn(false);

        healthCheckTask.triggerAddOne(selectorData1.getId(), upstream);
        healthCheckTask.triggerAddOne(selectorData2.getId(), upstream);
        healthCheckTask.triggerAddOne(selectorData3.getId(), upstream);
        healthCheckTask.triggerAddOne(selectorData4.getId(), upstream);
        healthCheckTask.schedule();
        // Wait for the upstream-health-check thread to start.
        Awaitility.await().pollDelay(3500, TimeUnit.MILLISECONDS).untilAsserted(() -> assertFalse(healthCheckTask.getCheckStarted().get()));
        assertTrue(CollectionUtils.isNotEmpty(healthCheckTask.getUnhealthyUpstream().get(selectorId1)));
        // Let it coverage line 151~163.
        when(upstream.isHealthy()).thenReturn(false).thenReturn(true);
        try (ServerSocket serverSocket = new ServerSocket(0)) {
            when(upstream.getUrl()).thenReturn("http://127.0.0.1:" + serverSocket.getLocalPort());
            // Manually run one time against a local listening socket.
            healthCheckTask.run();
            Awaitility.await().pollDelay(1, TimeUnit.SECONDS).untilAsserted(() -> assertFalse(healthCheckTask.getCheckStarted().get()));
            assertFalse(healthCheckTask.getHealthyUpstream().get(selectorId1).isEmpty());
        }
        healthCheckTask.print();
    }
    
    /**
     * Test trigger remove one.
     */
    @Test
    public void testTriggerRemoveOne() {
        final String selectorId = "s1";
        Upstream upstream = mock(Upstream.class);
        healthCheckTask.triggerAddOne(selectorId, upstream);
        healthCheckTask.triggerRemoveOne(selectorId, upstream);
        assertThat(healthCheckTask.getHealthyUpstream().get(selectorId).size(), is(0));

        healthCheckTask.triggerAddOne(selectorId, upstream);
        healthCheckTask.triggerRemoveOne(selectorId, upstream);
        assertThat(healthCheckTask.getHealthyUpstream().get(selectorId).size(), is(0));
    }
    
    /**
     * Test trigger remove all.
     */
    @Test
    public void testTriggerRemoveAll() {
        final String selectorId = "s1";
        Upstream upstream = mock(Upstream.class);
        healthCheckTask.triggerAddOne(selectorId, upstream);
        healthCheckTask.triggerRemoveAll(selectorId);
        assertFalse(healthCheckTask.getHealthyUpstream().containsKey(selectorId));

        healthCheckTask.triggerAddOne(selectorId, upstream);
        healthCheckTask.triggerRemoveAll(selectorId);
        assertFalse(healthCheckTask.getHealthyUpstream().containsKey(selectorId));
    }

    /**
     * Test that upstream with healthCheckEnabled=false is always marked as healthy.
     */
    @Test
    @Timeout(10000)
    public void testHealthCheckDisabled() {
        final String selectorId = "healthCheckDisabledSelector";

        // Create upstream with healthCheckEnabled = false, and set healthy to false
        // manually
        Upstream upstream = Upstream.builder()
                .url("unreachable-url:8080")
                .healthCheckEnabled(false)
                .build();
        upstream.setHealthy(false);

        healthCheckTask.triggerAddOne(selectorId, upstream);
        healthCheckTask.setPoolSize(1);
        healthCheckTask.schedule();

        // Wait for health check to complete
        Awaitility.await().pollDelay(3500, TimeUnit.MILLISECONDS)
                .untilAsserted(() -> assertFalse(healthCheckTask.getCheckStarted().get()));

        // When healthCheckEnabled is false, upstream should be marked as healthy
        assertTrue(healthCheckTask.getHealthyUpstream().containsKey(selectorId));
        assertTrue(healthCheckTask.getHealthyUpstream().get(selectorId).get(0).isHealthy());
    }

    /**
     * Test that healthCheckEnabled defaults to true in Upstream.
     */
    @Test
    public void testHealthCheckEnabledDefaultsToTrue() {
        Upstream upstream = Upstream.builder()
                .url("test-url:8080")
                .build();

        assertTrue(upstream.isHealthCheckEnabled());
    }

    /**
     * Test public putToMap method.
     */
    @Test
    public void testPutToMap() {
        final String selectorId = "putToMapTest";
        Upstream upstream1 = Upstream.builder()
                .url("upstream1:8080")
                .build();
        Upstream upstream2 = Upstream.builder()
                .url("upstream2:8080")
                .build();

        // Test adding to healthy map
        healthCheckTask.putToMap(healthCheckTask.getHealthyUpstream(), selectorId, upstream1);
        assertThat(healthCheckTask.getHealthyUpstream().get(selectorId).size(), is(1));

        // Test adding another upstream
        healthCheckTask.putToMap(healthCheckTask.getHealthyUpstream(), selectorId, upstream2);
        assertThat(healthCheckTask.getHealthyUpstream().get(selectorId).size(), is(2));

        // Test adding duplicate (should not add again)
        healthCheckTask.putToMap(healthCheckTask.getHealthyUpstream(), selectorId, upstream1);
        assertThat(healthCheckTask.getHealthyUpstream().get(selectorId).size(), is(2));

        // Clean up
        healthCheckTask.triggerRemoveAll(selectorId);
    }

    /**
     * Test public putToMap method with unhealthy map.
     */
    @Test
    public void testPutToMapUnhealthy() {
        final String selectorId = "putToMapUnhealthyTest";
        Upstream upstream = Upstream.builder()
                .url("unhealthy-upstream:8080")
                .build();

        // Test adding to unhealthy map
        healthCheckTask.putToMap(healthCheckTask.getUnhealthyUpstream(), selectorId, upstream);
        assertThat(healthCheckTask.getUnhealthyUpstream().get(selectorId).size(), is(1));

        // Verify it's not in healthy map
        assertTrue(CollectionUtils.isEmpty(healthCheckTask.getHealthyUpstream().get(selectorId)));

        // Clean up
        healthCheckTask.triggerRemoveAll(selectorId);
    }

    /**
     * Test public removeFromMap method.
     */
    @Test
    public void testRemoveFromMap() {
        final String selectorId = "removeFromMapTest";
        Upstream upstream1 = Upstream.builder()
                .url("remove1:8080")
                .build();
        Upstream upstream2 = Upstream.builder()
                .url("remove2:8080")
                .build();

        // Add upstreams to healthy map
        healthCheckTask.putToMap(healthCheckTask.getHealthyUpstream(), selectorId, upstream1);
        healthCheckTask.putToMap(healthCheckTask.getHealthyUpstream(), selectorId, upstream2);
        assertThat(healthCheckTask.getHealthyUpstream().get(selectorId).size(), is(2));

        // Remove one upstream
        healthCheckTask.removeFromMap(healthCheckTask.getHealthyUpstream(), selectorId, upstream1);
        assertThat(healthCheckTask.getHealthyUpstream().get(selectorId).size(), is(1));

        // Verify correct upstream remains
        assertThat(healthCheckTask.getHealthyUpstream().get(selectorId).get(0).getUrl(), is("remove2:8080"));

        // Clean up
        healthCheckTask.triggerRemoveAll(selectorId);
    }

    /**
     * Test public removeFromMap method with unhealthy map.
     */
    @Test
    public void testRemoveFromMapUnhealthy() {
        final String selectorId = "removeFromMapUnhealthyTest";
        Upstream upstream = Upstream.builder()
                .url("unhealthy-to-remove:8080")
                .build();

        // Add to unhealthy map
        healthCheckTask.putToMap(healthCheckTask.getUnhealthyUpstream(), selectorId, upstream);
        assertThat(healthCheckTask.getUnhealthyUpstream().get(selectorId).size(), is(1));

        // Remove from unhealthy map
        healthCheckTask.removeFromMap(healthCheckTask.getUnhealthyUpstream(), selectorId, upstream);
        assertTrue(!healthCheckTask.getUnhealthyUpstream().containsKey(selectorId)
                || healthCheckTask.getUnhealthyUpstream().get(selectorId).isEmpty());
    }

    /**
     * Test moving upstream between healthy and unhealthy maps using public methods.
     */
    @Test
    public void testMoveUpstreamBetweenMaps() {
        final String selectorId = "moveBetweenMapsTest";
        Upstream upstream = Upstream.builder()
                .url("moving-upstream:8080")
                .build();
        upstream.setHealthy(true);

        // Start in healthy map
        healthCheckTask.putToMap(healthCheckTask.getHealthyUpstream(), selectorId, upstream);
        assertThat(healthCheckTask.getHealthyUpstream().get(selectorId).size(), is(1));

        // Move to unhealthy map
        healthCheckTask.removeFromMap(healthCheckTask.getHealthyUpstream(), selectorId, upstream);
        healthCheckTask.putToMap(healthCheckTask.getUnhealthyUpstream(), selectorId, upstream);

        // Verify moved
        assertTrue(!healthCheckTask.getHealthyUpstream().containsKey(selectorId)
                || healthCheckTask.getHealthyUpstream().get(selectorId).isEmpty());
        assertThat(healthCheckTask.getUnhealthyUpstream().get(selectorId).size(), is(1));

        // Move back to healthy
        healthCheckTask.removeFromMap(healthCheckTask.getUnhealthyUpstream(), selectorId, upstream);
        healthCheckTask.putToMap(healthCheckTask.getHealthyUpstream(), selectorId, upstream);

        // Verify moved back
        assertThat(healthCheckTask.getHealthyUpstream().get(selectorId).size(), is(1));
        assertTrue(!healthCheckTask.getUnhealthyUpstream().containsKey(selectorId)
                || healthCheckTask.getUnhealthyUpstream().get(selectorId).isEmpty());

        // Clean up
        healthCheckTask.triggerRemoveAll(selectorId);
    }

    @Test
    @Timeout(20)
    public void configurationUpdateDoesNotWaitForPendingProbe(final TestReporter reporter) throws Exception {
        final String other = "unrelated-selector";
        try (PendingProbe fixture = new PendingProbe()) {
            fixture.probeDuring(() -> {
                final long start = System.nanoTime();
                fixture.manager.submit(other, List.of(failingEndpoint()));
                fixture.manager.removeByKey(other);
                reporter.publishEntry("unrelated submit and removal (us)", Long.toString(TimeUnit.NANOSECONDS.toMicros(System.nanoTime() - start)));
            });
            assertNull(fixture.manager.findAllUpstreamListBySelectorId(other));
            assertEquals(List.of(fixture.upstream), fixture.task.getUnhealthyUpstream().get(PendingProbe.SELECTOR));
        }
    }

    @Test
    @Timeout(20)
    public void lateProbeResultDoesNotReintroduceRemovedUpstream() throws Exception {
        try (PendingProbe fixture = new PendingProbe()) {
            fixture.probeDuring(() -> fixture.manager.removeByKey(PendingProbe.SELECTOR));
            assertNull(fixture.manager.findAllUpstreamListBySelectorId(PendingProbe.SELECTOR));
            assertNull(fixture.task.getUnhealthyUpstream().get(PendingProbe.SELECTOR));
        }
    }

    @Test
    @Timeout(20)
    public void lateProbeResultDoesNotOverrideReplacement() throws Exception {
        try (PendingProbe fixture = new PendingProbe()) {
            final Upstream replacement = failingEndpoint();
            fixture.probeDuring(() -> {
                fixture.manager.removeByKey(PendingProbe.SELECTOR);
                fixture.manager.submit(PendingProbe.SELECTOR, List.of(replacement));
            });
            assertSame(replacement, fixture.manager.findAllUpstreamListBySelectorId(PendingProbe.SELECTOR).get(0));
            assertNull(fixture.task.getUnhealthyUpstream().get(PendingProbe.SELECTOR));
            assertTrue(fixture.upstream.isHealthy());
        }
    }

    @Test
    @Timeout(20)
    public void disablingHealthCheckFencesPendingFailure() throws Exception {
        try (PendingProbe fixture = new PendingProbe()) {
            final Upstream disabled = failingEndpoint();
            disabled.setHealthCheckEnabled(false);
            fixture.probeDuring(() -> fixture.manager.submit(PendingProbe.SELECTOR, List.of(disabled)));
            assertSame(fixture.upstream, fixture.manager.findAllUpstreamListBySelectorId(PendingProbe.SELECTOR).get(0));
            assertFalse(fixture.upstream.isHealthCheckEnabled());
            assertTrue(fixture.upstream.isHealthy());
        }
    }

    @Test
    @Timeout(20)
    public void readinessAloneFencesPendingFailure() throws Exception {
        try (PendingProbe fixture = new PendingProbe()) {
            // Keep membership fixed: removing the endpoint as submit normally does would mask a missing ready bit.
            fixture.probeDuring(() -> fixture.task.withLock(() -> fixture.upstream.setReady(false)));
            assertTrue(fixture.upstream.isHealthy());
            assertEquals(0L, fixture.upstream.getLastUnhealthyTimestamp());
        }
    }

    @Test
    @Timeout(20)
    public void unchangedReapplicationDoesNotFencePendingProbe() throws Exception {
        try (PendingProbe fixture = new PendingProbe()) {
            final Upstream draining = Upstream.builder().url("draining").draining(true).build();
            fixture.manager.submit(PendingProbe.SELECTOR, List.of(fixture.upstream, draining));
            fixture.probeDuring(() -> fixture.manager.submit(PendingProbe.SELECTOR, List.of(failingEndpoint(), draining)));
            assertEquals(List.of(fixture.upstream), fixture.task.getUnhealthyUpstream().get(PendingProbe.SELECTOR));
            assertTrue(fixture.manager.findAllUpstreamListBySelectorId(PendingProbe.SELECTOR).isEmpty());
        }
    }

    private static Upstream failingEndpoint() {
        // checkUrl("") returns false before resolving a hostname or opening a socket.
        final Upstream upstream = Upstream.builder().protocol("http://").url("").build();
        upstream.setHealthy(true);
        return upstream;
    }

    /**
     * The observability counters added for #7647 must be populated after a synchronous round
     * completes, so operators can compare round duration, submitted probes and pending probes
     * against the configured checkInterval without adding a profiler to the runtime.
     */
    @Test
    @Timeout(30000)
    public void roundMetricsAreRecordedAfterRunCompletes() {
        final UpstreamCheckTask task = new UpstreamCheckTask(50000);
        task.setPoolSize(2);
        task.setCheckTimeout(500);
        task.schedule();

        final String selectorId = "metrics-round";
        for (int i = 0; i < 4; i++) {
            final Upstream upstream = Upstream.builder()
                    .url("127.0.0.1:" + (65000 + i))
                    .build();
            upstream.setHealthy(true);
            upstream.setLastHealthTimestamp(System.currentTimeMillis());
            task.triggerAddOne(selectorId, upstream);
        }

        final long before = task.getTotalRounds();
        task.run();

        assertTrue(task.getTotalRounds() > before, "totalRounds must advance after run()");
        assertTrue(task.getLastRoundDurationMillis() >= 0L, "duration must be non-negative");
        assertTrue(task.getLastRoundSubmittedChecks() >= 4,
                "submitted probes must cover every registered upstream, got " + task.getLastRoundSubmittedChecks());
        assertTrue(task.getLastRoundPendingChecks() >= 0, "pending probes must be non-negative");
        assertTrue(task.getLastRoundCompletedAtMillis() > 0L, "completion timestamp must be set");
        assertTrue(task.getTotalSubmittedChecks() >= task.getLastRoundSubmittedChecks(),
                "cumulative submitted must include the last round");
        assertTrue(task.getLastRoundOldestHealthStateMillis() >= 0L,
                "oldest health-state age must be non-negative");

        task.triggerRemoveAll(selectorId);
    }

    /**
     * An empty population still completes a round and updates the round counter, so operators
     * can distinguish "task not running" from "task running with nothing to check".
     */
    @Test
    @Timeout(10000)
    public void emptyPopulationStillRecordsRoundCompletion() {
        final UpstreamCheckTask task = new UpstreamCheckTask(50000);
        task.setPoolSize(1);
        task.schedule();

        final long before = task.getTotalRounds();
        task.run();

        assertTrue(task.getTotalRounds() > before, "round counter must advance even with no upstreams");
        assertTrue(task.getLastRoundDurationMillis() >= 0L, "duration must be non-negative");
        assertTrue(task.getLastRoundSubmittedChecks() == 0, "no probes should be submitted for an empty population");
        assertTrue(task.getLastRoundPendingChecks() == 0, "no probes should be pending for an empty population");
        assertTrue(task.getLastRoundMaxEndpointLatencyMillis() == 0L,
                "endpoint latency must stay zero when no probe ran");
    }

    /**
     * Upstreams registered with a stale {@code lastHealthTimestamp} must surface through
     * {@code lastRoundOldestHealthStateMillis}, so the metric actually reflects health-state age
     * instead of collapsing to zero.
     */
    @Test
    @Timeout(10000)
    public void oldestHealthStateAgeReflectsStaleTimestamp() {
        final UpstreamCheckTask task = new UpstreamCheckTask(50000);
        task.setPoolSize(1);
        task.schedule();

        final String selectorId = "metrics-stale";
        // Use a blank URL so checkUrl() returns false without any network I/O. A fixed port such as
        // 127.0.0.1:65100 would let an unrelated listener flip the probe to pass and refresh the
        // timestamp, making the stale-age assertion flaky.
        final Upstream stale = Upstream.builder().url("").build();
        stale.setHealthy(true);
        // Pretend the last successful probe happened 5 seconds ago.
        stale.setLastHealthTimestamp(System.currentTimeMillis() - 5_000L);
        task.triggerAddOne(selectorId, stale);

        task.run();

        assertTrue(task.getLastRoundOldestHealthStateMillis() >= 4_000L,
                "oldest health-state age must reflect the stale timestamp, got "
                        + task.getLastRoundOldestHealthStateMillis());

        task.triggerRemoveAll(selectorId);
    }

    /**
     * An unexpected failure inside one probe (for example a runtime exception from an underlying
     * resolver) must stay confined to its own endpoint: the round still applies every other probe
     * result, still clears its bookkeeping, and the endpoint transitions like any other failed probe
     * (#8138). Removing it afterwards must not disturb later rounds.
     *
     * <p>Since #8796 malformed URLs are parsed up front and return {@code false} instead of
     * throwing, so the batch also has to keep treating them as ordinary failed probes.
     */
    @Test
    @Timeout(30000)
    public void exceptionalProbeDoesNotPoisonLaterRounds() {
        final UpstreamCheckTask task = new UpstreamCheckTask(50000);
        task.setPoolSize(2);
        task.setCheckTimeout(500);
        task.schedule();

        final String selectorId = "future-isolation";
        // "notaport" is unparsable: since #8796 checkUrl returns false for it instead of throwing,
        // so this endpoint must fail as an ordinary probe rather than an exceptional future.
        final Upstream malformed = Upstream.builder().url("127.0.0.1:notaport").build();
        malformed.setHealthy(true);
        // An ordinary failed probe that must still be applied in the same round.
        final Upstream unreachable = Upstream.builder().url("127.0.0.1:65400").build();
        unreachable.setHealthy(true);
        task.triggerAddOne(selectorId, malformed);
        task.triggerAddOne(selectorId, unreachable);

        task.run();

        assertFalse(task.getCheckStarted().get(), "the round must release its guard");
        assertTrue(task.getUnhealthyUpstream().getOrDefault(selectorId, List.of()).contains(unreachable),
                "the failed probe must leave the healthy pool even though another probe threw");
        assertFalse(task.getHealthyUpstream().getOrDefault(selectorId, List.of()).contains(unreachable),
                "the failed probe must not stay in the healthy pool");
        assertTrue(task.getUnhealthyUpstream().getOrDefault(selectorId, List.of()).contains(malformed),
                "the malformed endpoint must transition out of the healthy pool as a failed probe");

        task.triggerRemoveOne(selectorId, malformed);
        final long roundsBefore = task.getTotalRounds();
        task.run();

        assertTrue(task.getTotalRounds() > roundsBefore, "a later round must still complete");
        assertFalse(task.getHealthyUpstream().getOrDefault(selectorId, List.of()).contains(malformed),
                "the removed malformed endpoint must not be reintroduced by a later round");
        assertTrue(task.getUnhealthyUpstream().getOrDefault(selectorId, List.of()).contains(unreachable),
                "the later round must keep applying probe results");

        task.triggerRemoveAll(selectorId);
    }

    /**
     * A future that fails before it can produce a result (for example a cancelled or rejected task)
     * must be skipped without hiding the results of the futures around it, and the round must still
     * clear its bookkeeping so the next round starts from an empty list.
     */
    @Test
    @Timeout(10000)
    @SuppressWarnings("unchecked")
    public void failedFutureIsSkippedAndBookkeepingIsCleared() throws Exception {
        final UpstreamCheckTask task = new UpstreamCheckTask(50000);
        final Field futuresField = UpstreamCheckTask.class.getDeclaredField("futures");
        futuresField.setAccessible(true);
        final List<CompletableFuture<?>> futures = (List<CompletableFuture<?>>) futuresField.get(task);
        futures.add(CompletableFuture.failedFuture(new IllegalStateException("probe setup failed")));

        final String selectorId = "future-skip";
        final Upstream recovered = Upstream.builder().url("").healthCheckEnabled(false).build();
        task.putToMap(task.getUnhealthyUpstream(), selectorId, recovered);

        task.run();

        assertTrue(task.getHealthyUpstream().getOrDefault(selectorId, List.of()).contains(recovered),
                "a healthy result after a failed future must still be applied");
        assertTrue(futures.isEmpty(), "the round must always clear its futures, got " + futures.size());

        task.triggerRemoveAll(selectorId);
    }

    /**
     * A health-check-disabled upstream that is already healthy never gets its {@code lastHealthTimestamp}
     * written, so it stays at the primitive default {@code 0}. Without a guard the oldest-health-state
     * metric would report {@code now - 0}, an epoch-sized (~56 years) age that hides every real
     * observation. The metric must skip such never-measured entries and report a small age instead.
     */
    @Test
    @Timeout(10000)
    public void oldestHealthStateAgeSkipsNeverMeasuredUpstream() {
        final UpstreamCheckTask task = new UpstreamCheckTask(50000);
        task.setPoolSize(1);
        task.schedule();

        final String selectorId = "metrics-disabled";
        final Upstream disabled = Upstream.builder().url("").healthCheckEnabled(false).build();
        // Healthy + disabled short-circuits the probe in check() without ever writing a timestamp.
        disabled.setHealthy(true);
        task.triggerAddOne(selectorId, disabled);

        task.run();

        final long age = task.getLastRoundOldestHealthStateMillis();
        assertTrue(age < TimeUnit.MINUTES.toMillis(1),
                "never-measured upstream must be skipped, not reported as an epoch-sized age, got " + age);

        task.triggerRemoveAll(selectorId);
    }

    /**
     * Rounds must be re-entrant safe: a second {@code run()} invocation resets the per-round
     * scratch counters so the exposed metrics never leak values from the previous round.
     */
    @Test
    @Timeout(30000)
    public void perRoundCountersAreResetBetweenRounds() {
        final UpstreamCheckTask task = new UpstreamCheckTask(50000);
        task.setPoolSize(2);
        task.setCheckTimeout(500);
        task.schedule();

        final String selectorId = "metrics-reset";
        final Upstream upstream = Upstream.builder().url("127.0.0.1:65200").build();
        upstream.setHealthy(true);
        upstream.setLastHealthTimestamp(System.currentTimeMillis());
        task.triggerAddOne(selectorId, upstream);

        task.run();
        final int firstSubmitted = task.getLastRoundSubmittedChecks();
        final long firstRounds = task.getTotalRounds();
        assertTrue(firstSubmitted >= 1, "first round must submit at least one probe");

        task.triggerRemoveAll(selectorId);
        task.run();

        assertTrue(task.getTotalRounds() > firstRounds, "round counter must advance across runs");
        assertTrue(task.getLastRoundSubmittedChecks() == 0,
                "second round must not carry over submitted count from the first round");
    }

    private static final class PendingProbe implements AutoCloseable {

        private static final String SELECTOR = "pending-probe-selector";

        private final UpstreamCacheManager manager;

        private final UpstreamCheckTask task;

        private final Upstream upstream = failingEndpoint();

        private final BlockingQueue<Runnable> probes = new LinkedBlockingQueue<>();

        private final ExecutorService threads = Executors.newFixedThreadPool(2);

        private PendingProbe() throws ReflectiveOperationException {
            final ShenyuConfig.UpstreamCheck config = new ShenyuConfig.UpstreamCheck();
            config.setEnabled(true);
            manager = new UpstreamCacheManager(config);
            final Field taskField = UpstreamCacheManager.class.getDeclaredField("task");
            taskField.setAccessible(true);
            task = (UpstreamCheckTask) taskField.get(manager);
            final Field executor = UpstreamCheckTask.class.getDeclaredField("executor");
            executor.setAccessible(true);
            executor.set(task, (Executor) probes::add);
            manager.submit(SELECTOR, List.of(upstream));
        }

        private void probeDuring(final Runnable update) throws Exception {
            final Future<?> round = threads.submit(task);
            final Runnable probe = probes.poll(5, TimeUnit.SECONDS);
            assertNotNull(probe, "the round must submit its probe before the update");
            try {
                threads.submit(update).get(5, TimeUnit.SECONDS);
            } finally {
                probe.run();
                round.get(5, TimeUnit.SECONDS);
            }
        }

        @Override
        public void close() {
            threads.shutdownNow();
            manager.removeByKey(SELECTOR);
        }
    }
}

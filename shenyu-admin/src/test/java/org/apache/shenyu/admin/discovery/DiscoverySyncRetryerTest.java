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

import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.common.exception.ShenyuException;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.springframework.dao.DataAccessResourceFailureException;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Delayed;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link DiscoverySyncRetryer}.
 */
class DiscoverySyncRetryerTest {

    private final List<String> synchronizedIds = new ArrayList<>();

    private final Map<String, RuntimeException> failures = new HashMap<>();

    private Runnable duringRetry = () -> { };

    private final DiscoverySyncRetryer retryer = new DiscoverySyncRetryer(discoveryId -> {
        synchronizedIds.add(discoveryId);
        duringRetry.run();
        if (failures.containsKey(discoveryId)) {
            throw failures.get(discoveryId);
        }
        return !"busy".equals(discoveryId);
    });

    @AfterEach
    void tearDown() {
        retryer.close();
    }

    @Test
    void testStartupScanRetriesWhenDatabaseIsUnavailable() {
        retryer.recover(() -> {
            throw new DataAccessResourceFailureException("database is down");
        }, false);
        assertEquals(10, takeScheduledDelay());
    }

    @Test
    void testClusterRecoveryRunsOffTheElectionThread() throws InterruptedException {
        Thread election = Thread.currentThread();
        CountDownLatch recovered = new CountDownLatch(1);
        retryer.recover(() -> {
            if (Thread.currentThread() != election) {
                recovered.countDown();
            }
        }, true);
        assertTrue(recovered.await(5, TimeUnit.SECONDS));
    }

    @Test
    void testRetryKeepsOnlyTheDiscoveriesThatAreStillUnavailable() {
        failures.put("registry-down", new ShenyuException("registry is down"));
        failures.put("database-down", new DataAccessResourceFailureException("database is down"));
        retryer.retryLater(Arrays.asList("healthy", "registry-down", "database-down", "busy"));
        assertEquals(Arrays.asList("busy", "database-down", "healthy", "registry-down"), retry());
        assertEquals(Arrays.asList("busy", "database-down", "registry-down"), retry());
        failures.clear();
        assertEquals(Arrays.asList("busy", "database-down", "registry-down"), retry());
        assertEquals(Collections.singletonList("busy"), retry());
    }

    @Test
    void testRetryDropsAPermanentFailure() {
        failures.put("broken", new IllegalStateException("broken configuration"));
        failures.put("misconfigured", new ShenyuAdminException("before start ProxySelector you need init DiscoveryId=misconfigured"));
        retryer.retryLater(Arrays.asList("broken", "healthy", "misconfigured"));
        assertEquals(Arrays.asList("broken", "healthy", "misconfigured"), retry());
        assertEquals(Collections.emptyList(), retry());
    }

    @Test
    void testDelayGrowsWhileADiscoveryIsPending() {
        retryer.retryLater(Collections.singletonList("busy"));
        for (long expected : new long[] {10, 20, 40, 80, 120, 120}) {
            assertEquals(expected, takeScheduledDelay());
            retry();
        }
        failures.put("busy", new IllegalStateException("not pending any more"));
        takeScheduledDelay();
        retry();
        assertTrue(scheduledRetries().getQueue().isEmpty());
        retryer.retryLater(Collections.singletonList("busy"));
        assertEquals(10, takeScheduledDelay(), "The next outage must start with the initial delay");
    }

    @Test
    void testRetryStopsAfterTheLastAttempt() {
        retryer.retryLater(Collections.singletonList("busy"));
        for (int i = 0; i < 29; i++) {
            retry();
        }
        retryer.retryLater(Collections.singletonList("busy"));
        for (int i = 0; i < 30; i++) {
            assertEquals(Collections.singletonList("busy"), retry(), "A new failure must start a new count");
        }
        assertEquals(Collections.emptyList(), retry());
    }

    @Test
    void testRetryLaterDuringTheLastAttemptStartsANewCountForEveryDiscovery() {
        List<String> unavailable = Arrays.asList("busy", "registry-down");
        failures.put("registry-down", new ShenyuException("registry is down"));
        retryer.retryLater(unavailable);
        for (int i = 0; i < 29; i++) {
            retry();
        }
        duringRetry = () -> {
            duringRetry = () -> { };
            retryer.retryLater(unavailable);
        };
        assertEquals(unavailable, retry());
        for (int i = 0; i < 30; i++) {
            assertEquals(unavailable, retry(), "The failure during the last attempt must start a new count");
        }
        assertEquals(Collections.emptyList(), retry());
    }

    @Test
    void testRetryLaterDuringARetryIsScheduledAfterIt() {
        retryer.retryLater(Collections.singletonList("healthy"));
        takeScheduledDelay();
        duringRetry = () -> {
            duringRetry = () -> { };
            retryer.retryLater(Collections.singletonList("late"));
            assertTrue(scheduledRetries().getQueue().isEmpty(), "The delay must start when the running retry ends");
        };
        assertEquals(Collections.singletonList("healthy"), retry());
        assertEquals(1, scheduledRetries().getQueue().size());
        assertEquals(Collections.singletonList("late"), retry());
    }

    @Test
    void testRetryNowRetriesOnlyTheSelectedDiscoveryImmediately() throws InterruptedException {
        retryer.retryLater(Arrays.asList("busy", "healthy"));
        takeScheduledDelay();
        CountDownLatch retryStarted = new CountDownLatch(1);
        duringRetry = retryStarted::countDown;
        retryer.retryNow("busy");
        assertTrue(retryStarted.await(1, TimeUnit.SECONDS));
        assertEquals(Collections.singletonList("busy"), synchronizedIds);
    }

    @Test
    void testCloseDuringARetryStopsRetrying() {
        retryer.retryLater(Collections.singletonList("busy"));
        duringRetry = retryer::close;
        assertEquals(Collections.singletonList("busy"), retry());
        assertTrue(scheduledRetries().isShutdown());
        assertTrue(scheduledRetries().getQueue().isEmpty());
        retryer.retryLater(Collections.singletonList("late"));
        assertTrue(scheduledRetries().getQueue().isEmpty());
    }

    private List<String> retry() {
        synchronizedIds.clear();
        retryer.retry();
        Collections.sort(synchronizedIds);
        return new ArrayList<>(synchronizedIds);
    }

    private long takeScheduledDelay() {
        assertEquals(1, scheduledRetries().getQueue().size());
        // a part of the first second has passed already
        long delay = ((Delayed) scheduledRetries().getQueue().peek()).getDelay(TimeUnit.SECONDS) + 1;
        scheduledRetries().getQueue().clear();
        return delay;
    }

    private ScheduledThreadPoolExecutor scheduledRetries() {
        return (ScheduledThreadPoolExecutor) ReflectionTestUtils.getField(retryer, "executor");
    }
}

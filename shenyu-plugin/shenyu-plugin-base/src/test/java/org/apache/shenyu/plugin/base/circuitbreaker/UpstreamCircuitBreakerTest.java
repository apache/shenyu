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

package org.apache.shenyu.plugin.base.circuitbreaker;

import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.base.concurrency.AdaptiveConcurrencyRejectedException;
import org.junit.jupiter.api.Test;
import org.springframework.http.HttpStatus;
import org.springframework.web.server.ResponseStatusException;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.test.StepVerifier;

import java.lang.reflect.Field;
import java.util.List;
import java.util.Map;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.stream.IntStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test for {@link UpstreamCircuitBreaker}.
 */
public final class UpstreamCircuitBreakerTest {

    private static final String KEY = "selector:http://127.0.0.1:9090";



    @Test
    public void failoverLocalRejectOnHealthyUpstreamDoesNotOpenBreaker() {
        final Upstream upstream = Upstream.builder().url("http://localhost:8082").build();
        final String key = UpstreamCircuitBreaker.buildKey("selector-failover", upstream);
        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        try {
            // FAILOVER with a single admitted upstream: every attempt fails with the
            // gateway-local marker before reaching the network — must not count
            for (int i = 0; i < 6; i++) {
                StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(
                                Mono.error(new ShenyuLocalRejectException(HttpStatus.PAYLOAD_TOO_LARGE, "request entity is too large")), key))
                        .expectError(ShenyuLocalRejectException.class)
                        .verify();
            }
            assertTrue(breaker.isRequestAllowed(key), "failover-erased local rejections must not open the breaker");
        } finally {
            breaker.reset(key);
        }
    }

    @Test
    public void localRejectDoesNotRecordUpstreamFailure() {
        final Upstream upstream = Upstream.builder().url("http://localhost:8080").build();
        final String key = UpstreamCircuitBreaker.buildKey("selector-local-reject", upstream);
        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        try {
            // three gateway-local rejections must not open the breaker
            for (int i = 0; i < 3; i++) {
                StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(
                                Mono.error(new ShenyuLocalRejectException(HttpStatus.PAYLOAD_TOO_LARGE, "request entity is too large")), key))
                        .expectError(ShenyuLocalRejectException.class)
                        .verify();
            }
            assertTrue(breaker.isRequestAllowed(key), "gateway-local rejections must not count as upstream failures");

            // a plain upstream failure still records normally
            StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(Mono.error(new RuntimeException("upstream down")), key))
                    .expectError(RuntimeException.class)
                    .verify();

            // threshold genuine failures open the breaker (classification is not a blanket skip)
            for (int i = 0; i < 4; i++) {
                StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(Mono.error(new RuntimeException("upstream down")), key))
                        .expectError(RuntimeException.class)
                        .verify();
            }
            assertFalse(breaker.isRequestAllowed(key), "genuine upstream failures must still open the breaker");
        } finally {
            breaker.reset(key);
        }
    }

    @Test
    public void upstreamTimeout408StillRecordsFailure() {
        final Upstream upstream = Upstream.builder().url("http://localhost:8081").build();
        final String key = UpstreamCircuitBreaker.buildKey("selector-408", upstream);
        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        try {
            // 408 is emitted by the retry strategy for exhausted upstream timeouts — an
            // upstream failure that must keep counting (not a gateway-local rejection)
            for (int i = 0; i < 6; i++) {
                StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(
                                Mono.error(new ResponseStatusException(HttpStatus.REQUEST_TIMEOUT, "upstream timed out")), key))
                        .expectError(ResponseStatusException.class)
                        .verify();
            }
            assertFalse(breaker.isRequestAllowed(key), "408 upstream timeouts must still open the breaker");
        } finally {
            breaker.reset(key);
        }
    }

    @Test
    void inspectionsLeaveOneRecoveryPermitAcrossConcurrentReaders() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, 0);
        assertEquals("ORDINARY_ALLOWED", breaker.inspectAdmission(KEY).phase());
        breaker.recordFailure(KEY);
        IntStream.range(0, 100).parallel()
                .forEach(ignored -> assertEquals("PROBE_ELIGIBLE", breaker.inspectAdmission(KEY).phase()));
        assertNotNull(breaker.acquireHalfOpenProbe(KEY));
        assertEquals("PROBE_IN_FLIGHT", breaker.inspectAdmission(KEY).phase());
        assertNull(breaker.acquireHalfOpenProbe(KEY));
        assertEquals("PROBE_IN_FLIGHT", breaker.inspectAdmission(KEY).phase());

        UpstreamCircuitBreaker waiting = UpstreamCircuitBreaker.create(1, TimeUnit.HOURS.toMillis(1));
        waiting.recordFailure(KEY);
        UpstreamCircuitBreaker.Admission state = waiting.inspectAdmission(KEY);
        assertEquals("WAITING", state.phase());
        assertTrue(state.remainingWaitMillis() > 0);
    }

    @Test
    public void testRequestsAllowedByDefault() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(3, 100L);
        assertTrue(breaker.isRequestAllowed(KEY));
        assertFalse(breaker.isBlocking(KEY));
        assertFalse(breaker.tryAcquireHalfOpenProbe(KEY));
    }

    @Test
    public void testOpensAfterConsecutiveFailures() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(3, 100L);
        breaker.recordFailure(KEY);
        breaker.recordFailure(KEY);
        assertFalse(breaker.isBlocking(KEY));
        breaker.recordFailure(KEY);
        assertTrue(breaker.isBlocking(KEY));
        assertFalse(breaker.isRequestAllowed(KEY));
    }

    @Test
    public void testSuccessResetsConsecutiveFailures() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(3, 100L);
        breaker.recordFailure(KEY);
        breaker.recordFailure(KEY);
        breaker.recordSuccess(KEY);
        breaker.recordFailure(KEY);
        breaker.recordFailure(KEY);
        assertFalse(breaker.isBlocking(KEY));
        breaker.recordFailure(KEY);
        assertTrue(breaker.isBlocking(KEY));
    }

    @Test
    public void testSuccessClosesOpenBreaker() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, 100000L);
        breaker.recordFailure(KEY);
        assertTrue(breaker.isBlocking(KEY));
        breaker.recordSuccess(KEY);
        assertFalse(breaker.isBlocking(KEY));
        assertTrue(breaker.isRequestAllowed(KEY));
    }

    @Test
    public void testHalfOpenProbeAllowedAfterWaitWindow() throws InterruptedException {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, 100L);
        breaker.recordFailure(KEY);
        assertTrue(breaker.isBlocking(KEY));
        // within the wait window no probe is granted
        assertFalse(breaker.tryAcquireHalfOpenProbe(KEY));
        TimeUnit.MILLISECONDS.sleep(150L);
        assertFalse(breaker.isRequestAllowed(KEY));
        // the first caller is granted the single probe
        assertTrue(breaker.tryAcquireHalfOpenProbe(KEY));
        assertFalse(breaker.isRequestAllowed(KEY));
        // no second probe while the first one is in flight
        assertFalse(breaker.tryAcquireHalfOpenProbe(KEY));
        // a failed probe re-opens the breaker
        breaker.recordFailure(KEY);
        assertTrue(breaker.isBlocking(KEY));
    }

    @Test
    public void testSuccessfulProbeClosesBreaker() throws InterruptedException {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(2, 100L);
        breaker.recordFailure(KEY);
        breaker.recordFailure(KEY);
        assertTrue(breaker.isBlocking(KEY));
        TimeUnit.MILLISECONDS.sleep(150L);
        assertTrue(breaker.tryAcquireHalfOpenProbe(KEY));
        breaker.recordSuccess(KEY);
        assertFalse(breaker.isBlocking(KEY));
        // breaker fully recovered, a single new failure stays below the threshold
        breaker.recordFailure(KEY);
        assertFalse(breaker.isBlocking(KEY));
    }

    @Test
    public void testCancelledHalfOpenProbeReopensBreaker() throws Exception {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        breaker.reset(KEY);
        breaker.recordFailure(KEY);
        breaker.recordFailure(KEY);
        breaker.recordFailure(KEY);
        elapseWaitWindow(breaker);
        assertTrue(breaker.tryAcquireHalfOpenProbe(KEY));

        StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(Mono.never(), KEY))
                .thenCancel()
                .verify();
        assertFalse(breaker.tryAcquireHalfOpenProbe(KEY));

        StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(Mono.never(), KEY, true))
                .thenCancel()
                .verify();

        assertFalse(breaker.tryAcquireHalfOpenProbe(KEY));
        elapseWaitWindow(breaker);
        assertTrue(breaker.tryAcquireHalfOpenProbe(KEY));
        breaker.reset(KEY);
    }

    @Test
    public void testDefaultOutcomeRecordingIgnoresCancellation() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        breaker.reset(KEY);
        breaker.recordFailure(KEY);

        StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(Mono.never(), KEY))
                .thenCancel()
                .verify();
        breaker.recordFailure(KEY);

        assertTrue(breaker.isRequestAllowed(KEY));
        breaker.reset(KEY);
    }

    @Test
    public void testGrantedProbeSuccessAndFailureAreRecorded() throws Exception {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        breaker.reset(KEY);
        try {
            for (int index = 0; index < 3; index++) {
                breaker.recordFailure(KEY);
            }
            elapseWaitWindow(breaker);
            assertTrue(breaker.tryAcquireHalfOpenProbe(KEY));
            StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(Mono.error(new IllegalStateException("probe failed")), KEY, true))
                    .expectError(IllegalStateException.class).verify();
            assertFalse(breaker.tryAcquireHalfOpenProbe(KEY));
            elapseWaitWindow(breaker);
            assertTrue(breaker.tryAcquireHalfOpenProbe(KEY));
            StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(Mono.empty(), KEY, true)).verifyComplete();
            assertTrue(breaker.isRequestAllowed(KEY));
        } finally {
            breaker.reset(KEY);
        }
    }

    @Test
    public void testLocalRejectReleasesProbeWithoutConsumingWaitWindow() throws Exception {
        assertLocalRejectReleasesProbe(new ShenyuLocalRejectException(HttpStatus.PAYLOAD_TOO_LARGE, "request entity is too large"));
    }

    @Test
    public void testWrappedLocalPoolRejectionReleasesProbeWithoutConsumingWaitWindow() throws Exception {
        RuntimeException rejected = new LocalPoolRejectionException(new IllegalStateException("pool full"));
        assertLocalRejectReleasesProbe(new IllegalStateException(rejected));
    }

    private void assertLocalRejectReleasesProbe(final RuntimeException rejection) throws Exception {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        breaker.reset(KEY);
        try {
            for (int index = 0; index < 3; index++) {
                breaker.recordFailure(KEY);
            }
            elapseWaitWindow(breaker);
            assertTrue(breaker.tryAcquireHalfOpenProbe(KEY));
            // an invalid probe: the gateway rejected the request before it reached the
            // upstream, so the slot is released and the breaker re-opens with the wait
            // window already elapsed
            StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(Mono.error(rejection), KEY, true))
                    .expectErrorMatches(error -> error == rejection)
                    .verify();
            // a fresh probe is granted immediately, without waiting another window
            assertTrue(breaker.tryAcquireHalfOpenProbe(KEY),
                    "a gateway-local probe rejection must release the slot without consuming the wait window");
        } finally {
            breaker.reset(KEY);
        }
    }

    @Test
    public void testGrantedProbeOutcomeCannotResolveReplacementProbe() throws Exception {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        breaker.reset(KEY);
        try {
            for (int index = 0; index < 3; index++) {
                breaker.recordFailure(KEY);
            }
            elapseWaitWindow(breaker);
            assertTrue(breaker.tryAcquireHalfOpenProbe(KEY));
            final Mono<Object> old = UpstreamCircuitBreaker.recordOutcome(Mono.empty(), KEY, true);
            breaker.recordFailure(KEY);
            elapseWaitWindow(breaker);
            assertTrue(breaker.tryAcquireHalfOpenProbe(KEY));
            final Mono<Object> current = UpstreamCircuitBreaker.recordOutcome(Mono.empty(), KEY, true);
            StepVerifier.create(old).verifyComplete();
            assertFalse(breaker.isRequestAllowed(KEY));
            StepVerifier.create(current).verifyComplete();
            assertTrue(breaker.isRequestAllowed(KEY));
        } finally {
            breaker.reset(KEY);
        }
    }

    private void elapseWaitWindow(final UpstreamCircuitBreaker breaker) throws Exception {
        Field breakersField = UpstreamCircuitBreaker.class.getDeclaredField("breakers");
        breakersField.setAccessible(true);
        ConcurrentMap<String, ?> breakers = (ConcurrentMap<String, ?>) breakersField.get(breaker);
        Object state = breakers.get(KEY);
        Field openedAtField = state.getClass().getDeclaredField("openedAtMillis");
        openedAtField.setAccessible(true);
        openedAtField.setLong(state, System.currentTimeMillis() - 60000L);
    }

    @Test
    public void testConcurrentFailuresOpenBreaker() throws InterruptedException {
        final int threads = 32;
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(3, 100_000L);
        ExecutorService executor = Executors.newFixedThreadPool(threads);
        CountDownLatch start = new CountDownLatch(1);
        CountDownLatch done = new CountDownLatch(threads);
        for (int i = 0; i < threads; i++) {
            executor.execute(() -> {
                try {
                    start.await();
                    breaker.recordFailure(KEY);
                } catch (InterruptedException ignored) {
                    Thread.currentThread().interrupt();
                } finally {
                    done.countDown();
                }
            });
        }
        start.countDown();
        assertTrue(done.await(10, TimeUnit.SECONDS));
        executor.shutdownNow();
        assertTrue(breaker.isBlocking(KEY));
    }

    @Test
    public void testOnlyOneConcurrentHalfOpenProbeGranted() throws InterruptedException {
        final int threads = 16;
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, 50L);
        breaker.recordFailure(KEY);
        TimeUnit.MILLISECONDS.sleep(100L);
        ExecutorService executor = Executors.newFixedThreadPool(threads);
        CountDownLatch start = new CountDownLatch(1);
        CountDownLatch done = new CountDownLatch(threads);
        AtomicInteger granted = new AtomicInteger();
        for (int i = 0; i < threads; i++) {
            executor.execute(() -> {
                try {
                    start.await();
                    if (breaker.tryAcquireHalfOpenProbe(KEY)) {
                        granted.incrementAndGet();
                    }
                } catch (InterruptedException ignored) {
                    Thread.currentThread().interrupt();
                } finally {
                    done.countDown();
                }
            });
        }
        start.countDown();
        assertTrue(done.await(10, TimeUnit.SECONDS));
        executor.shutdownNow();
        assertEquals(1, granted.get());
    }

    @Test
    public void testRecordOutcomeRecordsTerminalSignals() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        breaker.reset(KEY);
        StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(Mono.error(new IllegalStateException("upstream down")), KEY))
                .expectError(IllegalStateException.class)
                .verify();
        StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(Mono.just("ok"), KEY))
                .expectNext("ok")
                .verifyComplete();
        // one failure recorded and then reset by the success, so one more failure keeps the breaker closed
        breaker.recordFailure(KEY);
        breaker.recordFailure(KEY);
        assertFalse(breaker.isBlocking(KEY));
        breaker.reset(KEY);
    }

    @Test
    public void testPrimaryPoolRejectionDoesNotInheritStandbyFailureOrSuccess() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(3, 100L);
        breaker.reset(KEY);
        try {
            breaker.recordFailure(KEY);
            breaker.recordFailure(KEY);
            StepVerifier.create(breaker.trackOutcome(Mono.error(new IllegalStateException("standby down")), KEY, () -> true))
                    .expectError(IllegalStateException.class).verify();
            assertTrue(breaker.isRequestAllowed(KEY));
            StepVerifier.create(breaker.trackOutcome(Mono.empty(), KEY, () -> true)).verifyComplete();
            breaker.recordFailure(KEY);
            assertTrue(breaker.isBlocking(KEY));
        } finally {
            breaker.reset(KEY);
        }
    }

    @Test
    public void testStandbyPoolRejectionDoesNotHidePrimaryFailure() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(3, 100L);
        breaker.reset(KEY);
        try {
            breaker.recordFailure(KEY);
            breaker.recordFailure(KEY);
            StepVerifier.create(breaker.trackOutcome(
                            Mono.error(new LocalPoolRejectionException(new RuntimeException("standby pool full"))), KEY,
                            () -> false))
                    .expectError(LocalPoolRejectionException.class).verify();
            assertTrue(breaker.isBlocking(KEY));
        } finally {
            breaker.reset(KEY);
        }
    }

    @Test
    public void testWrappedLocalRejectionIsNeutralWithoutFailover() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        breaker.reset(KEY);
        try {
            breaker.recordFailure(KEY);
            breaker.recordFailure(KEY);
            RuntimeException wrapped = new IllegalStateException(new LocalPoolRejectionException(new RuntimeException("pool full")));
            StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(Mono.error(wrapped), KEY))
                    .expectErrorMatches(error -> error == wrapped).verify();
            assertFalse(breaker.isBlocking(KEY));
        } finally {
            breaker.reset(KEY);
        }
    }

    @Test
    public void testProbeCancellationReopensAndCanRecover() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, 0);
        breaker.recordFailure(KEY);
        UpstreamCircuitBreaker.HalfOpenProbe probe = breaker.acquireHalfOpenProbe(KEY);
        assertNotNull(probe);
        assertNull(breaker.acquireHalfOpenProbe(KEY));
        StepVerifier.create(probe.recordOutcome(Mono.never())).thenCancel().verify();
        assertTrue(breaker.isBlocking(KEY));
        UpstreamCircuitBreaker.HalfOpenProbe next = breaker.acquireHalfOpenProbe(KEY);
        assertNotNull(next);
        StepVerifier.create(next.recordOutcome(Mono.empty())).verifyComplete();
        assertTrue(breaker.isRequestAllowed(KEY));
    }

    @Test
    public void testProbeErrorAndSynchronousFailureReopen() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, 0);
        breaker.recordFailure(KEY);
        UpstreamCircuitBreaker.HalfOpenProbe probe = breaker.acquireHalfOpenProbe(KEY);
        StepVerifier.create(probe.recordOutcome(Mono.defer(() -> {
            throw new IllegalStateException("synchronous failure");
        }))).expectError(IllegalStateException.class).verify();
        assertNotNull(breaker.acquireHalfOpenProbe(KEY));
    }

    @Test
    public void testRemovedProbeCannotResurrectOrChangeReplacementState() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, 0);
        breaker.recordFailure(KEY);
        UpstreamCircuitBreaker.HalfOpenProbe removed = breaker.acquireHalfOpenProbe(KEY);
        breaker.reset(KEY);
        StepVerifier.create(removed.recordOutcome(Mono.error(new IllegalStateException()))).expectError().verify();
        assertTrue(breaker.isRequestAllowed(KEY));
        breaker.recordFailure(KEY);
        final UpstreamCircuitBreaker.HalfOpenProbe replacement = breaker.acquireHalfOpenProbe(KEY);
        StepVerifier.create(removed.recordOutcome(Mono.empty())).verifyComplete();
        assertFalse(breaker.isRequestAllowed(KEY));
        assertNull(breaker.acquireHalfOpenProbe(KEY));
        StepVerifier.create(replacement.recordOutcome(Mono.empty())).verifyComplete();
        assertTrue(breaker.isRequestAllowed(KEY));
    }

    @Test
    public void testStaleProbeCannotCompleteANewerProbe() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, 0);
        breaker.recordFailure(KEY);
        UpstreamCircuitBreaker.HalfOpenProbe old = breaker.acquireHalfOpenProbe(KEY);
        StepVerifier.create(old.recordOutcome(Mono.never())).thenCancel().verify();
        final UpstreamCircuitBreaker.HalfOpenProbe current = breaker.acquireHalfOpenProbe(KEY);
        StepVerifier.create(old.recordOutcome(Mono.empty())).verifyComplete();
        assertFalse(breaker.isRequestAllowed(KEY));
        assertNull(breaker.acquireHalfOpenProbe(KEY));
        StepVerifier.create(current.recordOutcome(Mono.empty())).verifyComplete();
        assertTrue(breaker.isRequestAllowed(KEY));
    }

    @Test
    public void testLateOrdinaryOutcomesCannotResolveProbeOrDamageRecovery() throws Exception {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        breaker.reset(KEY);
        Sinks.Empty<Void> success = Sinks.empty();
        Sinks.Empty<Void> failure = Sinks.empty();
        UpstreamCircuitBreaker.recordOutcome(success.asMono(), KEY).subscribe();
        UpstreamCircuitBreaker.recordOutcome(failure.asMono(), KEY).subscribe(ignored -> { }, ignored -> { });
        try {
            for (int index = 0; index < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD; index++) {
                breaker.recordFailure(KEY);
            }
            Field statesField = UpstreamCircuitBreaker.class.getDeclaredField("breakers");
            statesField.setAccessible(true);
            Object state = ((Map<?, ?>) statesField.get(breaker)).get(KEY);
            Field openedAt = state.getClass().getDeclaredField("openedAtMillis");
            openedAt.setAccessible(true);
            openedAt.setLong(state, System.currentTimeMillis() - 60000L);
            UpstreamCircuitBreaker.HalfOpenProbe probe = breaker.acquireHalfOpenProbe(KEY);
            assertNotNull(probe);
            success.tryEmitEmpty();
            assertFalse(breaker.isRequestAllowed(KEY));
            assertNull(breaker.acquireHalfOpenProbe(KEY));
            StepVerifier.create(probe.recordOutcome(Mono.empty())).verifyComplete();
            failure.tryEmitError(new IllegalStateException("old request"));
            breaker.recordFailure(KEY);
            breaker.recordFailure(KEY);
            assertTrue(breaker.isRequestAllowed(KEY));
        } finally {
            breaker.reset(KEY);
        }
    }

    @Test
    public void testBuildKeyUsesSelectorIdAndDomain() {
        Upstream upstream = Upstream.builder().protocol("http://").url("127.0.0.1:9090").build();
        assertEquals("selector:http://127.0.0.1:9090", UpstreamCircuitBreaker.buildKey("selector", upstream));
    }

    @Test
    public void testResetClearsState() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, 100000L);
        breaker.recordFailure(KEY);
        assertTrue(breaker.isBlocking(KEY));
        breaker.reset(KEY);
        assertFalse(breaker.isBlocking(KEY));
    }

    @Test
    public void testResetSelectorClearsOnlyThatSelectorsState() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, 100000L);
        String first = UpstreamCircuitBreaker.buildKey("selector-a", Upstream.builder().url("http://a:8080").build());
        String second = UpstreamCircuitBreaker.buildKey("selector-b", Upstream.builder().url("http://b:8080").build());
        breaker.recordFailure(first);
        breaker.recordFailure(second);

        breaker.resetSelector("selector-a");

        assertFalse(breaker.isBlocking(first));
        assertTrue(breaker.isBlocking(second));
        breaker.reset(second);
    }

    @Test
    public void testMultipleKeysAreIndependent() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, 100000L);
        List<String> keys = List.of("selector-a:http://a:8080", "selector-b:http://b:8080");
        breaker.recordFailure(keys.get(0));
        assertTrue(breaker.isBlocking(keys.get(0)));
        assertFalse(breaker.isBlocking(keys.get(1)));
    }

    @Test
    public void testEvictRemovedCleansRetiredInstanceIdsWithoutDroppingActiveOne() {
        UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(1, 100000L);
        Upstream oldPod = Upstream.builder().protocol("http://").url("10.0.0.1:8080").instanceId("pod-1").build();
        Upstream newPod = Upstream.builder().protocol("http://").url("10.0.0.1:8080").instanceId("pod-2").build();
        String oldKey = UpstreamCircuitBreaker.buildKey("sel", oldPod);
        String newKey = UpstreamCircuitBreaker.buildKey("sel", newPod);
        breaker.recordFailure(oldKey);
        breaker.recordFailure(newKey);

        breaker.evictRemoved("sel", List.of(newPod));
        assertFalse(breaker.isBlocking(oldKey));
        assertTrue(breaker.isBlocking(newKey));

        breaker.evictRemoved("sel", List.of());
        assertFalse(breaker.isBlocking(newKey));
    }

    @Test
    public void adaptiveConcurrencyRejectedExceptionDoesNotOpenOrResetBreaker() throws Exception {
        final Upstream upstream = Upstream.builder().url("http://localhost:8088").build();
        final String key = UpstreamCircuitBreaker.buildKey("selector-concurrency-reject", upstream);
        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        try {
            // Seed DEFAULT_FAILURE_THRESHOLD - 1 genuine upstream failures (one shy of opening).
            for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD - 1; i++) {
                StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(
                                Mono.error(new RuntimeException("upstream error")), key))
                        .expectError(RuntimeException.class)
                        .verify();
            }
            assertTrue(breaker.isRequestAllowed(key));

            // AdaptiveConcurrencyRejectedException neither increments failures nor resets the existing streak.
            for (int i = 0; i < 6; i++) {
                StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(
                                Mono.error(new AdaptiveConcurrencyRejectedException("svc", 503)), key))
                        .expectError(AdaptiveConcurrencyRejectedException.class)
                        .verify();
            }
            assertTrue(breaker.isRequestAllowed(key), "Local concurrency rejections must not open the breaker");

            // One more genuine failure must immediately trip the breaker (streak was preserved).
            StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(
                            Mono.error(new RuntimeException("final upstream error")), key))
                    .expectError(RuntimeException.class)
                    .verify();
            assertFalse(breaker.isRequestAllowed(key), "Failure streak must not be cleared by local rejections");

            // Move breaker past halfOpenWaitMillis so a HalfOpenProbe can be acquired.
            Field statesField = UpstreamCircuitBreaker.class.getDeclaredField("breakers");
            statesField.setAccessible(true);
            Object state = ((Map<?, ?>) statesField.get(breaker)).get(key);
            Field openedAt = state.getClass().getDeclaredField("openedAtMillis");
            openedAt.setAccessible(true);
            openedAt.setLong(state, System.currentTimeMillis() - 60_000L);

            // Half-open probe locally rejected by adaptive concurrency releases the probe slot without re-opening.
            UpstreamCircuitBreaker.HalfOpenProbe rejectedProbe = breaker.acquireHalfOpenProbe(key);
            assertNotNull(rejectedProbe);
            StepVerifier.create(rejectedProbe.recordOutcome(
                            Mono.error(new AdaptiveConcurrencyRejectedException("svc", 429))))
                    .expectError(AdaptiveConcurrencyRejectedException.class)
                    .verify();

            // Because the rejected probe released cleanly, another request can acquire a fresh probe and recover.
            UpstreamCircuitBreaker.HalfOpenProbe recoveryProbe = breaker.acquireHalfOpenProbe(key);
            assertNotNull(recoveryProbe, "Rejected half-open probe must release the slot instead of stalling recovery");
            StepVerifier.create(recoveryProbe.recordOutcome(Mono.empty())).verifyComplete();
            assertTrue(breaker.isRequestAllowed(key));
        } finally {
            breaker.reset(key);
        }
    }

    @Test
    public void recordOutcomeWithShouldRecordFalseSkipsSuccessAndFailure() {
        final Upstream upstream = Upstream.builder().url("http://localhost:8089").build();
        final String key = UpstreamCircuitBreaker.buildKey("selector-should-record", upstream);
        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.getInstance();
        try {
            // Seed DEFAULT_FAILURE_THRESHOLD - 1 genuine upstream failures (one shy of opening).
            for (int i = 0; i < UpstreamCircuitBreaker.DEFAULT_FAILURE_THRESHOLD - 1; i++) {
                StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(
                                Mono.error(new RuntimeException("upstream error")), key, () -> true))
                        .expectError(RuntimeException.class)
                        .verify();
            }

            // Completion with shouldRecord=false must NOT reset the failure streak.
            StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(Mono.empty(), key, () -> false))
                    .verifyComplete();
            // Error with shouldRecord=false must NOT trip the breaker.
            StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(
                            Mono.error(new RuntimeException("ignored error")), key, () -> false))
                    .expectError(RuntimeException.class)
                    .verify();
            assertTrue(breaker.isRequestAllowed(key), "Ignored error with shouldRecord=false must not open breaker");

            // One genuine failure with shouldRecord=true completes DEFAULT_FAILURE_THRESHOLD and opens the breaker.
            StepVerifier.create(UpstreamCircuitBreaker.recordOutcome(
                            Mono.error(new RuntimeException("real failure")), key, () -> true))
                    .expectError(RuntimeException.class)
                    .verify();
            assertFalse(breaker.isRequestAllowed(key), "Completion with shouldRecord=false must not reset streak");
        } finally {
            breaker.reset(key);
        }
    }

    @Test
    public void trackOutcomeFourArgHandlesNullSuppliersAndFailoverPrecedence() {
        final Upstream upstream = Upstream.builder().url("http://localhost:8090").build();
        final String key = UpstreamCircuitBreaker.buildKey("selector-four-arg", upstream);
        final UpstreamCircuitBreaker breaker = UpstreamCircuitBreaker.create(2, 10000L);
        try {
            // Null suppliers behave like ordinary tracking: local reject is skipped, genuine error counts.
            StepVerifier.create(breaker.trackOutcome(
                            Mono.error(new AdaptiveConcurrencyRejectedException("svc", 503)), key, null, null))
                    .expectError(AdaptiveConcurrencyRejectedException.class)
                    .verify();
            assertTrue(breaker.isRequestAllowed(key));
            StepVerifier.create(breaker.trackOutcome(
                            Mono.error(new RuntimeException("primary error")), key, null, null))
                    .expectError(RuntimeException.class)
                    .verify();
            assertTrue(breaker.isRequestAllowed(key));

            // shouldRecord=false takes precedence over initialLocalRejection=false for both failure and success.
            StepVerifier.create(breaker.trackOutcome(
                            Mono.error(new AdaptiveConcurrencyRejectedException("svc", 503)),
                            key, () -> false, () -> false))
                    .expectError(AdaptiveConcurrencyRejectedException.class)
                    .verify();
            StepVerifier.create(breaker.trackOutcome(Mono.empty(), key, () -> false, () -> false))
                    .verifyComplete();
            assertTrue(breaker.isRequestAllowed(key));

            // With shouldRecord=true, initialLocalRejection=false overrides standby local reject and trips breaker.
            StepVerifier.create(breaker.trackOutcome(
                            Mono.error(new AdaptiveConcurrencyRejectedException("svc", 503)),
                            key, () -> false, () -> true))
                    .expectError(AdaptiveConcurrencyRejectedException.class)
                    .verify();
            assertFalse(breaker.isRequestAllowed(key),
                    "Non-null initialLocalRejection=false must preserve primary-failure attribution");
        } finally {
            breaker.reset(key);
        }
    }
}

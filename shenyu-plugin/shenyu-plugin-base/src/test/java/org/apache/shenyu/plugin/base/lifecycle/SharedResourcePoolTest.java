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

package org.apache.shenyu.plugin.base.lifecycle;

import org.apache.shenyu.plugin.base.lifecycle.SharedResourcePool.LifecycleException;
import org.apache.shenyu.plugin.base.lifecycle.SharedResourcePool.Reason;
import org.junit.jupiter.api.Test;
import reactor.core.Disposable;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.core.scheduler.Scheduler;
import reactor.core.scheduler.Schedulers;
import reactor.test.StepVerifier;

import java.time.Duration;
import java.util.List;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutionException;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class SharedResourcePoolTest {

    private static final Duration WAIT = Duration.ofSeconds(5);

    private final ResourceIdentity a = key("a");

    private final ResourceIdentity b = key("b");

    private final ResourceIdentity c = key("c");

    @Test
    void acquiresOnSubscriptionAndSharesOnlyCompatibleResources() {
        AtomicInteger closes = new AtomicInteger();
        SharedResourcePool<String> pool = new SharedResourcePool<>(2, WAIT, value -> Mono.fromRunnable(closes::incrementAndGet));
        Flux<String> cold = pool.use("first", lease -> Mono.just(lease.resource()));
        StepVerifier.create(cold).expectErrorSatisfies(error -> reason(Reason.NO_ACTIVE, error)).verify();
        replace(pool, "first", a, "a");
        pool.replace("second", key("a"), () -> {
            throw new AssertionError("built twice");
        }, value -> { });
        StepVerifier.create(cold).expectNext("a").verifyComplete();
        pool.retire("second");
        replace(pool, "first", b, "b");
        StepVerifier.create(cold).expectNext("b").verifyComplete();
        pool.shutdown().block(WAIT);
        pool.shutdown().block(WAIT);
        assertEquals(2, closes.get());
    }

    @Test
    void admittedChildPinsRetiredGenerationUntilItTerminates() {
        Sinks.Empty<Void> childGate = Sinks.empty();
        Sinks.Empty<Void> closedA = Sinks.empty();
        AtomicReference<SharedResourcePool.Lease<String>> parent = new AtomicReference<>();
        SharedResourcePool<String> pool = new SharedResourcePool<>(2, WAIT, value -> Mono.fromRunnable(() -> {
            if ("a".equals(value)) {
                closedA.tryEmitEmpty();
            }
        }));
        replace(pool, "owner", a, "a");
        StepVerifier.create(pool.use("owner", lease -> {
            parent.set(lease);
            lease.useChild(value -> {
                assertEquals("a", value);
                return childGate.asMono();
            }).subscribe();
            return Mono.just("response");
        })).expectNext("response").verifyComplete();
        replace(pool, "owner", b, "b");
        reason(Reason.CAPACITY, assertThrows(LifecycleException.class, () -> replace(pool, "owner", c, "c")));
        assertEquals("b", pool.use("owner", lease -> Mono.just(lease.resource())).blockLast(WAIT));
        StepVerifier.create(parent.get().useChild(Mono::just)).expectError(LifecycleException.class).verify();
        childGate.tryEmitEmpty();
        closedA.asMono().block(WAIT);
        awaitResources(pool, 1);
        replace(pool, "owner", c, "c");
        pool.shutdown().block(WAIT);
    }

    @Test
    void aBackpressuredStreamPinsTheOriginalResourceThroughItsLastItem() {
        AtomicInteger closes = new AtomicInteger();
        SharedResourcePool<String> pool = new SharedResourcePool<>(2, WAIT, value -> Mono.fromRunnable(closes::incrementAndGet));
        replace(pool, "owner", a, "a");
        Flux<String> stream = pool.use("owner", lease -> Flux.range(1, 3).map(i -> lease.resource() + i));
        StepVerifier.create(stream, 0)
                .then(() -> replace(pool, "owner", b, "b"))
                .thenRequest(1).expectNext("a1")
                .then(() -> {
                    assertEquals(1, pool.snapshot().leases());
                    assertEquals(0, closes.get());
                })
                .thenRequest(2).expectNext("a2", "a3").verifyComplete();
        assertEquals("b", pool.use("owner", lease -> Mono.just(lease.resource())).blockLast(WAIT));
        pool.shutdown().block(WAIT);
        assertEquals(2, closes.get());
    }

    @Test
    void preparationFailureLeavesActiveBindingAndClosesOnlyCandidate() {
        AtomicInteger closed = new AtomicInteger();
        SharedResourcePool<String> pool = new SharedResourcePool<>(2, WAIT, value -> Mono.fromRunnable(closed::incrementAndGet));
        replace(pool, "owner", a, "active");
        LifecycleException build = assertThrows(LifecycleException.class, () -> pool.replace("owner", b,
                () -> {
                    throw new IllegalArgumentException("sensitive config");
                }, value -> { }));
        reason(Reason.PREPARATION_FAILED, build);
        assertFalse(build.toString().contains("sensitive"));
        assertEquals(0, closed.get());
        LifecycleException validation = assertThrows(LifecycleException.class, () -> pool.replace("owner", b, () -> "candidate",
                value -> {
                    throw new IllegalArgumentException("unhealthy");
                }));
        reason(Reason.PREPARATION_FAILED, validation);
        awaitResources(pool, 1);
        assertEquals(1, closed.get());
        assertEquals("active", pool.use("owner", lease -> Mono.just(lease.resource())).blockLast(WAIT));
        pool.shutdown().block(WAIT);
        assertEquals(2, closed.get());
    }

    @Test
    void explicitRevocationCancelsAllOwnersAndChildPublishers() {
        AtomicInteger upstreamCancels = new AtomicInteger();
        AtomicInteger errors = new AtomicInteger();
        AtomicInteger closes = new AtomicInteger();
        SharedResourcePool<String> pool = new SharedResourcePool<>(2, WAIT, value -> Mono.fromRunnable(closes::incrementAndGet));
        replace(pool, "one", a, "a");
        replace(pool, "two", a, "a");
        Flux<String> active = Flux.<String>never().doOnCancel(upstreamCancels::incrementAndGet);
        for (String owner : List.of("one", "two")) {
            pool.use(owner, lease -> {
                lease.useChild(value -> active).subscribe(ignored -> { }, error -> {
                    reason(Reason.REVOKED, error);
                    errors.incrementAndGet();
                });
                return active;
            }).subscribe(ignored -> { }, error -> {
                reason(Reason.REVOKED, error);
                errors.incrementAndGet();
            });
        }
        pool.revoke(a);
        pool.revoke(a);
        assertEquals(4, upstreamCancels.get());
        assertEquals(4, errors.get());
        StepVerifier.create(pool.use("one", lease -> Mono.just(lease.resource())))
                .expectErrorSatisfies(error -> reason(Reason.NO_ACTIVE, error)).verify();
        pool.shutdown().block(WAIT);
        assertEquals(1, closes.get());
    }

    @Test
    void securityReplacementWithdrawsEveryOldOwnerEvenWhenTheNewCandidateCannotActivate() {
        for (boolean full : List.of(false, true)) {
            Sinks.Empty<Void> closing = Sinks.empty();
            SharedResourcePool<String> pool = new SharedResourcePool<>(full ? 1 : 2, WAIT, value -> closing.asMono());
            replace(pool, "owner", a, "a");
            replace(pool, "other", a, "a");
            AtomicBoolean cancelled = new AtomicBoolean();
            pool.use("other", lease -> Mono.never().doOnCancel(() -> cancelled.set(true)))
                    .subscribe(ignored -> { }, error -> reason(Reason.REVOKED, error));
            LifecycleException rejected = assertThrows(LifecycleException.class, () -> pool.replace("owner", b, () -> "b", value -> {
                throw new IllegalArgumentException("invalid SDK settings");
            }, true));
            reason(full ? Reason.CAPACITY : Reason.PREPARATION_FAILED, rejected);
            assertTrue(cancelled.get());
            for (String owner : List.of("owner", "other")) {
                StepVerifier.create(pool.use(owner, lease -> Mono.just(lease.resource())))
                        .expectErrorSatisfies(error -> reason(Reason.NO_ACTIVE, error)).verify();
            }
            closing.tryEmitEmpty();
            pool.shutdown().block(WAIT);
        }
    }

    @Test
    void revokingAnActiveIdentitySupersedesItsOwnersConcurrentPreparations() throws Exception {
        SharedResourcePool<String> pool = new SharedResourcePool<>(2, WAIT, ignored -> Mono.empty());
        replace(pool, "owner", a, "a");
        CountDownLatch started = new CountDownLatch(1);
        CountDownLatch release = new CountDownLatch(1);
        CompletableFuture<Void> update = asyncReplace(pool, b, started, release);
        try {
            assertTrue(started.await(5, TimeUnit.SECONDS));
            pool.revoke(a);
            release.countDown();
            ExecutionException rejected = assertThrows(ExecutionException.class, () -> update.get(5, TimeUnit.SECONDS));
            reason(Reason.SUPERSEDED, rejected.getCause());
            StepVerifier.create(pool.use("owner", lease -> Mono.just(lease.resource())))
                    .expectErrorSatisfies(error -> reason(Reason.NO_ACTIVE, error)).verify();
        } finally {
            release.countDown();
            pool.shutdown().block(WAIT);
        }
    }

    @Test
    void shutdownRejectsNewWorkAndDisposesLatePreparedResource() throws Exception {
        CountDownLatch started = new CountDownLatch(1);
        CountDownLatch release = new CountDownLatch(1);
        AtomicInteger closes = new AtomicInteger();
        SharedResourcePool<String> pool = new SharedResourcePool<>(2, WAIT, value -> Mono.fromRunnable(closes::incrementAndGet));
        CompletableFuture<Void> update = asyncReplace(pool, b, started, release);
        try {
            assertTrue(started.await(5, TimeUnit.SECONDS));
            CompletableFuture<Void> shutdown = pool.shutdown().toFuture();
            assertFalse(shutdown.isDone());
            reason(Reason.SHUTDOWN, assertThrows(LifecycleException.class, () -> replace(pool, "next", c, "c")));
            release.countDown();
            assertThrows(ExecutionException.class, () -> update.get(5, TimeUnit.SECONDS));
            shutdown.get(5, TimeUnit.SECONDS);
            assertEquals(1, closes.get());
        } finally {
            release.countDown();
        }
    }

    @Test
    void boundedShutdownStillCleansTheResultOfAnUnresponsivePreparation() throws Exception {
        CountDownLatch started = new CountDownLatch(1);
        CountDownLatch release = new CountDownLatch(1);
        AtomicInteger closes = new AtomicInteger();
        SharedResourcePool<String> pool = new SharedResourcePool<>(1, Duration.ofMillis(100), value -> Mono.fromRunnable(closes::incrementAndGet));
        CompletableFuture<Void> update = asyncReplace(pool, b, started, release);
        try {
            assertTrue(started.await(5, TimeUnit.SECONDS));
            StepVerifier.create(pool.shutdown()).expectErrorSatisfies(error -> reason(Reason.CLOSE_TIMEOUT, error)).verify(WAIT);
            assertEquals(1, pool.snapshot().resources());
        } finally {
            release.countDown();
        }
        assertThrows(ExecutionException.class, () -> update.get(5, TimeUnit.SECONDS));
        awaitResources(pool, 0);
        assertEquals(1, closes.get());
        assertEquals(0, pool.snapshot().owners());
        StepVerifier.create(pool.shutdown()).expectErrorSatisfies(error -> reason(Reason.CLOSE_TIMEOUT, error)).verify();
    }

    @Test
    void shutdownTimeoutDoesNotDiscardQueuedRevocation() throws Exception {
        Scheduler worker = Schedulers.newBoundedElastic(1, 10, "shutdown-race");
        CountDownLatch release = new CountDownLatch(1);
        CountDownLatch cancelled = new CountDownLatch(1);
        CountDownLatch closed = new CountDownLatch(1);
        SharedResourcePool<String> pool = new SharedResourcePool<>(1, Duration.ofMillis(100),
                resource -> Mono.fromRunnable(closed::countDown), worker);
        replace(pool, "owner", a, "a");
        Disposable work = pool.use("owner", lease -> Mono.never().doOnCancel(cancelled::countDown))
                .subscribe(value -> { }, error -> reason(Reason.REVOKED, error));
        try {
            holdWorker(worker, release);
            StepVerifier.create(pool.shutdown()).expectErrorSatisfies(error -> reason(Reason.CLOSE_TIMEOUT, error)).verify(WAIT);
            assertEquals(1, pool.snapshot().leases());
            release.countDown();
            assertTrue(cancelled.await(5, TimeUnit.SECONDS));
            assertTrue(closed.await(5, TimeUnit.SECONDS));
            awaitResources(pool, 0);
        } finally {
            release.countDown();
            work.dispose();
            worker.dispose();
        }
    }

    @Test
    void cleanupTimeoutDoesNotDiscardQueuedPhysicalDisposal() throws Exception {
        Scheduler worker = Schedulers.newBoundedElastic(1, 10, "close-race");
        CountDownLatch release = new CountDownLatch(1);
        CountDownLatch closed = new CountDownLatch(1);
        SharedResourcePool<String> pool = new SharedResourcePool<>(1, Duration.ofMillis(100),
                resource -> Mono.fromRunnable(closed::countDown), worker);
        replace(pool, "owner", a, "a");
        try {
            holdWorker(worker, release);
            pool.retire("owner");
            org.awaitility.Awaitility.await().atMost(WAIT).until(() -> pool.snapshot().cleanupFailures() == 1);
            release.countDown();
            assertTrue(closed.await(5, TimeUnit.SECONDS));
            assertEquals(1, pool.snapshot().resources());
        } finally {
            release.countDown();
            worker.dispose();
        }
    }

    private void holdWorker(final Scheduler worker, final CountDownLatch release) throws InterruptedException {
        CountDownLatch started = new CountDownLatch(1);
        worker.schedule(() -> {
            started.countDown();
            try {
                release.await(5, TimeUnit.SECONDS);
            } catch (InterruptedException ex) {
                Thread.currentThread().interrupt();
            }
        });
        assertTrue(started.await(5, TimeUnit.SECONDS));
    }

    @Test
    void cancellationAndSynchronousSubscriptionFailureReleaseExactlyOnce() {
        AtomicInteger upstreamCancels = new AtomicInteger();
        AtomicInteger closes = new AtomicInteger();
        SharedResourcePool<String> pool = new SharedResourcePool<>(1, WAIT, value -> Mono.fromRunnable(closes::incrementAndGet));
        replace(pool, "owner", a, "a");
        StepVerifier.create(pool.use("owner", lease -> {
            throw new IllegalStateException("user operation");
        }))
                .expectErrorMessage("user operation").verify();
        Disposable active = pool.use("owner", lease -> Flux.never().doOnCancel(upstreamCancels::incrementAndGet)).subscribe();
        pool.retire("owner");
        assertEquals(0, closes.get());
        active.dispose();
        active.dispose();
        pool.shutdown().block(WAIT);
        assertEquals(1, closes.get());
        assertEquals(1, upstreamCancels.get());
    }

    @Test
    void retirementAndSupersessionCannotPublishAnEarlierPreparation() throws Exception {
        for (boolean delete : List.of(true, false)) {
            CountDownLatch started = new CountDownLatch(1);
            CountDownLatch release = new CountDownLatch(1);
            AtomicInteger closes = new AtomicInteger();
            SharedResourcePool<String> pool = new SharedResourcePool<>(3, WAIT, value -> Mono.fromRunnable(closes::incrementAndGet));
            replace(pool, "owner", a, "active");
            CompletableFuture<Void> update = asyncReplace(pool, b, started, release);
            try {
                assertTrue(started.await(5, TimeUnit.SECONDS));
                assertEquals("active", pool.use("owner", lease -> Mono.just(lease.resource())).blockLast(WAIT));
                if (delete) {
                    pool.retire("owner");
                } else {
                    replace(pool, "owner", c, "replacement");
                }
                release.countDown();
                assertThrows(ExecutionException.class, () -> update.get(5, TimeUnit.SECONDS));
                if (delete) {
                    StepVerifier.create(pool.use("owner", lease -> Mono.just(lease.resource()))).expectError(LifecycleException.class).verify();
                } else {
                    assertEquals("replacement", pool.use("owner", lease -> Mono.just(lease.resource())).blockLast(WAIT));
                }
                pool.shutdown().block(WAIT);
                assertEquals(delete ? 2 : 3, closes.get());
            } finally {
                release.countDown();
            }
        }
    }

    @Test
    void timedOutAndFailedCleanupHoldCapacityAndReportFixedOutcomes() {
        for (boolean timeout : List.of(false, true)) {
            AtomicBoolean eventLoop = new AtomicBoolean(true);
            AtomicInteger attempts = new AtomicInteger();
            SharedResourcePool<String> pool = new SharedResourcePool<>(1, Duration.ofMillis(100), value -> {
                attempts.incrementAndGet();
                eventLoop.set(Schedulers.isInNonBlockingThread());
                return timeout ? Mono.never() : Mono.error(new IllegalStateException("sensitive address"));
            });
            replace(pool, "owner", a, "a");
            pool.retire("owner");
            org.awaitility.Awaitility.await().atMost(WAIT).until(() -> pool.snapshot().cleanupFailures() == 1);
            assertEquals(1, pool.snapshot().resources());
            assertFalse(eventLoop.get());
            reason(Reason.CAPACITY, assertThrows(LifecycleException.class, () -> replace(pool, "owner", b, "b")));
            StepVerifier.create(pool.shutdown()).expectError(LifecycleException.class).verify();
            StepVerifier.create(pool.shutdown()).expectError(LifecycleException.class).verify();
            assertEquals(1, attempts.get());
            assertFalse(pool.snapshot().toString().contains("sensitive"));
        }
    }

    @Test
    void identityIncludesEveryIsolationDimensionAndHasNoDiagnosticValues() {
        ResourceIdentity.Security context = new ResourceIdentity.Security("tenant", "tls", "credentials");
        for (ResourceIdentity incompatible : List.of(
                new ResourceIdentity("other", "provider", "a", context, "opts"),
                new ResourceIdentity("ns", "other", "a", context, "opts"),
                new ResourceIdentity("ns", "provider", "b", context, "opts"),
                new ResourceIdentity("ns", "provider", "a", new ResourceIdentity.Security("other", "tls", "credentials"), "opts"),
                new ResourceIdentity("ns", "provider", "a", new ResourceIdentity.Security("tenant", "other", "credentials"), "opts"),
                new ResourceIdentity("ns", "provider", "a", new ResourceIdentity.Security("tenant", "tls", "other"), "opts"),
                new ResourceIdentity("ns", "provider", "a", context, "other"))) {
            assertNotEquals(a, incompatible);
        }
        assertEquals(a, key("a"));
        assertFalse(a.toString().contains("tenant"));
        assertFalse(context.toString().contains("credentials"));
    }

    private CompletableFuture<Void> asyncReplace(final SharedResourcePool<String> pool, final ResourceIdentity key,
                                                final CountDownLatch started, final CountDownLatch release) {
        return CompletableFuture.runAsync(() -> pool.replace("owner", key, () -> {
            started.countDown();
            try {
                assertTrue(release.await(5, TimeUnit.SECONDS));
            } catch (InterruptedException ex) {
                Thread.currentThread().interrupt();
                throw new IllegalStateException(ex);
            }
            return "prepared";
        }, value -> { }));
    }

    private void awaitResources(final SharedResourcePool<String> pool, final int count) {
        org.awaitility.Awaitility.await().atMost(WAIT).until(() -> pool.snapshot().resources() == count);
    }

    private static ResourceIdentity key(final String endpoint) {
        return new ResourceIdentity("ns", "provider", endpoint, new ResourceIdentity.Security("tenant", "tls", "credentials"), "opts");
    }

    private void replace(final SharedResourcePool<String> pool, final String owner, final ResourceIdentity key, final String resource) {
        pool.replace(owner, key, () -> resource, value -> { });
    }

    private void reason(final Reason expected, final Throwable error) {
        assertNotNull(error);
        assertEquals(expected, assertInstanceOf(LifecycleException.class, error).reason());
    }
}

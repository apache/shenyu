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

package org.apache.shenyu.plugin.grpc.cache;

import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.base.lifecycle.ResourceRetirementSource.References;
import org.apache.shenyu.plugin.grpc.client.ShenyuGrpcClient;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.lang.reflect.Field;
import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.concurrent.CompletableFuture;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.Function;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/** Resource observations use the registry clock and the real lifecycle transitions. */
class GrpcRetirementTest {

    private static final String ID = "selector-private";

    private static final String NAMESPACE = "scope-private";

    private final AtomicLong clock = new AtomicLong();

    private final References refs = mock(References.class);

    private final GrpcRetirement source = new GrpcRetirement(refs, clock::get);

    private final ShenyuGrpcClient first = mock(ShenyuGrpcClient.class);

    private final ShenyuGrpcClient second = mock(ShenyuGrpcClient.class);

    @SuppressWarnings("unchecked")
    private final Function<String, ShenyuGrpcClient> factory = mock(Function.class);

    private final GrpcClientRegistry registry = new GrpcClientRegistry(new ConcurrentHashMap<>(), factory, clock::get, Duration.ofSeconds(30), 2);

    private final SelectorData selector = new SelectorData();

    @BeforeEach
    void setup() {
        selector.setId(ID);
        selector.setPluginName("grpc");
        selector.setHandle("hidden");
        selector.setNamespaceId(NAMESPACE);
        source.bind(mock(ShenyuPlugin.class));
        when(factory.apply(ID)).thenReturn(first, second);
        when(refs.selectorRef(NAMESPACE, "grpc", ID)).thenReturn("ref");
        when(refs.handleDigest("hidden")).thenReturn("H1");
    }

    @Test
    void observesGraceFailuresAndTerminalHistoryIndependently() {
        when(first.activeCalls()).thenReturn(1);
        doThrow(new IllegalStateException("secret")).when(first).close();
        doThrow(new IllegalStateException("secret")).when(first).forceShutdown();
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        registry.remove(ID);
        registry.configure(1, 2);
        registry.init(ID, source.capture(ID, NAMESPACE, null));
        clock.set(TimeUnit.SECONDS.toNanos(12));
        List<Map<String, Object>> rows = rows();
        assertEquals(2, rows.size());
        Map<String, Object> old = rows.get(0);
        assertEquals("RETIRING", old.get("state"));
        assertEquals(1, old.get("activeCalls"));
        assertEquals(18000L, old.get("remainingGraceMs"));
        assertEquals(1, old.get("gracefulFailures"));
        assertEquals(0, old.get("forceAttempts"));
        assertEquals("H1", old.get("observedHandleDigest"));
        assertEquals("ACTIVE", rows.get(1).get("state"));
        assertEquals("UNKNOWN", rows.get(1).get("handleEvidence"));
        assertNotEquals(old.get("generationRef"), rows.get(1).get("generationRef"));
        clock.set(TimeUnit.SECONDS.toNanos(30));
        assertEquals(0L, rows().get(0).get("remainingGraceMs"));
        registry.reap();
        assertEquals(1, rows().get(0).get("forceFailures"));
        when(first.isTerminated()).thenReturn(true);
        registry.reap();
        clock.addAndGet(TimeUnit.SECONDS.toNanos(5));
        Map<String, Object> terminal = rows().get(0);
        assertEquals("TERMINATED", terminal.get("state"));
        assertEquals(30000L, terminal.get("retirementAgeMs"));
        assertEquals(1, terminal.get("forceAttempts"));
        assertFalse(terminal.toString().contains("secret"));
        clock.addAndGet(TimeUnit.MINUTES.toNanos(5));
        assertEquals(1, rows().size());
        assertEquals(1L, source.snapshot(() -> false).get("expired"));
    }

    @Test
    void lateCloseFailureUpdatesOnlyTheRemovedGeneration() {
        doAnswer(invocation -> {
            when(first.isTerminated()).thenReturn(true);
            registry.init(ID, source.capture(ID, NAMESPACE, null));
            assertEquals(true, rows().get(1).get("shutdownPending"));
            throw new IllegalStateException();
        }).when(first).close();
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        registry.remove(ID);
        assertEquals("ACTIVE", rows().get(1).get("state"));
        assertEquals("TERMINATED", rows().get(0).get("state"));
        assertEquals(1, rows().get(0).get("gracefulFailures"));
        assertEquals(false, rows().get(0).get("shutdownPending"));
    }

    @Test
    void exhaustionDoesNotMeanFailureOrTermination() {
        registry.configure(1, 1);
        registry.init(ID, source.capture(ID, NAMESPACE, null));
        registry.remove(ID);
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        assertEquals(1, rows().size());
        clock.incrementAndGet();
        for (int i = 0; i < 4; i++) {
            registry.reap();
        }
        assertEquals(2, rows().size());
        assertEquals(3, rows().get(0).get("forceAttempts"));
        assertEquals(0, rows().get(0).get("forceFailures"));
        assertEquals("RETIRING", rows().get(0).get("state"));
        assertEquals("H1", rows().get(1).get("observedHandleDigest"));
    }

    @Test
    void conflictDuringSamplingDiscardsRowsAlreadyCollected() {
        initPair();
        AtomicInteger checks = new AtomicInteger();
        Map<String, Object> snapshot = source.snapshot(() -> {
            if (checks.incrementAndGet() == 2) {
                registry.get(ID, source, "foreign");
            }
            return false;
        });
        assertEquals("CONTEXT_MISMATCH", snapshot.get("coverage"));
        assertEquals(List.of(), snapshot.get("generations"));
        assertEquals(1, rows().size());
    }

    @Test
    void closingDuringSamplingDiscardsTheOldIndex() {
        initPair();
        AtomicInteger checks = new AtomicInteger();
        Map<String, Object> snapshot = source.snapshot(() -> {
            if (checks.incrementAndGet() == 2) {
                source.close();
            }
            return false;
        });
        assertEquals("UNKNOWN", snapshot.get("coverage"));
        assertEquals(List.of(), snapshot.get("generations"));
        assertTrue(rows().isEmpty());
    }

    private void initPair() {
        when(factory.apply("other")).thenReturn(second);
        when(refs.selectorRef(NAMESPACE, "grpc", "other")).thenReturn("other-ref");
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        registry.init("other", source.capture("other", NAMESPACE, null));
    }

    @Test
    void exhaustionOutranksAnEarlierIdleGenerationWithoutFailures() {
        initPair();
        registry.remove(ID);
        registry.configure(1, 2);
        registry.remove("other");
        clock.incrementAndGet();
        for (int i = 0; i < 3; i++) {
            registry.reap();
        }
        List<Map<String, Object>> snapshot = rows();
        assertEquals("other-ref", snapshot.get(0).get("selectorRef"));
        assertEquals(true, snapshot.get(0).get("forceExhausted"));
        assertEquals(0, snapshot.get(0).get("forceFailures"));
        assertEquals(false, snapshot.get(1).get("forceExhausted"));
        when(second.isTerminated()).thenReturn(true);
        registry.reap();
        assertEquals("TERMINATED", rows().get(1).get("state"));
        assertEquals(true, rows().get(1).get("forceExhausted"));
    }

    @Test
    void reaperEvictsIdleHistoryWithoutAnotherTermination() throws Exception {
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        registry.remove(ID);
        when(first.isTerminated()).thenReturn(true);
        registry.reap();
        clock.set(TimeUnit.SECONDS.toNanos(299));
        registry.reap();
        assertEquals(1, rows().size());
        clock.set(TimeUnit.MINUTES.toNanos(5));
        assertTrue(rows().isEmpty());
        registry.reap();
        assertEquals(List.of(), readField(source, "history"));
        assertEquals(List.of(), readField(readField(source, "published"), "generations"));
        assertEquals(1L, source.snapshot(() -> false).get("expired"));
    }

    private Object readField(final Object target, final String name) throws ReflectiveOperationException {
        Field field = target.getClass().getDeclaredField(name);
        field.setAccessible(true);
        return field.get(target);
    }

    @Test
    void snapshotKeepsItsExpiryCountAndRowsTogetherWhenReapingOverlaps() throws Exception {
        CompletableFuture<Void> sampled = new CompletableFuture<>();
        CompletableFuture<Void> resume = new CompletableFuture<>();
        long beforeExpiry = TimeUnit.MINUTES.toNanos(5) - 1;
        GrpcRetirement observed = new GrpcRetirement(refs, () -> {
            long now = clock.get();
            if (now == beforeExpiry) {
                sampled.complete(null);
                resume.orTimeout(5, TimeUnit.SECONDS).join();
            }
            return now;
        });
        observed.bind(mock(ShenyuPlugin.class));
        registry.init(ID, observed.capture(ID, NAMESPACE, selector));
        registry.remove(ID);
        when(first.isTerminated()).thenReturn(true);
        registry.reap();
        clock.set(beforeExpiry);
        CompletableFuture<Map<String, Object>> snapshot = CompletableFuture.supplyAsync(() -> observed.snapshot(() -> false));
        try {
            sampled.get(5, TimeUnit.SECONDS);
            clock.incrementAndGet();
            registry.reap();
        } finally {
            resume.complete(null);
        }
        Map<String, Object> before = snapshot.get(5, TimeUnit.SECONDS);
        assertEquals(0L, before.get("expired"));
        assertEquals(1, ((List<?>) before.get("generations")).size());
        Map<String, Object> after = observed.snapshot(() -> false);
        assertEquals(1L, after.get("expired"));
        assertEquals(List.of(), after.get("generations"));
    }

    @Test
    void failingHistoryClockDoesNotInterruptReapingAndCloseUnregistersIt() {
        AtomicInteger attempts = new AtomicInteger();
        GrpcRetirement faulty = new GrpcRetirement(refs, () -> {
            attempts.incrementAndGet();
            throw new IllegalStateException("test-clock");
        });
        faulty.bind(mock(ShenyuPlugin.class));
        when(first.isTerminated()).thenReturn(true);
        registry.init(ID, faulty.capture(ID, NAMESPACE, selector));
        registry.remove(ID);
        registry.reap();
        assertEquals(1, attempts.get());
        registry.init(ID, source.capture(ID, NAMESPACE, null));
        registry.remove(ID);
        clock.set(TimeUnit.SECONDS.toNanos(31));
        registry.reap();
        assertEquals(2, attempts.get());
        assertEquals(1, rows().get(0).get("forceAttempts"));
        faulty.close();
        registry.reap();
        assertEquals(2, attempts.get());
        assertEquals(2, rows().get(0).get("forceAttempts"));
    }

    @Test
    void removingPendingSelectorsCountsEachDiscardedBindingOnce() {
        registry.setEnabled(false);
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        registry.remove(ID);
        registry.remove(ID);
        assertEquals(1L, source.snapshot(() -> false).get("dropped"));
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        registry.removePlugin();
        registry.setEnabled(true);
        assertEquals(2L, source.snapshot(() -> false).get("dropped"));
        assertTrue(rows().isEmpty());
    }

    @Test
    void normalTransitionsDoNotInvalidateOtherRows() {
        initPair();
        final long version = source.invalidationVersion();
        registry.remove(ID);
        when(first.isTerminated()).thenReturn(true);
        registry.reap();
        assertEquals(version, source.invalidationVersion());
        registry.get("other", source, "foreign");
        registry.get("other", source, "foreign");
        assertEquals(version + 1, source.invalidationVersion());
        assertEquals("TERMINATED", rows().get(0).get("state"));
    }

    @Test
    void mismatchSuppressesEvidenceWithoutChangingRouting() {
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        assertEquals("ref", source.selectorLink(selector).selectorRef());
        assertNull(source.selectorLink(new SelectorData()));
        assertSame(first, registry.get(ID, source, "another"));
        assertTrue(rows().isEmpty());
        assertNull(source.selectorLink(selector));
        assertEquals("CONTEXT_MISMATCH", source.snapshot(() -> false).get("coverage"));
    }

    @Test
    void collectionDoesNotWaitForTheFactory() throws Exception {
        CountDownLatch blocked = new CountDownLatch(1);
        CountDownLatch release = new CountDownLatch(1);
        when(factory.apply(ID)).thenAnswer(invocation -> {
            blocked.countDown();
            assertTrue(release.await(5, TimeUnit.SECONDS));
            return first;
        });
        CompletableFuture<Void> creation = CompletableFuture.runAsync(() -> registry.init(ID, source.capture(ID, NAMESPACE, selector)));
        try {
            assertTrue(blocked.await(5, TimeUnit.SECONDS));
            assertTrue(CompletableFuture.supplyAsync(this::rows).get(2, TimeUnit.SECONDS).isEmpty());
        } finally {
            release.countDown();
        }
        creation.get(5, TimeUnit.SECONDS);
        assertEquals(1, rows().size());
        source.close();
        assertTrue(rows().isEmpty());
        assertSame(first, registry.get(ID, source, NAMESPACE));
    }

    @Test
    void reenableCarriesOwnershipWithoutReusingTheOldDigest() {
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        registry.setEnabled(false);
        registry.setEnabled(true);
        assertSame(second, registry.get(ID, source, NAMESPACE));
        assertEquals("RESTORE", rows().get(1).get("creationSource"));
        assertEquals("UNKNOWN", rows().get(1).get("handleEvidence"));
        assertFalse(rows().get(1).containsKey("observedHandleDigest"));
        assertEquals("H1", rows().get(0).get("observedHandleDigest"));
    }

    @Test
    void sameIdAndDigestAfterRecreationLinkOnlyToTheNewGeneration() {
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        final String original = source.selectorLink(selector).generationRef();
        registry.remove(ID);
        SelectorData replacement = new SelectorData();
        replacement.setId(ID);
        replacement.setPluginName("grpc");
        replacement.setNamespaceId(NAMESPACE);
        replacement.setHandle("hidden");
        registry.init(ID, source.capture(ID, NAMESPACE, replacement));
        assertNull(source.selectorLink(selector));
        assertNotEquals(original, source.selectorLink(replacement).generationRef());
        assertEquals(rows().get(1).get("generationRef"), source.selectorLink(replacement).generationRef());
        assertEquals(rows().get(0).get("observedHandleDigest"), rows().get(1).get("observedHandleDigest"));
    }

    @Test
    void sameIdInAnotherContextCannotClaimTheClient() {
        GrpcRetirement other = new GrpcRetirement(refs, clock::get);
        other.bind(mock(ShenyuPlugin.class));
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        registry.init(ID, other.capture(ID, NAMESPACE, selector));
        assertSame(first, registry.get(ID, other, NAMESPACE));
        assertTrue(rows().isEmpty());
        assertEquals("CONTEXT_MISMATCH", other.snapshot(() -> false).get("coverage"));
        assertEquals("CONTEXT_MISMATCH", source.snapshot(() -> false).get("coverage"));
    }

    @Test
    void boundedObservationLossNeverLimitsAdmission() {
        for (int index = 0; index < 129; index++) {
            String id = ID + index;
            ShenyuGrpcClient client = mock(ShenyuGrpcClient.class);
            when(factory.apply(id)).thenReturn(client);
            when(refs.selectorRef(NAMESPACE, "grpc", id)).thenReturn("ref" + index);
            registry.init(id, source.capture(id, NAMESPACE, null));
        }
        assertEquals(128, rows().size());
        assertEquals(1L, source.snapshot(() -> false).get("dropped"));
        assertEquals("PARTIAL", source.snapshot(() -> false).get("coverage"));
        assertSame(factory.apply(ID + 128), registry.get(ID + 128, source, NAMESPACE));
    }

    @Test
    void terminalHistoryEvictsTheOldestGeneration() {
        when(first.isTerminated()).thenReturn(true);
        when(factory.apply(ID)).thenReturn(first);
        for (int index = 0; index < 33; index++) {
            registry.init(ID, source.capture(ID, NAMESPACE, null));
            registry.remove(ID);
            registry.reap();
        }
        assertEquals(32, rows().size());
        assertEquals(1L, source.snapshot(() -> false).get("dropped"));
    }

    @Test
    void conflictingDeferredCallbacksCannotClaimTheRecoveredClient() {
        registry.configure(1, 1);
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        registry.remove(ID);
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        registry.init(ID, source.capture(ID, NAMESPACE, null));
        when(first.isTerminated()).thenReturn(true);
        registry.reap();
        assertSame(second, registry.get(ID, source, NAMESPACE));
        assertEquals(1, rows().size());
        assertEquals("TERMINATED", rows().get(0).get("state"));
        assertEquals("PARTIAL", source.snapshot(() -> false).get("coverage"));
    }

    @Test
    void discoveryCannotBeBackfilledByALaterSelector() {
        registry.init(ID, source.capture(ID, NAMESPACE, null));
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        assertEquals(1, rows().size());
        assertEquals("DISCOVERY", rows().get(0).get("creationSource"));
        assertEquals("UNKNOWN", rows().get(0).get("handleEvidence"));
        assertNull(source.selectorLink(selector));
    }

    @Test
    void failingTerminalObservationDoesNotPreventRegistryCleanup() {
        registry.configure(1, 1);
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        registry.remove(ID);
        when(first.isTerminated()).thenReturn(true);
        when(first.activeCalls()).thenThrow(new IllegalStateException("private"));
        registry.init(ID, source.capture(ID, NAMESPACE, null));
        assertSame(second, registry.get(ID, source, NAMESPACE));
        assertEquals("UNKNOWN", rows().get(1).get("callEvidence"));
        assertEquals("TERMINATED", rows().get(1).get("state"));
    }

    @Test
    void rejectedIdentityDoesNotChangeClientCreation() {
        when(refs.selectorRef(NAMESPACE, "grpc", ID)).thenThrow(new IllegalStateException("private"));
        registry.init(ID, source.capture(ID, NAMESPACE, selector));
        assertSame(first, registry.get(ID));
        assertTrue(rows().isEmpty());
        assertEquals("PARTIAL", source.snapshot(() -> false).get("coverage"));
    }

    @SuppressWarnings("unchecked")
    private List<Map<String, Object>> rows() {
        return (List<Map<String, Object>>) source.snapshot(() -> false).get("generations");
    }
}

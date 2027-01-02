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

package org.apache.shenyu.plugin.agent.gateway.remote;

import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ObjectNode;
import io.modelcontextprotocol.spec.McpSchema;
import org.apache.shenyu.common.dto.AgentGatewayAggregationConfig.ProtocolProfile;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpRemoteCatalog.CatalogUnavailableException;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.test.StepVerifier;

import java.time.Duration;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class RemoteCatalogLifecycleTest {

    private static final Duration WAIT = Duration.ofSeconds(3);

    private static final Set<String> TOOLS = Set.of("orders.lookup", "orders.lookup.detail");

    @Test
    void closedCatalogUsesUnavailableContractForRefreshAndRequests() {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        manager.closeGracefully().block(WAIT);
        assertThrows(CatalogUnavailableException.class, () -> manager.refresh(List.of()).block(WAIT));
        assertThrows(CatalogUnavailableException.class, () -> manager.withSnapshot(directory -> Mono.just(true)).block(WAIT));
        assertEquals(0, manager.diagnosticsState().generations());
    }

    @Test
    void typedDiagnosticSnapshotIsImmutableAndKeepsLegacyExportShape() {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        var before = manager.diagnosticsState();
        manager.refresh(List.of()).block(WAIT);
        var after = manager.diagnosticsState();
        assertEquals(0L, before.currentVersion());
        assertEquals(1L, after.currentVersion());
        assertEquals(Set.of("closed", "updating", "generations", "clients", "references", "pending", "currentVersion", "cleanupFailures", "capabilities"), after.toMap().keySet());
        assertEquals(0, after.pending());
        assertEquals(after.toMap(), manager.diagnostics());
        assertThrows(UnsupportedOperationException.class, () -> after.toMap().clear());
        manager.closeGracefully().block(WAIT);
    }

    @Test
    void publishesOnlyDirectionalCapabilitiesForTheActiveGeneration() {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3, true);
        manager.refresh(List.of(new RemoteCatalogLifecycle.Config("orders", "private-version", ProtocolProfile.NATIVE_2026_07_28,
                () -> new Fake("private-version", ProtocolProfile.NATIVE_2026_07_28)))).block(WAIT);
        try {
            var nativeCapability = manager.diagnosticsState().capabilities().get(0);
            assertEquals("agentGateway.mcp", nativeCapability.entry());
            assertEquals("2026-07-28", nativeCapability.ingressVersion());
            assertEquals("native-2026-07-28", nativeCapability.outboundProfile());
            assertEquals("2026-07-28", nativeCapability.outboundVersion());
            assertEquals(List.of("server/discover", "tools/list", "tools/call"), nativeCapability.supportedMethods());
            assertEquals(List.of("complete"), nativeCapability.supportedResultTypes());
            assertEquals(List.of("json", "sse"), nativeCapability.responseModes());
            assertFalse(nativeCapability.resourcesSupported());
            assertFalse(manager.diagnostics().toString().contains("private-version"));
            assertEquals(List.of(nativeCapability.toMap()), manager.diagnostics().get("capabilities"));
            manager.refresh(List.of(config(new Fake("legacy")))).block(WAIT);
            var legacy = manager.diagnosticsState().capabilities().get(0);
            assertEquals("legacy-2025-06-18", legacy.outboundProfile());
            assertEquals(List.of("initialize", "notifications/initialized", "tools/list", "tools/call"), legacy.supportedMethods());
            assertFalse(legacy.resourcesSupported());
            manager.withdraw();
            assertTrue(manager.diagnosticsState().capabilities().isEmpty());
        } finally {
            manager.closeGracefully().block(WAIT);
        }
    }

    @Test
    void overlappingRefreshUsesUnavailableContractWithoutAllocatingAnotherClient() {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        Fake pending = new Fake("pending");
        pending.handshake = Sinks.one();
        final var update = manager.refresh(List.of(config(pending))).toFuture();
        assertThrows(CatalogUnavailableException.class, () -> manager.refresh(List.of(config(new Fake("next")))).block(WAIT));
        assertThrows(CatalogUnavailableException.class, () -> manager.withSnapshot(directory -> Mono.just(true)).block(WAIT));
        assertEquals(1, manager.diagnosticsState().clients());
        pending.handshake.tryEmitValue(pending.info());
        Mono.fromFuture(update).block(WAIT);
        manager.closeGracefully().block(WAIT);
    }

    @Test
    void exhaustedGenerationBudgetRejectsRefreshWithoutClosingInFlightClients() {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(2);
        Fake first = new Fake("first");
        first.result = Sinks.one();
        Fake second = new Fake("second");
        second.result = Sinks.one();
        manager.refresh(List.of(config(first))).block(WAIT);
        final var firstCall = manager.callRaw("orders.lookup", TOOLS, TOOLS, Map.of()).toFuture();
        manager.refresh(List.of(config(second))).block(WAIT);
        final var secondCall = manager.callRaw("orders.lookup", TOOLS, TOOLS, Map.of()).toFuture();
        manager.withdraw();
        assertThrows(CatalogUnavailableException.class, () -> manager.refresh(List.of(config(new Fake("third")))).block(WAIT));
        assertThrows(CatalogUnavailableException.class, () -> manager.withSnapshot(directory -> Mono.just(true)).block(WAIT));
        assertEquals(2, manager.diagnosticsState().references());
        assertEquals(0, first.closes.get());
        assertEquals(0, second.closes.get());
        firstCall.cancel(true);
        secondCall.cancel(true);
        assertEquals(0, manager.diagnosticsState().references());
        manager.refresh(List.of()).block(WAIT);
        manager.closeGracefully().block(WAIT);
    }

    @Test
    void failedCleanupIsReportedWithoutClosingTheManagerOrBlockingReplacement() {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        Fake client = new Fake("quarantined");
        client.failClose = true;
        manager.refresh(List.of(config(client))).block(WAIT);
        manager.withdraw();
        var state = manager.diagnosticsState();
        assertFalse(state.closed());
        assertTrue(state.cleanupFailures().isEmpty());
        assertThrows(UnsupportedOperationException.class, () -> state.cleanupFailures().clear());
        assertEquals(2L, manager.refresh(List.of(new RemoteCatalogLifecycle.Config("orders", "next", ProtocolProfile.NATIVE_2026_07_28,
                () -> new Fake("next", ProtocolProfile.NATIVE_2026_07_28)))).block(WAIT));
        assertTrue(manager.withSnapshot(directory -> Mono.just(true)).block(WAIT));
        assertEquals(2, client.closes.get());
        assertTrue(!manager.diagnosticsState().cleanupFailures().isEmpty());
        var replacement = manager.diagnosticsState();
        assertEquals(2, replacement.clients());
        assertEquals(1, replacement.capabilities().size());
        assertEquals("native-2026-07-28", replacement.capabilities().get(0).outboundProfile());
        assertThrows(RuntimeException.class, () -> manager.closeGracefully().block(WAIT));
    }

    @Test
    void transientCleanupFailureDoesNotPoisonUnrelatedTargetsForever() {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        Fake failing = new Fake("failing");
        failing.failClose = true;
        manager.refresh(List.of(config(failing))).block(WAIT);
        manager.withdraw();
        assertThrows(CatalogUnavailableException.class, () -> manager.withSnapshot(directory -> Mono.just(true)).block(WAIT));

        // The failed close remains isolated; it must not prevent a new generation from being
        // built after the quarantined endpoint is no longer owned by the lifecycle.
        Fake replacement = new Fake("replacement");
        manager.refresh(List.of(config(replacement))).block(WAIT);
        assertEquals("replacement", manager.callRaw("orders.lookup", TOOLS, TOOLS, Map.of()).block(WAIT).path("version").textValue());
        assertThrows(RuntimeException.class, () -> manager.closeGracefully().block(WAIT));
        assertEquals(1, replacement.closes.get());
    }

    @Test
    void fencedRefreshPreservesTheCurrentGenerationAndNeverBuilds() {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        manager.refresh(List.of()).block(WAIT);
        long version = manager.diagnosticsState().currentVersion();
        AtomicInteger allocations = new AtomicInteger();
        var target = new RemoteCatalogLifecycle.Config("orders", "v1", () -> {
            allocations.incrementAndGet();
            return new Fake("unused");
        });
        assertNull(manager.refresh(List.of(target), List.of(), Set.of(), () -> false).block(WAIT));
        assertEquals(version, manager.diagnosticsState().currentVersion());
        assertEquals(0, allocations.get());
        assertFalse(manager.diagnosticsState().updating());
        manager.closeGracefully().block(WAIT);
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void sharedCallLeaseReleasesOnCancellationForTypedAndRawResults(final boolean raw) {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        Fake old = new Fake("old");
        old.result = Sinks.one();
        Fake next = new Fake("next");
        manager.refresh(List.of(config(old))).block(WAIT);
        Mono<?> operation = raw ? manager.callRaw("orders.lookup", TOOLS, TOOLS, Map.of()) : manager.call("orders.lookup", TOOLS, TOOLS, Map.of());
        var call = operation.toFuture();
        assertEquals(1, manager.diagnosticsState().references());
        manager.refresh(List.of(config(next))).block(WAIT);
        call.cancel(true);
        assertEquals(0, manager.diagnosticsState().references());
        assertEquals(1, old.closes.get());
        assertEquals(0, next.closes.get());
        manager.closeGracefully().block(WAIT);
    }

    @Test
    void staleControlUpdateDoesNotAllocateGenerationOrClient() {
        Fake client = new Fake("stale");
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        assertEquals(null, manager.refresh(List.of(config(client)), List.of(), Set.of(), () -> false).block(WAIT));
        assertEquals(0L, manager.diagnosticsState().currentVersion());
        assertEquals(0, manager.diagnosticsState().clients());
        assertEquals(0, client.closes.get());
        manager.closeGracefully().block(WAIT);
    }

    @Test
    void publicationHookObservesCommittedGenerationAndSkipsFencedWork() {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        AtomicInteger publications = new AtomicInteger();
        try {
            manager.refresh(List.of(), List.of(), Set.of(), () -> true, 1, version -> {
                assertEquals(version, manager.diagnosticsState().currentVersion());
                publications.incrementAndGet();
            }).block(WAIT);
            assertEquals(1, publications.get());
            assertNull(manager.refresh(List.of(), List.of(), Set.of(), () -> false, 1,
                    ignored -> publications.incrementAndGet()).block(WAIT));
            assertEquals(1, publications.get());
        } finally {
            manager.closeGracefully().block(WAIT);
        }
    }

    @Test
    void supersededControlUpdateCannotPublishAfterHandshakeCompletes() {
        Fake client = new Fake("superseded");
        client.handshake = Sinks.one();
        AtomicBoolean stillCurrent = new AtomicBoolean(true);
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        var update = manager.refresh(List.of(config(client)), List.of(), Set.of(), stillCurrent::get).toFuture();
        stillCurrent.set(false);
        client.handshake.tryEmitValue(client.info());
        assertThrows(RuntimeException.class, () -> Mono.fromFuture(update).block(WAIT));
        assertEquals(0L, manager.diagnosticsState().currentVersion());
        assertEquals(0, manager.diagnosticsState().clients());
        assertEquals(1, client.closes.get());
        manager.closeGracefully().block(WAIT);
    }

    @Test
    void discoversCompletePagesAndUsesOriginalDottedName() {
        Fake client = new Fake("one");
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        manager.refresh(List.of(config(client))).block(WAIT);
        assertEquals(TOOLS, manager.visible(TOOLS, TOOLS));
        assertEquals("lookup.detail", manager.callRaw("orders.lookup.detail", TOOLS, TOOLS, Map.of()).block(WAIT).path("original").textValue());
        var metadata = manager.definitions(TOOLS, TOOLS).get("orders.lookup");
        metadata.inputSchema().properties().clear();
        assertTrue(!manager.definitions(TOOLS, TOOLS).get("orders.lookup").inputSchema().properties().isEmpty());
        manager.closeGracefully().block(WAIT);
        assertEquals(1, client.closes.get());
    }

    @Test
    void keepsInflightNativeBindingDuringLegacyRefreshAndNativeRollback() {
        Fake old = new Fake("old", ProtocolProfile.NATIVE_2026_07_28);
        old.result = Sinks.one();
        Fake next = new Fake("next");
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        manager.refresh(List.of(new RemoteCatalogLifecycle.Config("orders", "v1", ProtocolProfile.NATIVE_2026_07_28, () -> old))).block(WAIT);
        final var inflight = manager.callRaw("orders.lookup", TOOLS, TOOLS, Map.of()).toFuture();
        manager.refresh(List.of(config(next))).block(WAIT);
        assertEquals(0, old.closes.get());
        assertEquals("next", manager.callRaw("orders.lookup", TOOLS, TOOLS, Map.of()).block(WAIT).path("version").textValue());
        assertEquals("legacy-2025-06-18", manager.diagnosticsState().capabilities().get(0).outboundProfile());
        manager.refresh(List.of(new RemoteCatalogLifecycle.Config("orders", "v1", ProtocolProfile.NATIVE_2026_07_28, () -> new Fake("rollback", ProtocolProfile.NATIVE_2026_07_28)))).block(WAIT);
        assertEquals("native-2026-07-28", manager.diagnosticsState().capabilities().get(0).outboundProfile());
        assertEquals("rollback", manager.callRaw("orders.lookup", TOOLS, TOOLS, Map.of()).block(WAIT).path("version").textValue());
        assertEquals(0, old.closes.get());
        old.result.tryEmitValue(new ObjectMapper().createObjectNode().put("version", "old"));
        assertEquals("old", Mono.fromFuture(inflight).block(WAIT).path("version").textValue());
        assertEquals(1, old.closes.get());
        manager.closeGracefully().block(WAIT);
    }

    @Test
    void cancellationReleasesOldGenerationWithoutClosingNewClient() {
        Fake old = new Fake("old");
        old.result = Sinks.one();
        Fake next = new Fake("next");
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        manager.refresh(List.of(config(old))).block(WAIT);
        Disposable cancelled = manager.callRaw("orders.lookup", TOOLS, TOOLS, Map.of()).subscribe();
        manager.refresh(List.of(config(next))).block(WAIT);
        cancelled.dispose();
        assertEquals(1, old.closes.get());
        assertEquals(0, next.closes.get());
        assertEquals(0, manager.diagnosticsState().references());
        manager.closeGracefully().block(WAIT);
    }

    @Test
    void rejectsRepeatedCursorAndWithdrawsPartialDirectory() {
        Fake client = new Fake("bad");
        client.repeatCursor = true;
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        assertThrows(RuntimeException.class, () -> manager.refresh(List.of(config(client))).block(WAIT));
        assertThrows(IllegalStateException.class, () -> manager.visible(TOOLS, TOOLS));
        assertEquals(1, client.closes.get());
        manager.closeGracefully().block(WAIT);
    }

    @Test
    void collisionIsRejectedBeforeDirectoryPublication() {
        Fake client = new Fake("bad");
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        assertThrows(RuntimeException.class, () -> manager.refresh(List.of(config(client)), List.of(), Set.of("orders.lookup")).block(WAIT));
        assertEquals(0L, manager.diagnosticsState().currentVersion());
        manager.closeGracefully().block(WAIT);
    }

    @Test
    void shutdownReportsCleanupFailureAfterTheLastCallFinishes() {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        Fake client = new Fake("busy");
        client.result = Sinks.one();
        client.failClose = true;
        manager.refresh(List.of(config(client))).block(WAIT);
        final var call = manager.callRaw("orders.lookup", TOOLS, TOOLS, Map.of()).toFuture();

        final var shutdown = manager.closeGracefully().toFuture();
        assertFalse(shutdown.isDone());
        assertThrows(CatalogUnavailableException.class, () -> manager.withSnapshot(directory -> Mono.just(true)).block(WAIT));
        assertEquals(1, manager.diagnosticsState().references());
        assertEquals(0, client.closes.get());

        ObjectNode result = client.json.createObjectNode().put("version", "busy");
        assertEquals(Sinks.EmitResult.OK, client.result.tryEmitValue(result));
        assertEquals(result, Mono.fromFuture(call).block(WAIT));
        StepVerifier.create(Mono.fromFuture(shutdown))
                .expectErrorMatches(error -> error instanceof IllegalStateException && "Client cleanup failed".equals(error.getMessage()))
                .verify(WAIT);
        assertEquals(3, client.closes.get());
        assertEquals(0, manager.diagnosticsState().references());
        assertEquals(1, manager.diagnosticsState().clients());

        client.failClose = false;
        manager.closeGracefully().block(WAIT);
        assertEquals(0, manager.diagnosticsState().clients());
    }

    @Test
    void shutdownRetriesOnlyTheFailedClientWhenTheLastCallIsCancelled() {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        Fake busy = new Fake("busy");
        busy.result = Sinks.one();
        busy.closeFailuresBeforeSuccess = 2;
        Fake healthy = new Fake("healthy");
        manager.refresh(List.of(config(busy), config("other", healthy))).block(WAIT);
        final var call = manager.callRaw("orders.lookup", TOOLS, TOOLS, Map.of()).toFuture();
        final var shutdown = manager.closeGracefully().toFuture();
        assertFalse(shutdown.isDone());
        assertEquals(0, busy.closes.get());

        assertTrue(call.cancel(true));
        StepVerifier.create(Mono.fromFuture(shutdown)).expectComplete().verify(WAIT);
        assertEquals(0, busy.result.currentSubscriberCount());
        assertEquals(3, busy.closes.get());
        assertEquals(1, healthy.closes.get());
        assertEquals(0, manager.diagnosticsState().clients());
        assertFalse(manager.diagnosticsState().cleanupFailures().isEmpty());
    }

    @ParameterizedTest(name = "after shutdown times out, cleanup retry fails = {0}")
    @ValueSource(booleans = {false, true})
    void shutdownRetriesLateCleanupAfterTimingOutWithAnActiveCall(final boolean retryFails) {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        Fake client = new Fake("busy");
        client.result = Sinks.one();
        client.failClose = true;
        manager.refresh(List.of(config(client))).block(WAIT);
        final var call = manager.callRaw("orders.lookup", TOOLS, TOOLS, Map.of()).toFuture();

        StepVerifier.withVirtualTime(manager::closeGracefully)
                .expectSubscription()
                .expectNoEvent(Duration.ofMillis(5999))
                .thenAwait(Duration.ofMillis(1))
                .expectError(TimeoutException.class)
                .verify(WAIT);
        assertFalse(call.isDone());
        assertEquals(1, manager.diagnosticsState().references());
        assertEquals(0, client.closes.get());
        assertThrows(CatalogUnavailableException.class, () -> manager.withSnapshot(directory -> Mono.just(true)).block(WAIT));

        ObjectNode result = client.json.createObjectNode().put("version", "busy");
        assertEquals(Sinks.EmitResult.OK, client.result.tryEmitValue(result));
        assertEquals(result, Mono.fromFuture(call).block(WAIT));
        assertEquals(0, manager.diagnosticsState().references());
        assertEquals(2, client.closes.get());
        assertEquals(1, manager.diagnosticsState().clients());

        // The last lease drained after the first shutdown subscriber had timed out.
        client.failClose = retryFails;
        if (retryFails) {
            StepVerifier.create(manager.closeGracefully())
                    .expectErrorMatches(error -> error instanceof IllegalStateException && "Client cleanup failed".equals(error.getMessage()))
                    .verify(WAIT);
            assertEquals(3, client.closes.get());
            assertEquals(1, manager.diagnosticsState().clients());
            client.failClose = false;
        }
        StepVerifier.create(manager.closeGracefully()).expectComplete().verify(WAIT);
        assertEquals(retryFails ? 4 : 3, client.closes.get());
        assertEquals(0, manager.diagnosticsState().clients());
        assertFalse(manager.diagnosticsState().cleanupFailures().isEmpty(), "Historical failures survive recovery");
        assertEquals(1, client.callSubscriptions.get());
    }

    @Test
    void failedCloseRemainsObservableAndSuccessfulRetryAllowsCleanShutdown() {
        Fake client = new Fake("bad");
        client.failClose = true;
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        manager.refresh(List.of(config(client))).block(WAIT);
        manager.withdraw();
        assertThrows(RuntimeException.class, () -> manager.closeGracefully().block(WAIT));
        assertEquals(3, client.closes.get());
        assertEquals(1, manager.diagnosticsState().clients());
        assertTrue(!manager.diagnosticsState().cleanupFailures().isEmpty());
        client.failClose = false;
        manager.closeGracefully().block(WAIT);
        assertEquals(0, manager.diagnosticsState().clients());
    }

    @Test
    void emptyConfigurationRetiresRemoteAccessWithoutBreakingLocalOnlyDirectory() {
        Fake client = new Fake("old");
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        manager.refresh(List.of(config(client))).block(WAIT);
        for (int index = 0; index < 24; index++) {
            manager.refresh(List.of()).block(WAIT);
            assertTrue(manager.visible(TOOLS, TOOLS).isEmpty());
        }
        assertEquals(1, client.closes.get());
        assertEquals(false, manager.diagnosticsState().updating());
        manager.closeGracefully().block(WAIT);
    }

    @Test
    void withdrawalAlsoRejectsCandidateCurrentlyInitializing() {
        Fake client = new Fake("pending");
        client.handshake = Sinks.one();
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        var update = manager.refresh(List.of(config(client))).toFuture();
        manager.withdraw();
        client.handshake.tryEmitValue(client.info());
        assertThrows(RuntimeException.class, () -> Mono.fromFuture(update).block(WAIT));
        assertEquals(0L, manager.diagnosticsState().currentVersion());
        manager.closeGracefully().block(WAIT);
        assertEquals(1, client.closes.get());
    }

    @Test
    void withdrawalFencesRecoveryEvenWhileAnExistingOperationHoldsItsLease() {
        Fake client = new Fake("leased");
        client.result = Sinks.one();
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        manager.refresh(List.of(config(client))).block(WAIT);
        final var call = manager.callRaw("orders.lookup", TOOLS, TOOLS, Map.of()).toFuture();
        assertTrue(client.recoveryAllowed.getAsBoolean());
        manager.withdraw();
        assertFalse(client.recoveryAllowed.getAsBoolean());
        assertEquals(1, manager.diagnosticsState().references());
        call.cancel(true);
        manager.closeGracefully().block(WAIT);
    }

    @Test
    void refreshConcurrencyOutsideBudgetIsRejected() {
        assertThrows(IllegalArgumentException.class, () -> new RemoteCatalogLifecycle(3, 0));
        assertThrows(IllegalArgumentException.class, () -> new RemoteCatalogLifecycle(3, 9));
    }

    @ParameterizedTest
    @ValueSource(ints = {0, 9, Integer.MAX_VALUE})
    void invalidRefreshConcurrencyPreservesPublishedDirectory(final int concurrency) {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3);
        Fake current = new Fake("current");
        AtomicInteger allocations = new AtomicInteger();
        try {
            manager.refresh(List.of(config(current))).block(WAIT);
            long version = manager.diagnosticsState().currentVersion();
            var target = new RemoteCatalogLifecycle.Config("next", "v1", () -> {
                allocations.incrementAndGet();
                return new Fake("next");
            });
            assertThrows(IllegalArgumentException.class,
                    () -> manager.refresh(List.of(target), List.of(), Set.of(), () -> true, concurrency).block(WAIT));
            assertEquals(0, allocations.get());
            assertEquals(version, manager.diagnosticsState().currentVersion());
            assertEquals(TOOLS, manager.visible(TOOLS, TOOLS));
            assertEquals(0, current.closes.get());
        } finally {
            manager.closeGracefully().block(WAIT);
        }
    }

    @ParameterizedTest
    @ValueSource(ints = {1, 2, 8})
    void perRefreshConcurrencyBoundsHandshakeSubscriptions(final int concurrency) {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3, concurrency == 1 ? 8 : 1);
        List<Fake> clients = List.of(new Fake("alpha"), new Fake("beta"), new Fake("gamma"));
        clients.forEach(client -> client.handshake = Sinks.one());
        List<RemoteCatalogLifecycle.Config> configs = clients.stream().map(client -> config(client.version, client)).toList();
        var update = manager.refresh(configs, List.of(), Set.of(), () -> true, concurrency).toFuture();
        try {
            assertEquals(Math.min(concurrency, clients.size()),
                    clients.stream().mapToInt(client -> client.handshake.currentSubscriberCount()).sum());
            for (Fake client : clients) {
                assertEquals(1, client.handshake.currentSubscriberCount());
                client.handshake.tryEmitValue(client.info());
                assertTrue(clients.stream().mapToInt(target -> target.handshake.currentSubscriberCount()).sum() <= concurrency);
            }
            Mono.fromFuture(update).block(WAIT);
            assertEquals(3, manager.diagnosticsState().clients());
        } finally {
            update.cancel(true);
            manager.closeGracefully().block(WAIT);
        }
        clients.forEach(client -> assertEquals(1, client.closes.get()));
    }

    @ParameterizedTest
    @ValueSource(ints = {1, 2, 8})
    void perRefreshConcurrencyBoundsDiscoverySubscriptions(final int concurrency) {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3, concurrency == 1 ? 8 : 1);
        List<Fake> clients = List.of(new Fake("alpha"), new Fake("beta"), new Fake("gamma"));
        clients.forEach(client -> client.discoveryGate = Sinks.one());
        List<RemoteCatalogLifecycle.Config> configs = clients.stream().map(client -> config(client.version, client)).toList();
        var update = manager.refresh(configs, List.of(), Set.of(), () -> true, concurrency).toFuture();
        try {
            assertEquals(Math.min(concurrency, clients.size()),
                    clients.stream().mapToInt(client -> client.discoveryGate.currentSubscriberCount()).sum());
            for (Fake client : clients) {
                assertEquals(1, client.discoveryGate.currentSubscriberCount());
                client.discoveryGate.tryEmitValue(true);
                assertTrue(clients.stream().mapToInt(target -> target.discoveryGate.currentSubscriberCount()).sum() <= concurrency);
            }
            Mono.fromFuture(update).block(WAIT);
            Set<String> exposed = Set.of("alpha.lookup", "beta.lookup", "gamma.lookup");
            assertEquals(exposed, manager.visible(exposed, exposed));
        } finally {
            update.cancel(true);
            manager.closeGracefully().block(WAIT);
        }
        clients.forEach(client -> assertEquals(1, client.closes.get()));
    }

    @Test
    void boundedParallelRefreshPublishesEveryTargetDeterministically() {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3, 4);
        Fake alpha = new Fake("alpha");
        Fake beta = new Fake("beta");
        manager.refresh(List.of(config("alpha", alpha), config("beta", beta))).block(WAIT);
        Set<String> exposed = Set.of("alpha.lookup", "alpha.lookup.detail", "beta.lookup", "beta.lookup.detail");
        assertEquals(exposed, manager.visible(exposed, exposed));
        assertEquals(2, manager.diagnosticsState().clients());
        manager.closeGracefully().block(WAIT);
        assertEquals(1, alpha.closes.get());
        assertEquals(1, beta.closes.get());
    }

    @Test
    void parallelRefreshClosesEveryAllocatedClientWhenOneTargetFails() {
        RemoteCatalogLifecycle manager = new RemoteCatalogLifecycle(3, 4);
        Fake good = new Fake("good");
        good.handshake = Sinks.one();
        Fake bad = new Fake("bad");
        bad.failHandshake = true;
        assertThrows(RuntimeException.class, () -> manager.refresh(List.of(config("good", good), config("bad", bad))).block(WAIT));
        assertEquals(0, good.handshake.currentSubscriberCount());
        // Nothing is published and no allocated client leaks even though both handshakes started concurrently.
        assertEquals(0L, manager.diagnosticsState().currentVersion());
        assertEquals(1, good.closes.get());
        assertEquals(1, bad.closes.get());
        manager.closeGracefully().block(WAIT);
    }

    private static RemoteCatalogLifecycle.Config config(final Fake client) {
        return new RemoteCatalogLifecycle.Config("orders", client.version, () -> client);
    }

    private static RemoteCatalogLifecycle.Config config(final String name, final Fake client) {
        return new RemoteCatalogLifecycle.Config(name, client.version, () -> client);
    }

    private static final class Fake implements RemoteMcpEndpoint {

        private final ObjectMapper json = new ObjectMapper();

        private final String version;

        private final ProtocolProfile profile;

        private final AtomicInteger closes = new AtomicInteger();

        private final AtomicInteger callSubscriptions = new AtomicInteger();

        private Sinks.One<ObjectNode> result;

        private Sinks.One<McpSchema.InitializeResult> handshake;

        private Sinks.One<Boolean> discoveryGate;

        private boolean failClose;

        private int closeFailuresBeforeSuccess;

        private boolean failHandshake;

        private boolean repeatCursor;

        private java.util.function.BooleanSupplier recoveryAllowed;

        private Fake(final String version) {
            this(version, ProtocolProfile.LEGACY_2025_06_18);
        }

        private Fake(final String version, final ProtocolProfile profile) {
            this.version = version;
            this.profile = profile;
        }

        @Override
        public void recoveryGuard(final java.util.function.BooleanSupplier valid) {
            recoveryAllowed = valid;
        }

        private McpSchema.InitializeResult info() {
            return json.convertValue(Map.of("protocolVersion", profile.version(), "capabilities", Map.of("tools", Map.of()),
                    "serverInfo", Map.of("name", "unit", "version", "1")), McpSchema.InitializeResult.class);
        }

        @Override
        public Mono<McpSchema.InitializeResult> initialize() {
            if (failHandshake) {
                return Mono.error(new IllegalStateException("injected handshake failure"));
            }
            return Objects.isNull(handshake) ? Mono.just(info()) : handshake.asMono();
        }

        @Override
        public Mono<McpSchema.ListToolsResult> listTools(final String cursor) {
            Map<String, Object> tool = Map.of("name", Objects.isNull(cursor) ? "lookup" : "lookup.detail", "description", "unit tool",
                    "inputSchema", Map.of("type", "object", "properties", Map.of("token", Map.of("type", "string"))));
            var page = json.createObjectNode();
            page.set("tools", json.valueToTree(List.of(tool)));
            if (Objects.isNull(cursor) || repeatCursor) {
                page.put("nextCursor", "page-two");
            }
            McpSchema.ListToolsResult result = json.convertValue(page, McpSchema.ListToolsResult.class);
            return Objects.isNull(cursor) && Objects.nonNull(discoveryGate) ? discoveryGate.asMono().thenReturn(result) : Mono.just(result);
        }

        @Override
        public Mono<McpSchema.CallToolResult> callTool(final McpSchema.CallToolRequest request) {
            return callRaw(request).map(value -> json.convertValue(Map.of("content", List.of(Map.of("type", "text", "text", value.toString())),
                    "isError", false), McpSchema.CallToolResult.class));
        }

        @Override
        public Mono<ObjectNode> callRaw(final McpSchema.CallToolRequest request) {
            Mono<ObjectNode> response = Objects.isNull(result)
                    ? Mono.just(json.createObjectNode().put("version", version).put("original", request.name())) : result.asMono();
            return response.doOnSubscribe(ignored -> callSubscriptions.incrementAndGet());
        }

        @Override
        public Mono<Void> closeGracefully() {
            int attempt = closes.incrementAndGet();
            return failClose || attempt <= closeFailuresBeforeSuccess ? Mono.error(new IllegalStateException("injected close failure")) : Mono.empty();
        }

        @Override
        public int pending() {
            return 0;
        }
    }
}

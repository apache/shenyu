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

import com.fasterxml.jackson.core.type.TypeReference;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.node.ObjectNode;
import io.modelcontextprotocol.spec.McpSchema;
import org.apache.shenyu.common.dto.AgentGatewayAggregationConfig;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpRemoteCatalog.CatalogUnavailableException;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;

import java.time.Duration;
import java.util.ArrayList;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.function.BiFunction;
import java.util.function.BooleanSupplier;
import java.util.function.Function;
import java.util.function.LongConsumer;
import java.util.function.Supplier;

/** Owns complete directory generations, operation leases and bounded session cleanup. */
public final class RemoteCatalogLifecycle {

    private static final int MAX_REMOTE_TARGETS = 8;

    private static final int MAX_DISCOVERY_PAGES = 4;

    private static final int MAX_DIRECTORY_ENTRIES = 16;

    private static final int MAX_CLEANUP_QUARANTINE = 16;

    private final Object lock;

    private final Set<Generation> generations = Collections.newSetFromMap(new IdentityHashMap<>());

    private final Map<RemoteMcpEndpoint, Generation> owners = new IdentityHashMap<>();

    private final Sinks.Empty<Void> drained = Sinks.empty();

    private final List<String> cleanupFailures = new ArrayList<>();

    private final Set<RemoteMcpEndpoint> cleanupQuarantine = Collections.newSetFromMap(new IdentityHashMap<>());

    private final int maxGenerations;

    private final boolean resourcesEnabled;

    private final boolean promptsEnabled;

    private final int refreshConcurrency;

    private Generation current;

    private Generation updatingGeneration;

    private boolean closed;

    private long sequence;

    /**
     * Remote Catalog Lifecycle.
     * @param maxGenerations trusted maxGenerations value
     */
    public RemoteCatalogLifecycle(final int maxGenerations) {
        this(maxGenerations, AgentGatewayAggregationConfig.DEFAULT_REFRESH_CONCURRENCY, false);
    }

    /**
     * Remote Catalog Lifecycle with serialized refresh.
     * @param maxGenerations trusted generation budget
     * @param resourcesEnabled opt in to resource discovery
     */
    public RemoteCatalogLifecycle(final int maxGenerations, final boolean resourcesEnabled) {
        this(maxGenerations, AgentGatewayAggregationConfig.DEFAULT_REFRESH_CONCURRENCY, resourcesEnabled);
    }

    /**
     * Remote Catalog Lifecycle.
     * @param maxGenerations trusted maxGenerations value
     * @param refreshConcurrency bounded parallel target refresh; 1 retains the historical serialized discovery
     */
    public RemoteCatalogLifecycle(final int maxGenerations, final int refreshConcurrency) {
        this(maxGenerations, refreshConcurrency, false);
    }

    /**
     * Remote Catalog Lifecycle with independent refresh and resource discovery settings.
     * @param maxGenerations trusted generation budget
     * @param refreshConcurrency bounded parallel target refresh, from 1 to 8
     * @param resourcesEnabled opt in to resource discovery
     */
    public RemoteCatalogLifecycle(final int maxGenerations, final int refreshConcurrency, final boolean resourcesEnabled) {
        this(maxGenerations, refreshConcurrency, resourcesEnabled, false, new Object());
    }

    public RemoteCatalogLifecycle(final int maxGenerations, final int refreshConcurrency, final boolean resourcesEnabled, final boolean promptsEnabled) {
        this(maxGenerations, refreshConcurrency, resourcesEnabled, promptsEnabled, new Object());
    }

    RemoteCatalogLifecycle(final int maxGenerations, final int refreshConcurrency, final Object lock) {
        this(maxGenerations, refreshConcurrency, false, false, lock);
    }

    RemoteCatalogLifecycle(final int maxGenerations, final int refreshConcurrency, final boolean resourcesEnabled, final Object lock) {
        this(maxGenerations, refreshConcurrency, resourcesEnabled, false, lock);
    }

    RemoteCatalogLifecycle(final int maxGenerations, final int refreshConcurrency, final boolean resourcesEnabled, final boolean promptsEnabled, final Object lock) {
        if (maxGenerations < 2 || maxGenerations > 16) {
            throw new IllegalArgumentException("Generation budget");
        }
        if (refreshConcurrency < AgentGatewayAggregationConfig.MIN_REFRESH_CONCURRENCY
                || refreshConcurrency > AgentGatewayAggregationConfig.MAX_REFRESH_CONCURRENCY) {
            throw new IllegalArgumentException("Refresh concurrency budget");
        }
        this.maxGenerations = maxGenerations;
        this.resourcesEnabled = resourcesEnabled;
        this.promptsEnabled = promptsEnabled;
        this.refreshConcurrency = refreshConcurrency;
        this.lock = Objects.requireNonNull(lock, "lock");
    }

    /**
     * refresh.
     * @param source trusted source value
     * @return operation result
     */
    public Mono<Long> refresh(final List<Config> source) {
        return refresh(source, List.of());
    }

    /**
     * refresh.
     * @param source trusted source value
     * @param locals trusted locals value
     * @return operation result
     */
    public Mono<Long> refresh(final List<Config> source,
                              final List<RemoteToolDirectory.LocalTool> locals) {
        return refresh(source, locals, Set.of());
    }

    /**
     * Publish only a complete directory disjoint from startup-local names.
     * @param source trusted remote targets
     * @param locals internal native-result providers
     * @param reservedNames names owned by the existing local registry
     * @return published generation
     */
    public Mono<Long> refresh(final List<Config> source,
                              final List<RemoteToolDirectory.LocalTool> locals,
                              final Set<String> reservedNames) {
        return refresh(source, locals, reservedNames, () -> true);
    }

    Mono<Long> refresh(final List<Config> source,
                       final List<RemoteToolDirectory.LocalTool> locals,
                       final Set<String> reservedNames,
                       final BooleanSupplier stillCurrent) {
        return refresh(source, locals, reservedNames,
                stillCurrent, refreshConcurrency);
    }

    Mono<Long> refresh(final List<Config> source,
                       final List<RemoteToolDirectory.LocalTool> locals,
                       final Set<String> reservedNames,
                       final BooleanSupplier stillCurrent,
                       final int concurrency) {
        return refresh(source, locals, reservedNames, new RefreshPolicy(stillCurrent, concurrency, ignored -> { }, false));
    }

    // The trusted callback must be nonblocking; it shares the atomic publication boundary.
    Mono<Long> refresh(final List<Config> source,
                       final List<RemoteToolDirectory.LocalTool> locals,
                       final Set<String> reservedNames,
                       final RefreshPolicy policy) {
        Objects.requireNonNull(policy.published(), "published");
        if (policy.concurrency() < AgentGatewayAggregationConfig.MIN_REFRESH_CONCURRENCY
                || policy.concurrency() > AgentGatewayAggregationConfig.MAX_REFRESH_CONCURRENCY) {
            return Mono.error(
                    new IllegalArgumentException("Refresh concurrency budget"));
        }
        List<Config> configs = List.copyOf(source);
        List<RemoteToolDirectory.LocalTool> localSnapshot = List.copyOf(locals);
        Set<String> reserved = Set.copyOf(reservedNames);
        if (configs.size() > MAX_REMOTE_TARGETS || configs.stream().map(Config::name).distinct().count() != configs.size()) {
            return Mono.error(new IllegalArgumentException("Invalid or duplicate target configuration"));
        }
        return Mono.usingWhen(
            Mono.defer(() -> {
                Generation candidate = reserve(policy.stillCurrent(), policy.preserveCurrent());
                // A fenced control update has no resource and must not enter the build/cleanup paths.
                return Objects.isNull(candidate) ? Mono.empty() : Mono.just(candidate);
            }),
            candidate ->
                closeIdle()
                    .then(build(candidate, configs, policy.concurrency()))
                    .map(directory -> directory.withLocal(localSnapshot, MAX_DIRECTORY_ENTRIES))
                    .map(directory -> {
                        if (directory.names().stream().anyMatch(reserved::contains)) {
                            throw new IllegalArgumentException("Local/remote namespace collision");
                        }
                        return directory;
                    })
                    .timeout(Duration.ofSeconds(5))
                    .map(directory -> publish(candidate, directory, policy)),
            this::finishUpdate,
            (candidate, error) -> abandon(candidate),
            this::abandon
        );
    }

    private long publish(final Generation candidate, final RemoteToolDirectory directory, final RefreshPolicy policy) {
        synchronized (lock) {
            if (closed || candidate.retired || !policy.stillCurrent().getAsBoolean()) {
                throw new CatalogUnavailableException();
            }
            candidate.directory = directory;
            if (Objects.nonNull(current)) {
                current.retired = true;
            }
            current = candidate;
            policy.published().accept(candidate.version);
            return candidate.version;
        }
    }

    private Generation reserve(final BooleanSupplier stillCurrent, final boolean preserveCurrent) {
        synchronized (lock) {
            // Recheck after credential resolution, atomically with generation allocation.
            if (!stillCurrent.getAsBoolean()) {
                return null;
            }
            if (closed || Objects.nonNull(updatingGeneration) || generations.size() >= maxGenerations
                    || cleanupQuarantine.size() >= MAX_CLEANUP_QUARANTINE) {
                throw new CatalogUnavailableException();
            }
            Generation candidate = new Generation(++sequence);
            generations.add(candidate);
            updatingGeneration = candidate;
            // Fail closed for new requests throughout a controlled configuration replacement.
            if (!preserveCurrent && Objects.nonNull(current)) {
                current.retired = true;
            }
            if (!preserveCurrent) {
                current = null;
            }
            return candidate;
        }
    }

    private Mono<RemoteToolDirectory> build(final Generation candidate,
                                            final List<Config> configs,
                                            final int concurrency) {
        Objects.requireNonNull(candidate, "A reserved generation is required to build a directory");
        return Flux.fromIterable(configs)
            // Bounded, order-preserving overlap of handshakes; concurrency 1 subscribes one config at a time
            // and is exactly the historical serialized concatMap. Allocation and ownership stay atomic under the lock,
            // so a cancelled or failed refresh still closes every client already added to the candidate generation.
            .flatMapSequential(config ->
                Mono.defer(() -> {
                    RemoteMcpEndpoint client = allocate(candidate, config);
                    return client
                        .initialize()
                        .switchIfEmpty(Mono.error(new IllegalStateException("Empty handshake")))
                        .map(handshake -> target(config, client, handshake));
                }),
                concurrency
            )
            .collectList()
            .flatMap(discovered -> {
                candidate.capabilities = discovered.stream().map(DiscoveredTarget::capability).toList();
                List<RemoteToolDirectory.Target> targets = discovered.stream().map(DiscoveredTarget::target).toList();
                return targets.isEmpty() ? Mono.just(RemoteToolDirectory.empty())
                        : RemoteToolDirectory.discover(targets, MAX_DISCOVERY_PAGES, MAX_DIRECTORY_ENTRIES, concurrency);
            });
    }

    private RemoteMcpEndpoint allocate(final Generation candidate, final Config config) {
        synchronized (lock) {
            if (closed || candidate.retired || !generations.contains(candidate)) {
                throw new CatalogUnavailableException();
            }
            // Managed factories are nonblocking; allocation and generation ownership stay atomic.
            RemoteMcpEndpoint client = config.create().get();
            if (Objects.isNull(client)) {
                throw new IllegalStateException("Null target client");
            }
            if (owners.containsKey(client)) {
                throw new IllegalStateException("Client already owned");
            }
            if (cleanupQuarantine.contains(client)) {
                throw new IllegalStateException("Quarantined client reuse");
            }
            candidate.clients.add(client);
            owners.put(client, candidate);
            client.recoveryGuard(() -> {
                synchronized (lock) {
                    return !closed && !candidate.retired && generations.contains(candidate);
                }
            });
            return client;
        }
    }

    private DiscoveredTarget target(final Config config, final RemoteMcpEndpoint client, final McpSchema.InitializeResult handshake) {
        boolean toolsSupported = Objects.nonNull(handshake.capabilities().tools());
        RemoteProtocolCapability capability = RemoteProtocolCapability.forProfile(config.name(), config.protocolProfile(),
                toolsSupported, resourcesEnabled && Objects.nonNull(handshake.capabilities().resources()));
        RemoteResourceDirectory.Target resources = capability.resourcesSupported()
                ? new RemoteResourceDirectory.Target(config.name(), client::listResources, client::listResourceTemplates, client::readResource) : null;
        Function<String, Mono<McpSchema.ListToolsResult>> tools = toolsSupported
                ? client::listTools : ignored -> Mono.just(new McpSchema.ListToolsResult(List.of(), null));
        RemotePromptDirectory.Target prompts = promptsEnabled && Objects.nonNull(handshake.capabilities().prompts())
                ? new RemotePromptDirectory.Target(config.name(), client::listPrompts, client::getPrompt) : null;
        return new DiscoveredTarget(new RemoteToolDirectory.Target(config.name(), tools, client::callTool, client::callRaw, resources, prompts), capability);
    }

    private Mono<Void> finishUpdate(final Generation candidate) {
        return closeIdle()
            .doOnTerminate(() -> endUpdate(candidate))
            .doFinally(ignored -> endUpdate(candidate));
    }

    private Mono<Void> abandon(final Generation candidate) {
        synchronized (lock) {
            candidate.retired = true;
            if (current == candidate) {
                current = null;
            }
        }
        return closeIdle()
            .doOnTerminate(() -> endUpdate(candidate))
            .doFinally(ignored -> endUpdate(candidate));
    }

    private void endUpdate(final Generation candidate) {
        synchronized (lock) {
            // An older final callback must never clear a newer update's reservation.
            if (updatingGeneration == candidate) {
                updatingGeneration = null;
            }
            signalDrain();
        }
    }

    /**
     * call.
     * @param name trusted name value
     * @param rule trusted rule value
     * @param grants trusted grants value
     * @param arguments trusted arguments value
     * @return operation result
     */
    public Mono<McpSchema.CallToolResult> call(final String name, final Set<String> rule, final Set<String> grants, final Map<String, Object> arguments) {
        Set<String> ruleSnapshot = Set.copyOf(rule);
        Set<String> grantsSnapshot = Set.copyOf(grants);
        return withArguments(arguments, (directory, input) -> directory.call(name, ruleSnapshot, grantsSnapshot, input));
    }

    private Mono<Generation> acquire(final BooleanSupplier admission) {
        return Mono.defer(() -> {
            synchronized (lock) {
                if (closed || Objects.isNull(current)) {
                    return Mono.error(new CatalogUnavailableException());
                }
                if (!admission.getAsBoolean()) {
                    current.retired = true;
                    current = null;
                    return closeIdle().then(Mono.error(new CatalogUnavailableException()));
                }
                current.references++;
                return Mono.just(current);
            }
        });
    }

    /** Stop new remote access immediately while asynchronous retirement proceeds. */
    public void withdraw() {
        synchronized (lock) {
            if (Objects.nonNull(updatingGeneration)) {
                updatingGeneration.retired = true;
            }
            if (Objects.nonNull(current)) {
                current.retired = true;
                current = null;
            }
        }
    }

    Mono<Void> withdrawAsync() {
        return Mono.defer(() -> {
            withdraw();
            return closeIdle();
        });
    }

    /**
     * call Raw.
     * @param name trusted name value
     * @param rule trusted rule value
     * @param grants trusted grants value
     * @param arguments trusted arguments value
     * @return operation result
     */
    public Mono<ObjectNode> callRaw(final String name, final Set<String> rule, final Set<String> grants, final Map<String, Object> arguments) {
        Set<String> ruleSnapshot = Set.copyOf(rule);
        Set<String> grantsSnapshot = Set.copyOf(grants);
        return withArguments(arguments, (directory, input) -> directory.callRaw(name, ruleSnapshot, grantsSnapshot, input));
    }

    private <T> Mono<T> withArguments(final Map<String, Object> arguments,
                                    final BiFunction<RemoteToolDirectory, Map<String, Object>, Mono<T>> operation) {
        // Own nested input at assembly; each subscription receives a fresh copy and a directory lease.
        var json = new ObjectMapper();
        var input = json.valueToTree(arguments);
        return withSnapshot(directory -> operation.apply(directory, json.convertValue(input.deepCopy(), new TypeReference<Map<String, Object>>() { })));
    }

    private Mono<Void> release(final Generation generation) {
        return Mono.defer(() -> {
            synchronized (lock) {
                if (--generation.references < 0) {
                    throw new IllegalStateException("Double lease release");
                }
            }
            return closeIdle();
        });
    }

    private Mono<Void> closeIdle() {
        List<Mono<Void>> tasks = new ArrayList<>();
        synchronized (lock) {
            for (Generation generation : generations) {
                if (generation.retired && generation.references == 0) {
                    if (Objects.isNull(generation.cleanup)) {
                        List<RemoteMcpEndpoint> clients = List.copyOf(generation.clients);
                        generation.cleanup = Flux.fromIterable(clients)
                            .flatMap(
                                client ->
                                    Mono.defer(client::closeGracefully)
                                        .timeout(Duration.ofSeconds(2))
                                        .retry(1)
                                        .onErrorResume(error -> {
                                            synchronized (lock) {
                                                generation.cleanupFailed = true;
                                                if (cleanupFailures.size() < 16) {
                                                    cleanupFailures.add("generation " + generation.version + ": " + error.getClass().getSimpleName());
                                                }
                                                cleanupQuarantine.add(client);
                                            }
                                            return Mono.empty();
                                        }),
                                8
                            )
                            .then()
                            .doOnTerminate(() -> {
                                synchronized (lock) {
                                    // A failed close stays quarantined, but successful siblings and the completed
                                    // generation are released so one endpoint cannot consume the whole budget.
                                    generations.remove(generation);
                                    owners.keySet().removeAll(clients);
                                    signalDrain();
                                }
                            })
                            .cache();
                    }
                    tasks.add(generation.cleanup);
                }
            }
        }
        return Mono.when(tasks);
    }

    /**
     * visible.
     * @param rule trusted rule value
     * @param grants trusted grants value
     * @return operation result
     */
    public Set<String> visible(final Set<String> rule, final Set<String> grants) {
        synchronized (lock) {
            if (closed || Objects.isNull(current)) {
                throw new CatalogUnavailableException();
            }
            return current.directory.visible(rule, grants);
        }
    }

    /**
     * diagnostics.
     * @return operation result
     */
    public Map<String, Object> diagnostics() {
        return diagnosticsState().toMap();
    }

    /**
     * Return an immutable, typed lifecycle snapshot; no request data or credentials.
     * @return lifecycle state captured under the generation lock
     */
    public Diagnostics diagnosticsState() {
        synchronized (lock) {
            return new Diagnostics(closed, Objects.nonNull(updatingGeneration), generations.size(), owners.size() + cleanupQuarantine.size(),
                    generations.stream().mapToInt(g -> g.references).sum(),
                    generations.stream().flatMap(g -> g.clients.stream()).mapToInt(RemoteMcpEndpoint::pending).sum()
                            + cleanupQuarantine.stream().mapToInt(RemoteMcpEndpoint::pending).sum(),
                    Objects.isNull(current) ? 0L : current.version, cleanupFailures, Objects.isNull(current) ? List.of() : current.capabilities);
        }
    }

    /**
     * definitions.
     * @param rule trusted rule value
     * @param grants trusted grants value
     * @return operation result
     */
    public Map<String, McpSchema.Tool> definitions(final Set<String> rule, final Set<String> grants) {
        synchronized (lock) {
            if (closed || Objects.isNull(current)) {
                throw new CatalogUnavailableException();
            }
            return current.directory.definitions(rule, grants);
        }
    }

    /**
     * Keep one generation leased across a whole discover/list/call operation.
     * @param <T> operation result type
     * @param operation trusted operation value
     * @return operation result
     */
    public <T> Mono<T> withSnapshot(final Function<RemoteToolDirectory, Mono<T>> operation) {
        return withSnapshot(operation, () -> true);
    }

    <T> Mono<T> withSnapshot(final Function<RemoteToolDirectory, Mono<T>> operation, final BooleanSupplier admission) {
        return Mono.usingWhen(
            acquire(admission),
            generation -> operation.apply(generation.directory),
            this::release,
            (generation, error) -> release(generation),
            this::release
        );
    }

    /**
     * close Gracefully.
     * @return operation result
     */
    public Mono<Void> closeGracefully() {
        return Mono.defer(() -> {
            synchronized (lock) {
                closed = true;
                if (Objects.nonNull(current)) {
                    current.retired = true;
                }
                current = null;
                signalDrain();
            }
            return closeIdle()
                .then(Mono.defer(this::retryQuarantined))
                .then(
                    Mono.defer(() -> {
                        synchronized (lock) {
                            return cleanupQuarantine.isEmpty()
                                    ? drained.asMono()
                                    : Mono.error(new IllegalStateException("Client cleanup failed"));
                        }
                    })
                )
                .timeout(Duration.ofSeconds(6));
        });
    }

    private Mono<Void> retryQuarantined() {
        List<RemoteMcpEndpoint> clients;
        synchronized (lock) {
            clients = List.copyOf(cleanupQuarantine);
        }
        return Flux.fromIterable(clients).flatMap(client -> Mono.defer(client::closeGracefully)
                .timeout(Duration.ofSeconds(2)).doOnSuccess(ignored -> {
                    synchronized (lock) {
                        cleanupQuarantine.remove(client);
                    }
                }).onErrorComplete(), 8).then();
    }

    private void signalDrain() {
        if (closed && Objects.isNull(updatingGeneration) && generations.isEmpty()) {
            drained.tryEmitEmpty();
        }
    }

    /** Immutable lifecycle diagnostics; map export is retained for existing management consumers. */
    public record Diagnostics(boolean closed, boolean updating, int generations, int clients, int references, int pending,
                              long currentVersion, List<String> cleanupFailures, List<RemoteProtocolCapability> capabilities) {

        public Diagnostics(final boolean closed, final boolean updating, final int generations, final int clients, final int references,
                           final int pending, final long currentVersion, final List<String> cleanupFailures) {
            this(closed, updating, generations, clients, references, pending, currentVersion, cleanupFailures, List.of());
        }

        public Diagnostics {
            cleanupFailures = List.copyOf(cleanupFailures);
            capabilities = List.copyOf(capabilities);
        }

        /**
         * Preserve the existing secret-free management export without changing the typed snapshot.
         * @return immutable legacy field map
         */
        public Map<String, Object> toMap() {
            return Map.of("closed", closed, "updating", updating, "generations", generations, "clients", clients,
                    "references", references, "pending", pending, "currentVersion", currentVersion, "cleanupFailures", cleanupFailures,
                    "capabilities", capabilities.stream().map(RemoteProtocolCapability::toMap).toList());
        }
    }

    public record Config(String name, String credentialVersion, AgentGatewayAggregationConfig.ProtocolProfile protocolProfile,
                         Supplier<RemoteMcpEndpoint> create) {
        public Config(final String name, final String credentialVersion, final Supplier<RemoteMcpEndpoint> create) {
            this(name, credentialVersion, AgentGatewayAggregationConfig.ProtocolProfile.LEGACY_2025_06_18, create);
        }

        public Config {
            if (
                Objects.isNull(name)
                    || !name.matches("[A-Za-z0-9_-]{1,48}")
                    || Objects.isNull(credentialVersion)
                    || credentialVersion.isBlank()
                    || Objects.isNull(protocolProfile)
                    || Objects.isNull(create)
            ) {
                throw new IllegalArgumentException("Invalid controlled target configuration");
            }
        }
    }

    private record DiscoveredTarget(RemoteToolDirectory.Target target, RemoteProtocolCapability capability) {
    }

    private static final class Generation {

        private final long version;

        private final List<RemoteMcpEndpoint> clients = new ArrayList<>();

        private RemoteToolDirectory directory;

        private List<RemoteProtocolCapability> capabilities = List.of();

        private int references;

        private boolean retired;

        private boolean cleanupFailed;

        private Mono<Void> cleanup;

        Generation(final long version) {
            this.version = version;
        }
    }

    record RefreshPolicy(BooleanSupplier stillCurrent, int concurrency, LongConsumer published, boolean preserveCurrent) {
    }
}

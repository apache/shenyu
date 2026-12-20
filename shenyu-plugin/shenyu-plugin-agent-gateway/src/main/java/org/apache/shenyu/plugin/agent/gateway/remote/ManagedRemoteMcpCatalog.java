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
import com.google.gson.JsonObject;
import io.modelcontextprotocol.common.McpTransportContext;
import org.apache.shenyu.common.dto.AgentGatewayAggregationConfig;
import org.apache.shenyu.common.dto.AgentGatewayAdmissionConfig;
import org.apache.shenyu.common.config.contract.ConfigurationContractRegistry;
import org.apache.shenyu.common.config.contract.ConfigurationScope;
import org.apache.shenyu.common.config.contract.ConfigurationValidation;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.metrics.AgentRuntimeMetrics;
import org.apache.shenyu.common.metrics.AgentCatalogMetrics;
import org.apache.shenyu.common.tracing.AgentTraceContext;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpExecutionContext;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpRemoteCatalog;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpResourceAdmission;
import org.apache.shenyu.common.metrics.AgentMcpCatalogMetrics;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpRemoteCatalog.CatalogUnavailableException;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.core.scheduler.Scheduler;
import reactor.core.scheduler.Schedulers;

import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.time.Duration;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ArrayBlockingQueue;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.BooleanSupplier;
import java.util.function.Function;
import java.util.function.LongSupplier;

/** Managed, opt-in catalog fed exclusively by the trusted plugin data-sync channel. */
public final class ManagedRemoteMcpCatalog implements AgentMcpRemoteCatalog, AutoCloseable {

    private static final Logger LOG = LoggerFactory.getLogger(ManagedRemoteMcpCatalog.class);

    private static final ObjectMapper JSON = new ObjectMapper();

    private static final int CONFIG_QUEUE_CAPACITY = 16;

    private static final int MAX_GENERATIONS = 3;

    private static final int MAX_CONFIG_BYTES = 16 * 1024;

    private static final Duration INITIAL_CATALOG_TIMEOUT = Duration.ofSeconds(6);

    private static final String CONFIG_SCHEDULER_NAME = "agent-mcp-config";

    private static final String REFRESH_SCHEDULER_NAME = "agent-mcp-refresh";

    private static final String DEADLINE_CONTEXT_KEY = "deadline";

    private final RemoteCatalogLifecycle lifecycle;

    private final Set<URI> allowedEndpoints;

    private final Set<String> localNames;

    private final RemoteServiceCredentialResolver credentials;

    private final AgentMcpResourceAdmission.ResourceAdmissionController admission;

    private final boolean ownsAdmission;

    private List<AgentGatewayAggregationConfig.Server> publishedServers = List.of();

    private final Scheduler scheduler;

    private final Scheduler timer;

    private final LongSupplier monotonicTime;

    private final AgentMcpCatalogMetrics metrics;

    private final Sinks.Many<ControlUpdate> updates = Sinks.many().unicast().onBackpressureBuffer(new ArrayBlockingQueue<>(CONFIG_QUEUE_CAPACITY));

    private final AtomicLong revision = new AtomicLong();

    private final Set<Sinks.One<Long>> completions = new HashSet<>();

    private final Disposable worker;

    private final AgentCatalogMetrics catalogMetrics;

    private volatile String lastFailure = "";

    private volatile boolean closed;

    private Disposable nextRefresh;

    private int consecutiveFailures;

    private long nextRefreshAt;

    private long refreshAttempts;

    private long refreshFailures;

    private long recoveries;

    private boolean remoteConfigured;

    private boolean published;

    private long lastSuccessNanos;

    private long freshnessNanos;

    /**
     * Managed Remote Mcp Catalog.
     * @param allowedEndpoints trusted allowedEndpoints value
     * @param localNames trusted localNames value
     * @param credentials trusted credentials value
     */
    public ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames, final RemoteServiceCredentialResolver credentials) {
        this(allowedEndpoints, localNames, credentials, false);
    }

    /**
     * Managed Remote Mcp Catalog with admission configuration.
     * @param allowedEndpoints trusted allowedEndpoints value
     * @param localNames trusted localNames value
     * @param credentials trusted credentials value
     * @param admission shared application admission controller
     */
    public ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames,
                                   final RemoteServiceCredentialResolver credentials,
                                   final AgentMcpResourceAdmission.ResourceAdmissionController admission) {
        this(allowedEndpoints, localNames, credentials, admission, false);
    }

    /**
     * Create a managed catalog sharing the application admission controller.
     * @param allowedEndpoints trusted endpoints
     * @param localNames local tool names
     * @param credentials fixed service credentials
     * @param admission shared resource controller
     * @param resourcesEnabled resource discovery opt-in
     */
    public ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames,
                                   final RemoteServiceCredentialResolver credentials,
                                   final AgentMcpResourceAdmission.ResourceAdmissionController admission, final boolean resourcesEnabled) {
        this(allowedEndpoints, localNames, credentials, resourcesEnabled, false, Schedulers.newBoundedElastic(1, CONFIG_QUEUE_CAPACITY, CONFIG_SCHEDULER_NAME),
                Schedulers.newSingle(REFRESH_SCHEDULER_NAME), System::nanoTime, admission);
    }

    /**
     * Create a managed catalog with optional remote resource discovery.
     * @param allowedEndpoints trusted endpoint allowlist
     * @param localNames reserved local tool names
     * @param credentials trusted service credential resolver
     * @param resourcesEnabled opt in to remote resource discovery
     */
    public ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                                   final boolean resourcesEnabled) {
        this(allowedEndpoints, localNames, credentials, resourcesEnabled, Schedulers.newBoundedElastic(1, CONFIG_QUEUE_CAPACITY, CONFIG_SCHEDULER_NAME),
                Schedulers.newSingle(REFRESH_SCHEDULER_NAME), System::nanoTime,
                AgentMcpResourceAdmission.create(AgentGatewayAdmissionConfig.parse(null)));
    }

    ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                           final Scheduler scheduler, final Scheduler timer) {
        this(allowedEndpoints, localNames, credentials, scheduler, timer, () -> timer.now(TimeUnit.NANOSECONDS));
    }

    ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                           final Scheduler scheduler, final Scheduler timer, final LongSupplier monotonicTime) {
        this(allowedEndpoints, localNames, credentials, false, scheduler, timer, monotonicTime, AgentMcpResourceAdmission.create(AgentGatewayAdmissionConfig.parse(null)));
    }

    ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                           final boolean resourcesEnabled, final Scheduler scheduler, final Scheduler timer) {
        this(allowedEndpoints, localNames, credentials, resourcesEnabled, scheduler, timer, () -> timer.now(TimeUnit.NANOSECONDS),
                AgentMcpResourceAdmission.create(AgentGatewayAdmissionConfig.parse(null)));
    }

    public ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames,
                                   final RemoteServiceCredentialResolver credentials,
                                   final AgentMcpResourceAdmission.ResourceAdmissionController admission,
                                   final boolean resourcesEnabled, final boolean promptsEnabled) {
        this(allowedEndpoints, localNames, credentials, resourcesEnabled, promptsEnabled,
                Schedulers.newBoundedElastic(1, CONFIG_QUEUE_CAPACITY, CONFIG_SCHEDULER_NAME), Schedulers.newSingle(REFRESH_SCHEDULER_NAME), System::nanoTime, admission);
    }

    private ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                                    final boolean resourcesEnabled, final Scheduler scheduler, final Scheduler timer, final LongSupplier monotonicTime,
                                    final AgentMcpResourceAdmission.ResourceAdmissionController admission) {
        this(allowedEndpoints, localNames, credentials, resourcesEnabled, false, scheduler, timer, monotonicTime, admission, true);
    }

    ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                            final boolean resourcesEnabled, final boolean promptsEnabled, final Scheduler scheduler, final Scheduler timer, final LongSupplier monotonicTime,
                                    final AgentMcpResourceAdmission.ResourceAdmissionController admission) {
        this(allowedEndpoints, localNames, credentials, resourcesEnabled, promptsEnabled, scheduler, timer, monotonicTime, admission, false);
    }

    private ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                                    final boolean resourcesEnabled, final boolean promptsEnabled, final Scheduler scheduler, final Scheduler timer, final LongSupplier monotonicTime,
                                    final AgentMcpResourceAdmission.ResourceAdmissionController admission, final boolean ownsAdmission) {
        this.admission = Objects.requireNonNull(admission, "admission");
        this.ownsAdmission = ownsAdmission;
        try {
            // Revision changes, withdrawal and final publication share the same monitor.
            lifecycle = new RemoteCatalogLifecycle(MAX_GENERATIONS, AgentGatewayAggregationConfig.DEFAULT_REFRESH_CONCURRENCY, resourcesEnabled, promptsEnabled, this);
            this.scheduler = Objects.requireNonNull(scheduler, "scheduler");
            this.timer = Objects.requireNonNull(timer, "timer");
            this.monotonicTime = Objects.requireNonNull(monotonicTime, "monotonicTime");
            this.allowedEndpoints = Set.copyOf(allowedEndpoints);
            this.localNames = Set.copyOf(localNames);
            this.credentials = Objects.requireNonNull(credentials, "credentials");
            this.allowedEndpoints.forEach(RemoteTransportPolicy::endpoint);
            // The single owned subscription belongs to the control-plane lifecycle, never a request.
            lifecycle.refresh(List.of()).block(INITIAL_CATALOG_TIMEOUT);
            worker = updates.asFlux().publishOn(scheduler, 1).concatMap(update -> applyUpdate(update).subscribeOn(scheduler), 1).subscribe();
            catalogMetrics = AgentCatalogMetrics.register(() -> {
                Diagnostics state = diagnosticsState();
                RemoteCatalogLifecycle.Diagnostics lifecycleState = state.lifecycle();
                return new AgentCatalogMetrics.Snapshot(!closed && !lifecycleState.closed() && lifecycleState.currentVersion() > 0,
                        lifecycleState.updating(), lifecycleState.generations(), lifecycleState.clients(), lifecycleState.references(),
                        lifecycleState.pending(),
                        !state.lastFailure().isEmpty() || !lifecycleState.cleanupFailures().isEmpty());
            });
            metrics = new AgentMcpCatalogMetrics(this::metricsSnapshot);
            if (!metrics.register()) {
                LOG.warn("Agent MCP catalog metrics source budget exhausted");
            }
        } catch (RuntimeException error) {
            if (ownsAdmission) {
                this.admission.close();
            }
            if (Objects.nonNull(scheduler)) {
                scheduler.dispose();
            }
            if (Objects.nonNull(timer)) {
                timer.dispose();
            }
            throw error;
        }
    }

    private Mono<Long> applyUpdate(final ControlUpdate update) {
        return Mono.defer(() -> {
            if (!isCurrent(update)) {
                complete(update, null, null);
                return Mono.empty();
            }
            if (!update.rejection().isEmpty()) {
                recordFailure(update.sequence(), update.rejection());
                return lifecycle.withdrawAsync().then(Mono.defer(() -> {
                    complete(update, null, new IllegalArgumentException(update.rejection()));
                    return Mono.empty();
                }));
            }
            AgentGatewayAggregationConfig config;
            try {
                validateConfiguration(update.source());
                config = AgentGatewayAggregationConfig.parsePluginConfig(update.source());
            } catch (IllegalArgumentException error) {
                recordFailure(update.sequence(), error.getClass().getSimpleName());
                complete(update, null, error);
                return lifecycle.withdrawAsync().then(Mono.empty());
            }
            if (!beginRefresh(update, config)) {
                complete(update, null, null);
                return Mono.empty();
            }
            Mono<Void> retirement = published && !isFresh() ? lifecycle.withdrawAsync() : Mono.empty();
            return retirement.then(Mono.defer(() -> isCurrent(update) ? refreshCatalog(config, () -> isCurrent(update)) : Mono.empty()))
                    .doOnNext(version -> refreshSucceeded(update, config, version))
                    .onErrorResume(error -> (isCurrent(update) ? lifecycle.withdrawAsync() : Mono.<Void>empty()).then(Mono.defer(() -> {
                        refreshFailed(update, config, error);
                        return Mono.empty();
                    })))
                    .switchIfEmpty(Mono.defer(() -> {
                        complete(update, null, null);
                        return Mono.empty();
                    }));
        });
    }

    private boolean isCurrent(final ControlUpdate update) {
        return !closed && update.sequence() == revision.get();
    }

    private synchronized boolean beginRefresh(final ControlUpdate update, final AgentGatewayAggregationConfig config) {
        if (!isCurrent(update)) {
            return false;
        }
        remoteConfigured = !config.servers().isEmpty();
        if (remoteConfigured) {
            refreshAttempts++;
        }
        return true;
    }

    private synchronized void refreshSucceeded(final ControlUpdate update, final AgentGatewayAggregationConfig config, final long version) {
        if (isCurrent(update)) {
            if (remoteConfigured) {
                if (consecutiveFailures > 0) {
                    recoveries++;
                    LOG.info("Agent MCP remote catalog recovered");
                }
            }
            consecutiveFailures = 0;
            lastFailure = "";
            scheduleNext(update, config, config.refreshPolicy().nextDelay(0));
            complete(update, version, null);
        } else {
            complete(update, null, null);
        }
    }

    private synchronized void recordPublication(final AgentGatewayAggregationConfig config) {
        publishedServers = config.servers();
        published = !config.servers().isEmpty();
        lastSuccessNanos = monotonicTime.getAsLong();
        freshnessNanos = config.refreshPolicy().refreshInterval().toNanos();
    }

    // Called under the lifecycle's shared monitor, atomically with lease acquisition.
    private boolean isFresh() {
        return !remoteConfigured || published && Math.max(0L, monotonicTime.getAsLong() - lastSuccessNanos) < freshnessNanos;
    }

    private synchronized void refreshFailed(final ControlUpdate update, final AgentGatewayAggregationConfig config, final Throwable error) {
        if (isCurrent(update)) {
            if (remoteConfigured) {
                refreshFailures++;
            }
            lastFailure = error.getClass().getSimpleName();
            consecutiveFailures = Math.min(consecutiveFailures + 1, config.refreshPolicy().maxRetries() + 1);
            LOG.warn("Agent MCP catalog refresh failed ({})", lastFailure);
            Duration delay = error instanceof SecurityException || error instanceof IllegalArgumentException
                    ? config.refreshPolicy().refreshInterval() : config.refreshPolicy().nextDelay(consecutiveFailures);
            scheduleNext(update, config, delay);
        }
        complete(update, null, error);
    }

    private void scheduleNext(final ControlUpdate update, final AgentGatewayAggregationConfig config, final Duration delay) {
        cancelNextRefresh();
        // Cleanup diagnostics include historical failures. The lifecycle enforces the live quarantine limit.
        if (!config.servers().isEmpty()) {
            nextRefreshAt = timer.now(TimeUnit.MILLISECONDS) + delay.toMillis();
            ControlUpdate scheduled = new ControlUpdate(update.sequence(), update.source());
            nextRefresh = timer.schedule(() -> enqueueScheduled(scheduled), delay.toMillis(), TimeUnit.MILLISECONDS);
        }
    }

    private synchronized void enqueueScheduled(final ControlUpdate update) {
        if (isCurrent(update)) {
            nextRefresh = null;
            nextRefreshAt = 0;
            enqueue(update);
        }
    }

    private void cancelNextRefresh() {
        if (Objects.nonNull(nextRefresh)) {
            nextRefresh.dispose();
            nextRefresh = null;
        }
        nextRefreshAt = 0;
    }

    /**
     * Enqueue an immutable data-sync event without blocking its callback thread.
     * @param plugin authoritative plugin data
     */
    public synchronized void accept(final PluginData plugin) {
        if (closed) {
            return;
        }
        boolean enabled = Boolean.TRUE.equals(plugin.getEnabled());
        String source = enabled && Objects.nonNull(plugin.getConfig()) ? plugin.getConfig() : "{}";
        if (source.getBytes(StandardCharsets.UTF_8).length <= MAX_CONFIG_BYTES) {
            try {
                validateConfiguration(source);
            } catch (IllegalArgumentException error) {
                lastFailure = error.getClass().getSimpleName();
                LOG.warn("Agent MCP invalid configuration rejected before catalog preparation");
                return;
            }
        }
        final long sequence = revision.incrementAndGet();
        cancelNextRefresh();
        consecutiveFailures = 0;
        // Diagnostics belong to the newest event, even if an older update is fenced before reserve().
        lastFailure = "";
        if (!enabled || !canRetain(source)) {
            remoteConfigured = false;
            published = false;
            lifecycle.withdraw();
        }
        if (source.getBytes(StandardCharsets.UTF_8).length > MAX_CONFIG_BYTES) {
            lifecycle.withdraw();
            lastFailure = "ConfigurationByteLimit";
            enqueue(new ControlUpdate(sequence, null, null, lastFailure));
            return;
        }
        enqueue(new ControlUpdate(sequence, source));
    }

    private void enqueue(final ControlUpdate update) {
        Sinks.EmitResult result = updates.tryEmitNext(update);
        if (result.isFailure() && !closed) {
            lifecycle.withdraw();
            lastFailure = "ConfigurationQueueRejected";
            LOG.warn("Agent MCP configuration queue rejected an update; remote access withdrawn");
            complete(update, null, new CatalogUnavailableException());
        }
    }

    /**
     * Replace configuration through the same validated operation used by data sync.
     * The owned worker resolves credentials; request cancellation does not replay tool calls.
     * @param source complete trusted plugin config
     * @return published directory generation
     */
    public Mono<Long> reload(final String source) {
        return Mono.defer(() -> {
            Sinks.One<Long> completion = Sinks.one();
            synchronized (this) {
                if (closed) {
                    return Mono.error(new CatalogUnavailableException());
                }
                if (Objects.isNull(source) || source.getBytes(StandardCharsets.UTF_8).length <= MAX_CONFIG_BYTES) {
                    validateConfiguration(source);
                }
                final long sequence = revision.incrementAndGet();
                cancelNextRefresh();
                consecutiveFailures = 0;
                lastFailure = "";
                if (!canRetain(source)) {
                    remoteConfigured = false;
                    published = false;
                    lifecycle.withdraw();
                }
                completions.add(completion);
                if (Objects.nonNull(source) && source.getBytes(StandardCharsets.UTF_8).length > MAX_CONFIG_BYTES) {
                    lastFailure = "ConfigurationByteLimit";
                    enqueue(new ControlUpdate(sequence, null, completion, lastFailure));
                } else {
                    enqueue(new ControlUpdate(sequence, source, completion));
                }
            }
            return completion.asMono();
        });
    }

    private boolean canRetain(final String source) {
        try {
            return published && publishedServers.equals(AgentGatewayAggregationConfig.parsePluginConfig(source).servers());
        } catch (IllegalArgumentException error) {
            return false;
        }
    }

    private static void validateConfiguration(final String source) {
        ConfigurationValidation validation = ConfigurationContractRegistry.shared().validate("agentGateway", ConfigurationScope.PLUGIN, "1", source);
        if (validation.status() == ConfigurationValidation.Status.INVALID) {
            throw new IllegalArgumentException("Invalid Agent Gateway aggregation configuration");
        }
    }

    private synchronized void complete(final ControlUpdate update, final Long version, final Throwable error) {
        if (Objects.nonNull(update.completion())) {
            completions.remove(update.completion());
            if (Objects.nonNull(error)) {
                update.completion().tryEmitError(error);
            } else if (Objects.nonNull(version)) {
                update.completion().tryEmitValue(version);
            } else {
                update.completion().tryEmitEmpty();
            }
        }
    }

    private Mono<Long> refreshCatalog(final AgentGatewayAggregationConfig config, final BooleanSupplier stillCurrent) {
        return Mono.defer(() -> {
            List<RemoteCatalogLifecycle.Config> targets = new ArrayList<>();
            for (AgentGatewayAggregationConfig.Server server : config.servers()) {
                RemoteServerBinding.Config reference = new RemoteServerBinding.Config(server.name(), server.endpoint(), server.credentialRef(), server.credentialVersion());
                targets.add(RemoteServerBinding.resolve(reference, server.protocolProfile(), allowedEndpoints, credentials::resolve).lifecycleConfig());
            }
            return lifecycle.refresh(targets,
                    List.of(),
                    localNames,
                    new RemoteCatalogLifecycle.RefreshPolicy(stillCurrent, config.refreshConcurrency(), ignored -> {
                        admission.replace(AgentMcpResourceAdmission.create(config.admission()));
                        recordPublication(config);
                    }, published && publishedServers.equals(config.servers())));
        });
    }

    @Override
    public Mono<ObjectNode> withSnapshot(final Function<Snapshot, Mono<ObjectNode>> operation) {
        return Mono.deferContextual(context -> {
            AgentRuntimeMetrics metrics = context.getOrDefault(AgentRuntimeMetrics.KEY, AgentRuntimeMetrics.NOOP);
            java.util.concurrent.atomic.AtomicBoolean acquired = new java.util.concurrent.atomic.AtomicBoolean();
            return lifecycle.withSnapshot(directory -> {
                acquired.set(true);
                AgentRuntimeMetrics.safely(() -> metrics.catalog(true));
                return operation.apply(new CatalogSnapshot(directory));
            }, this::isFresh).doOnError(CatalogUnavailableException.class, error -> {
                if (!acquired.get()) {
                    AgentRuntimeMetrics.safely(() -> metrics.catalog(false));
                }
            });
        });
    }

    @Override
    public AgentMcpResourceAdmission admission() {
        return admission;
    }

    /**
     * Current validated admission limits.
     * @return immutable trusted configuration
     */
    public AgentGatewayAdmissionConfig admissionConfig() {
        return admission.config();
    }

    /**
     * Secret-free lifecycle diagnostics for management and verification.
     * @return immutable diagnostic values
     */
    public Map<String, Object> diagnostics() {
        Diagnostics state = diagnosticsState();
        Map<String, Object> result = new LinkedHashMap<>(state.lifecycle().toMap());
        result.put("lastFailure", state.lastFailure());
        AgentGatewayAdmissionConfig config = admission.config();
        result.put("admission", Map.of("globalInFlight", config.globalInFlight(), "globalQueued", config.globalQueued(),
                "localInFlight", config.localInFlight(), "localQueued", config.localQueued(),
                "remoteInFlight", config.remoteInFlight(), "remoteQueued", config.remoteQueued()));
        result.put("refreshAttempts", state.refresh().attempts());
        result.put("refreshFailures", state.refresh().failures());
        result.put("recoveries", state.refresh().recoveries());
        result.put("consecutiveFailures", state.refresh().consecutiveFailures());
        result.put("lastSuccessAgeMillis", state.refresh().lastSuccessAgeMillis());
        result.put("remoteConfigured", state.refresh().configured());
        result.put("available", state.refresh().available());
        result.put("failureActive", state.refresh().failureActive());
        return Map.copyOf(result);
    }

    /**
     * Capture typed lifecycle and current control-update failure diagnostics.
     * @return immutable control-plane diagnostic snapshot
     */
    public synchronized Diagnostics diagnosticsState() {
        return new Diagnostics(lifecycle.diagnosticsState(), revision.get(), lastFailure, metricsSnapshot());
    }

    private synchronized AgentMcpCatalogMetrics.Snapshot metricsSnapshot() {
        long age = published ? TimeUnit.NANOSECONDS.toMillis(Math.max(0L, monotonicTime.getAsLong() - lastSuccessNanos)) : -1L;
        boolean available = !closed && remoteConfigured && isFresh() && lifecycle.diagnosticsState().currentVersion() > 0L;
        return new AgentMcpCatalogMetrics.Snapshot(refreshAttempts, refreshFailures, recoveries, consecutiveFailures, age,
                remoteConfigured, available, !lastFailure.isEmpty());
    }

    synchronized RefreshTiming refreshTiming() {
        return new RefreshTiming(consecutiveFailures, nextRefreshAt);
    }

    private synchronized void recordFailure(final long sequence, final String category) {
        if (sequence == revision.get()) {
            lastFailure = category;
        }
    }

    /**
     * Stop owned configuration work and drain the catalog before process exit.
     * @return cleanup completion, or explicit cleanup failure
     */
    public Mono<Void> closeAsync() {
        return Mono.defer(() -> {
            synchronized (this) {
                closed = true;
                revision.incrementAndGet();
                cancelNextRefresh();
                lifecycle.withdraw();
                remoteConfigured = false;
                published = false;
                metrics.unregister();
                List<Sinks.One<Long>> waiting = List.copyOf(completions);
                completions.clear();
                waiting.forEach(completion -> completion.tryEmitError(new CatalogUnavailableException()));
            }
            catalogMetrics.close();
            if (ownsAdmission) {
                admission.close();
            }
            worker.dispose();
            timer.dispose();
            scheduler.dispose();
            return lifecycle.closeGracefully();
        });
    }

    @Override
    public void close() {
        closeAsync().block(Duration.ofSeconds(8));
    }

    /** Failure is scoped to revision; empty means no failure recorded, not a ready catalog. */
    public record Diagnostics(RemoteCatalogLifecycle.Diagnostics lifecycle, long revision, String lastFailure, AgentMcpCatalogMetrics.Snapshot refresh) {
    }

    private record ControlUpdate(long sequence, String source, Sinks.One<Long> completion, String rejection) {

        private ControlUpdate(final long sequence, final String source) {
            this(sequence, source, null, "");
        }

        private ControlUpdate(final long sequence, final String source, final Sinks.One<Long> completion) {
            this(sequence, source, completion, "");
        }
    }

    record RefreshTiming(int consecutiveFailures, long nextRefreshAt) {
    }

    private static final class CatalogSnapshot implements Snapshot {

        private final RemoteToolDirectory directory;

        private CatalogSnapshot(final RemoteToolDirectory directory) {
            this.directory = directory;
        }

        @Override
        public Map<String, ObjectNode> definitions() {
            Map<String, ObjectNode> result = new LinkedHashMap<>();
            directory.definitions(directory.names(), directory.names()).forEach((name, tool) -> result.put(name, JSON.valueToTree(tool)));
            return Map.copyOf(result);
        }

        @Override
        public Map<String, ObjectNode> resourceDefinitions() {
            return directory.resources().definitions();
        }

        @Override
        public Map<String, ObjectNode> promptDefinitions() {
            return directory.prompts().definitions();
        }

        @Override
        public Mono<ObjectNode> getPrompt(final String name, final Map<String, String> arguments, final AgentMcpExecutionContext context) {
            return directory.prompts().get(name, context.getAllowedPrompts(), arguments)
                    .contextWrite(value -> value.put(McpTransportContext.KEY, McpTransportContext.create(Map.of(DEADLINE_CONTEXT_KEY, context.getDeadline()))));
        }

        @Override
        public Mono<ObjectNode> readResource(final String uri, final AgentMcpExecutionContext context) {
            return directory.resources().read(uri, context.getAllowedResources())
                    .contextWrite(value -> value.put(McpTransportContext.KEY, McpTransportContext.create(Map.of(DEADLINE_CONTEXT_KEY, context.getDeadline()))));
        }

        @Override
        public Mono<ObjectNode> invoke(final String name, final JsonObject arguments, final AgentMcpExecutionContext context) {
            Map<String, Object> values;
            try {
                values = JSON.readValue(arguments.toString(), new TypeReference<Map<String, Object>>() { });
            } catch (Exception error) {
                return Mono.error(new IllegalArgumentException("Invalid private arguments"));
            }
            return directory
                .callRaw(name, context.getRuleTools(), context.getAllowedTools(), values)
                .contextWrite(value -> value.put(McpTransportContext.KEY, McpTransportContext.create(Map.of(
                        "subject", context.getSubject(), DEADLINE_CONTEXT_KEY, context.getDeadline(),
                        AgentTraceContext.HEADERS_KEY, AgentTraceContext.headers(value.getOrDefault(AgentTraceContext.HEADERS_KEY, null))))));
        }
    }
}

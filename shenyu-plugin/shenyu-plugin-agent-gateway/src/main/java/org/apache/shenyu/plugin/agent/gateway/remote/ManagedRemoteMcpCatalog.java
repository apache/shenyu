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
import org.apache.shenyu.common.config.contract.ConfigurationContractRegistry;
import org.apache.shenyu.common.config.contract.ConfigurationScope;
import org.apache.shenyu.common.config.contract.ConfigurationValidation;
import org.apache.shenyu.common.dto.AgentGatewayAdmissionConfig;
import org.apache.shenyu.common.dto.AgentGatewayAggregationConfig;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.metrics.AgentCatalogMetrics;
import org.apache.shenyu.common.metrics.AgentMcpCatalogMetrics;
import org.apache.shenyu.common.metrics.AgentRuntimeMetrics;
import org.apache.shenyu.common.tracing.AgentTraceContext;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpExecutionContext;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpRemoteCatalog;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpRemoteCatalog.CatalogUnavailableException;
import org.apache.shenyu.plugin.agent.gateway.protocol.AgentMcpResourceAdmission;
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

    private static final ObjectMapper JSON = RemoteMcpHttpSupport.JSON;

    private static final int CONFIG_SCHEDULER_THREAD_CAP = 1;

    private static final int CONFIG_QUEUE_CAPACITY = 16;

    private static final int MAX_CATALOG_GENERATIONS = 3;

    private static final Duration INITIAL_REFRESH_TIMEOUT = Duration.ofSeconds(6);

    private static final int MAX_CONFIGURATION_BYTES = 16384;

    private static final String DEADLINE_CONTEXT_KEY = "deadline";

    private final RemoteCatalogLifecycle lifecycle;

    private final RemoteTransportRouteSet routes;

    private final javax.net.ssl.SSLContext verificationTlsContext;

    private final Set<String> localNames;

    private final RemoteServiceCredentialResolver credentials;

    private final AgentMcpResourceAdmission.ResourceAdmissionController admission;

    private final boolean ownsAdmission;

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

    private long publishedRevision;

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
     * @param admission shared trusted admission controller
     */
    public ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames,
                                   final RemoteServiceCredentialResolver credentials,
                                   final AgentMcpResourceAdmission.ResourceAdmissionController admission) {
        this(allowedEndpoints, localNames, credentials, admission, false);
    }

    /**
     * Managed remote catalog with a shared resource admission controller.
     * @param allowedEndpoints trusted allowedEndpoints value
     * @param localNames trusted localNames value
     * @param credentials trusted credentials value
     * @param admission shared trusted admission controller
     * @param resourcesEnabled whether remote resources are enabled
     */
    public ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames,
                                   final RemoteServiceCredentialResolver credentials,
                                   final AgentMcpResourceAdmission.ResourceAdmissionController admission,
                                   final boolean resourcesEnabled) {
        this(fixedRoutes(allowedEndpoints), localNames, credentials, admission, resourcesEnabled, null);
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
        this(fixedRoutes(allowedEndpoints), localNames, credentials, null, resourcesEnabled, null);
    }

    private ManagedRemoteMcpCatalog(final Set<String> allowedRoutes, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                                    final AgentMcpResourceAdmission.ResourceAdmissionController admission,
                                    final boolean resourcesEnabled, final javax.net.ssl.SSLContext verificationTlsContext) {
        this(allowedRoutes, localNames, credentials, admission, resourcesEnabled, false, verificationTlsContext);
    }

    private ManagedRemoteMcpCatalog(final Set<String> allowedRoutes, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                                    final AgentMcpResourceAdmission.ResourceAdmissionController admission, final boolean resourcesEnabled,
                                    final boolean promptsEnabled, final javax.net.ssl.SSLContext verificationTlsContext) {
        this(allowedRoutes, localNames, credentials, resourcesEnabled, Schedulers.newBoundedElastic(CONFIG_SCHEDULER_THREAD_CAP, CONFIG_QUEUE_CAPACITY, "agent-mcp-config"),
                Schedulers.newSingle("agent-mcp-refresh"), System::nanoTime, admission, promptsEnabled, verificationTlsContext);
    }

    ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                           final Scheduler scheduler, final Scheduler timer) {
        this(allowedEndpoints, localNames, credentials, scheduler, timer, () -> timer.now(TimeUnit.NANOSECONDS));
    }

    ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                           final Scheduler scheduler, final Scheduler timer, final LongSupplier monotonicTime) {
        this(allowedEndpoints, localNames, credentials, false, scheduler, timer, monotonicTime);
    }

    ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                           final boolean resourcesEnabled, final Scheduler scheduler, final Scheduler timer) {
        this(allowedEndpoints, localNames, credentials, resourcesEnabled, scheduler, timer, () -> timer.now(TimeUnit.NANOSECONDS));
    }

    private ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                                    final boolean resourcesEnabled, final Scheduler scheduler, final Scheduler timer, final LongSupplier monotonicTime) {
        this(allowedEndpoints, localNames, credentials, resourcesEnabled, scheduler, timer, monotonicTime, null);
    }

    ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                            final boolean resourcesEnabled, final Scheduler scheduler, final Scheduler timer, final LongSupplier monotonicTime,
                            final AgentMcpResourceAdmission.ResourceAdmissionController admission) {
        this(fixedRoutes(allowedEndpoints), localNames, credentials, resourcesEnabled, scheduler, timer, monotonicTime, admission, false, null);
    }

    ManagedRemoteMcpCatalog(final Set<URI> allowedEndpoints, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                            final boolean resourcesEnabled, final boolean promptsEnabled, final Scheduler scheduler, final Scheduler timer,
                            final LongSupplier monotonicTime, final AgentMcpResourceAdmission.ResourceAdmissionController admission) {
        this(fixedRoutes(allowedEndpoints), localNames, credentials, resourcesEnabled, scheduler, timer, monotonicTime, admission, promptsEnabled, null);
    }

    private ManagedRemoteMcpCatalog(final Set<String> allowedRoutes, final Set<String> localNames, final RemoteServiceCredentialResolver credentials,
                                    final boolean resourcesEnabled, final Scheduler scheduler, final Scheduler timer, final LongSupplier monotonicTime,
                                    final AgentMcpResourceAdmission.ResourceAdmissionController admission, final boolean promptsEnabled,
                                    final javax.net.ssl.SSLContext verificationTlsContext) {
        ownsAdmission = Objects.isNull(admission);
        this.admission = ownsAdmission ? AgentMcpResourceAdmission.create(AgentGatewayAdmissionConfig.parse(null)) : admission;
        try {
            // Revision changes, withdrawal and final publication share the same monitor.
            lifecycle = new RemoteCatalogLifecycle(MAX_CATALOG_GENERATIONS, AgentGatewayAggregationConfig.DEFAULT_REFRESH_CONCURRENCY, resourcesEnabled, promptsEnabled, this);
            this.scheduler = Objects.requireNonNull(scheduler, "scheduler");
            this.timer = Objects.requireNonNull(timer, "timer");
            this.monotonicTime = Objects.requireNonNull(monotonicTime, "monotonicTime");
            this.routes = RemoteTransportRouteSet.parse(allowedRoutes);
            this.verificationTlsContext = verificationTlsContext;
            this.localNames = Set.copyOf(localNames);
            this.credentials = Objects.requireNonNull(credentials, "credentials");
            // The single owned subscription belongs to the control-plane lifecycle, never a request.
            lifecycle.refresh(List.of()).block(INITIAL_REFRESH_TIMEOUT);
            worker = updates.asFlux().publishOn(scheduler, 1).concatMap(update -> applyUpdate(update).subscribeOn(scheduler), 1).subscribe();
            metrics = new AgentMcpCatalogMetrics(this::metricsSnapshot);
            if (!metrics.register()) {
                LOG.warn("Agent MCP catalog metrics source budget exhausted");
            }
            catalogMetrics = AgentCatalogMetrics.register(() -> {
                Diagnostics state = diagnosticsState();
                RemoteCatalogLifecycle.Diagnostics lifecycleState = state.lifecycle();
                return new AgentCatalogMetrics.Snapshot(
                        !lifecycleState.closed() && lifecycleState.currentVersion() > 0
                                && (!state.refresh().configured() || state.refresh().available()),
                        lifecycleState.updating(),
                        lifecycleState.generations(),
                        lifecycleState.clients(),
                        lifecycleState.references(),
                        lifecycleState.pending(),
                        !state.lastFailure().isEmpty()
                                || !lifecycleState.cleanupFailures().isEmpty());
            });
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

    /**
     * Create a route-aware managed catalog with default admission.
     * @param allowedRoutes trusted routes
     * @param localNames local tool names
     * @param credentials fixed service credential resolver
     * @return route-aware catalog
     */
    public static ManagedRemoteMcpCatalog forRoutes(final Set<String> allowedRoutes, final Set<String> localNames,
                                                    final RemoteServiceCredentialResolver credentials) {
        return forRoutes(allowedRoutes, localNames, credentials, false);
    }

    /**
     * Create a route-aware managed catalog with default admission.
     * @param allowedRoutes trusted routes
     * @param localNames local tool names
     * @param credentials fixed service credential resolver
     * @param resourcesEnabled whether remote resources are enabled
     * @return route-aware catalog
     */
    public static ManagedRemoteMcpCatalog forRoutes(final Set<String> allowedRoutes, final Set<String> localNames,
                                                    final RemoteServiceCredentialResolver credentials, final boolean resourcesEnabled) {
        return new ManagedRemoteMcpCatalog(allowedRoutes, localNames, credentials, null, resourcesEnabled, null);
    }

    /**
     * Create a route-aware managed catalog sharing the gateway admission controller.
     * @param allowedRoutes trusted routes
     * @param localNames local tool names
     * @param credentials fixed service credential resolver
     * @param admission shared controller
     * @param resourcesEnabled whether remote resources are enabled
     * @return route-aware catalog
     */
    public static ManagedRemoteMcpCatalog forRoutes(final Set<String> allowedRoutes, final Set<String> localNames,
                                                    final RemoteServiceCredentialResolver credentials,
                                                    final AgentMcpResourceAdmission.ResourceAdmissionController admission, final boolean resourcesEnabled) {
        return new ManagedRemoteMcpCatalog(allowedRoutes, localNames, credentials, Objects.requireNonNull(admission), resourcesEnabled, null);
    }

    /**
     * Create a route-aware catalog with independent resource and prompt discovery.
     * @param allowedRoutes trusted routes
     * @param localNames reserved tool names
     * @param credentials service credential resolver
     * @param admission shared admission controller
     * @param resourcesEnabled enable resource discovery
     * @param promptsEnabled enable prompt discovery
     * @return managed catalog
     */
    public static ManagedRemoteMcpCatalog forRoutes(final Set<String> allowedRoutes, final Set<String> localNames,
                                                    final RemoteServiceCredentialResolver credentials,
                                                    final AgentMcpResourceAdmission.ResourceAdmissionController admission,
                                                    final boolean resourcesEnabled, final boolean promptsEnabled) {
        return new ManagedRemoteMcpCatalog(allowedRoutes, localNames, credentials, Objects.requireNonNull(admission), resourcesEnabled, promptsEnabled, null);
    }

    static ManagedRemoteMcpCatalog forRoutesWithVerificationTlsContext(final Set<String> allowedRoutes, final Set<String> localNames,
                                                                       final RemoteServiceCredentialResolver credentials,
                                                                       final javax.net.ssl.SSLContext verificationTlsContext) {
        return new ManagedRemoteMcpCatalog(allowedRoutes, localNames, credentials, null, false, verificationTlsContext);
    }

    private static Set<String> fixedRoutes(final Set<URI> allowedEndpoints) {
        return allowedEndpoints.stream().map(endpoint -> endpoint + "=").collect(java.util.stream.Collectors.toUnmodifiableSet());
    }

    private Mono<Long> applyUpdate(final ControlUpdate update) {
        return Mono.defer(() -> {
            if (!isCurrent(update) || !update.enabled()) {
                complete(update, null, null);
                return lifecycle.closeIdle().then(Mono.empty());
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
                ConfigurationValidation validation = ConfigurationContractRegistry.shared()
                        .validate("agentGateway", ConfigurationScope.PLUGIN, "1", update.source());
                if (validation.status() == ConfigurationValidation.Status.INVALID) {
                    throw new IllegalArgumentException("Invalid Agent Gateway aggregation configuration");
                }
                config = AgentGatewayAggregationConfig.parsePluginConfig(update.source());
            } catch (IllegalArgumentException error) {
                recordFailure(update.sequence(), error.getClass().getSimpleName());
                complete(update, null, error);
                return lifecycle.closeIdle().then(Mono.empty());
            }
            if (!beginRefresh(update, config)) {
                complete(update, null, null);
                return Mono.empty();
            }
            // Async client cleanup can complete on a transport thread. Resolve credentials on our own worker.
            return lifecycle.withdrawAsync().then(refreshCatalog(config, () -> isCurrent(update)).subscribeOn(scheduler))
                    .doOnNext(version -> refreshSucceeded(update, config, version))
                    .onErrorResume(error -> lifecycle.withdrawAsync().then(Mono.defer(() -> {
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
        // Only a validated replacement withdraws the published generation before resolving credentials.
        lifecycle.withdraw();
        if (publishedRevision != update.sequence()) {
            published = false;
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
            // Spring applies shared admission limits through its data-sync service.
            if (ownsAdmission && !admission.config().equals(config.admission())) {
                admission.replace(AgentMcpResourceAdmission.create(config.admission()));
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
        published = !config.servers().isEmpty();
        publishedRevision = revision.get();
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
        final long sequence = revision.incrementAndGet();
        cancelNextRefresh();
        consecutiveFailures = 0;
        // Diagnostics belong to the newest event, even if an older update is fenced before reserve().
        lastFailure = "";
        boolean enabled = Boolean.TRUE.equals(plugin.getEnabled());
        if (!enabled) {
            withdrawConfiguredCatalog();
        }
        String source = enabled && Objects.nonNull(plugin.getConfig()) ? plugin.getConfig() : "{}";
        if (source.getBytes(StandardCharsets.UTF_8).length > MAX_CONFIGURATION_BYTES) {
            withdrawConfiguredCatalog();
            lastFailure = "ConfigurationByteLimit";
            enqueue(new ControlUpdate(sequence, null, null, lastFailure));
            return;
        }
        enqueue(new ControlUpdate(sequence, source, null, "", enabled));
    }

    private void withdrawConfiguredCatalog() {
        remoteConfigured = false;
        published = false;
        lifecycle.withdraw();
    }

    private void enqueue(final ControlUpdate update) {
        Sinks.EmitResult result = updates.tryEmitNext(update);
        if (result.isFailure() && !closed) {
            withdrawConfiguredCatalog();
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
                final long sequence = revision.incrementAndGet();
                cancelNextRefresh();
                consecutiveFailures = 0;
                lastFailure = "";
                completions.add(completion);
                if (Objects.nonNull(source) && source.getBytes(StandardCharsets.UTF_8).length > MAX_CONFIGURATION_BYTES) {
                    withdrawConfiguredCatalog();
                    lastFailure = "ConfigurationByteLimit";
                    enqueue(new ControlUpdate(sequence, null, completion, lastFailure));
                } else {
                    enqueue(new ControlUpdate(sequence, source, completion));
                }
            }
            return completion.asMono();
        });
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
            if (!stillCurrent.getAsBoolean()) {
                return Mono.empty();
            }
            List<RemoteCatalogLifecycle.Config> targets = new ArrayList<>();
            for (AgentGatewayAggregationConfig.Server server : config.servers()) {
                RemoteServerBinding.Config reference = new RemoteServerBinding.Config(server.name(), server.endpoint(), server.credentialRef(),
                        server.credentialVersion(), server.remoteRequestBytes(), server.remoteResponseBytes());
                RemoteServerBinding binding = RemoteServerBinding.resolve(reference, server.protocolProfile(), routes, credentials::resolve);
                targets.add(binding.lifecycleConfig(routes.route(server.endpoint()), verificationTlsContext));
            }
            return lifecycle.refresh(targets,
                    List.of(),
                    localNames,
                    stillCurrent,
                    config.refreshConcurrency(),
                    ignored -> recordPublication(config));
        });
    }

    @Override
    public Mono<ObjectNode> withSnapshot(final Function<Snapshot, Mono<ObjectNode>> operation) {
        return Mono.deferContextual(context -> {
            AgentRuntimeMetrics requestMetrics =
                    context.getOrDefault(AgentRuntimeMetrics.KEY, AgentRuntimeMetrics.NOOP);
            java.util.concurrent.atomic.AtomicBoolean acquired =
                    new java.util.concurrent.atomic.AtomicBoolean();

            return lifecycle.withSnapshot(directory -> {
                acquired.set(true);
                AgentRuntimeMetrics.safely(() -> requestMetrics.catalog(true));
                return operation.apply(new CatalogSnapshot(directory));
            }, this::isFresh).doOnError(CatalogUnavailableException.class, error -> {
                if (!acquired.get()) {
                    AgentRuntimeMetrics.safely(() -> requestMetrics.catalog(false));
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
        result.put("refreshAttempts", state.refresh().attempts());
        result.put("refreshFailures", state.refresh().failures());
        result.put("recoveries", state.refresh().recoveries());
        result.put("consecutiveFailures", state.refresh().consecutiveFailures());
        result.put("lastSuccessAgeMillis", state.refresh().lastSuccessAgeMillis());
        result.put("remoteConfigured", state.refresh().configured());
        result.put("available", state.refresh().available());
        result.put("failureActive", state.refresh().failureActive());
        AgentGatewayAdmissionConfig config = admission.config();
        result.put("admission", Map.of("globalInFlight", config.globalInFlight(), "globalQueued", config.globalQueued(),
                "localInFlight", config.localInFlight(), "localQueued", config.localQueued(),
                "remoteInFlight", config.remoteInFlight(), "remoteQueued", config.remoteQueued()));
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
                catalogMetrics.close();

                List<Sinks.One<Long>> waiting = List.copyOf(completions);
                completions.clear();
                waiting.forEach(completion ->
                        completion.tryEmitError(new CatalogUnavailableException()));
            }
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

    private record ControlUpdate(long sequence, String source, Sinks.One<Long> completion, String rejection, boolean enabled) {

        private ControlUpdate(final long sequence, final String source, final Sinks.One<Long> completion, final String rejection) {
            this(sequence, source, completion, rejection, true);
        }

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
            return readResource(uri, context, () -> { });
        }

        @Override
        public Mono<ObjectNode> readResource(final String uri, final AgentMcpExecutionContext context, final Runnable onAttempt) {
            return directory.resources().read(uri, context.getAllowedResources(), onAttempt)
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

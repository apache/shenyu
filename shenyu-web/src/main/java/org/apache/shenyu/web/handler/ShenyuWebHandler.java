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

package org.apache.shenyu.web.handler;

import io.micrometer.core.instrument.FunctionCounter;
import io.micrometer.core.instrument.MeterRegistry;
import io.micrometer.core.instrument.binder.MeterBinder;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.PluginHandlerEventEnum;
import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.apache.shenyu.common.metrics.PluginObservationEvent;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.observation.PluginObservationContext;
import org.apache.shenyu.plugin.api.utils.HttpRouteResponseHeaders;
import org.apache.shenyu.plugin.api.utils.HttpToolDispatchGuard;
import org.apache.shenyu.plugin.api.utils.TraceIdUtils;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.base.cache.PluginHandlerEvent;
import org.apache.shenyu.plugin.base.revision.NamespaceRevisionRegistry;
import org.apache.shenyu.plugin.base.utils.ResponseCachePolicy;
import org.apache.shenyu.plugin.base.utils.SharedHttpRequestDeadline;
import org.apache.shenyu.web.loader.ShenyuLoaderService;
import org.apache.shenyu.web.observation.PluginObservationManager;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.context.ApplicationListener;
import org.springframework.http.InvalidMediaTypeException;
import org.springframework.http.MediaType;
import org.springframework.lang.NonNull;
import org.springframework.web.server.ServerWebExchange;
import org.springframework.web.server.WebHandler;
import reactor.core.publisher.Mono;
import reactor.core.scheduler.Scheduler;
import reactor.core.scheduler.Schedulers;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.LongAdder;
import java.util.function.BiConsumer;

/**
 * This is web handler request starter.
 */
public final class ShenyuWebHandler implements WebHandler, MeterBinder, ApplicationListener<PluginHandlerEvent> {

    private static final Logger LOG = LoggerFactory.getLogger(ShenyuWebHandler.class);

    /**
     * Bounds how often a request re-reads the plugin snapshot when a class loader retires mid-acquisition.
     */
    private static final int LEASE_RETRY_ATTEMPTS = 8;

    /**
     * Legacy enabled plugin chain snapshot kept synchronized with {@link #pluginCatalog}.
     */
    private volatile List<ShenyuPlugin> plugins;

    private final ShenyuPluginCatalog pluginCatalog;

    private final ShenyuLoaderService shenyuLoaderService;

    private final boolean scheduled;

    private final ShenyuConfig.HttpRequestBudget httpRequestBudget;

    private final LongAdder budgetExpirations = new LongAdder();

    private final Set<String> cacheBypassWarnings = ConcurrentHashMap.newKeySet();

    private final PluginObservationManager observations;

    private Scheduler scheduler;

    private NamespaceRevisionRegistry revisions = new NamespaceRevisionRegistry();
    
    /**
     * Instantiates a new shenyu web handler.
     *
     * @param plugins the plugins
     * @param shenyuLoaderService shenyuLoaderService
     * @param shenyuConfig plugins config
     */
    public ShenyuWebHandler(final List<ShenyuPlugin> plugins, final ShenyuLoaderService shenyuLoaderService, final ShenyuConfig shenyuConfig) {
        this(plugins, shenyuLoaderService, shenyuConfig, PluginObservationManager.disabled());
    }

    /**
     * Create an optionally observed handler without changing plugin lifecycle hooks.
     *
     * @param plugins ordered implementations
     * @param shenyuLoaderService loader
     * @param shenyuConfig gateway configuration
     * @param observations optional bounded observation owner
     */
    public ShenyuWebHandler(final List<ShenyuPlugin> plugins, final ShenyuLoaderService shenyuLoaderService, final ShenyuConfig shenyuConfig,
                           final PluginObservationManager observations) {
        this.observations = Objects.isNull(observations) ? PluginObservationManager.disabled() : observations;
        this.pluginCatalog = new ShenyuPluginCatalog(plugins, this::warnCacheBypassOnce);
        this.plugins = this.pluginCatalog.getEnabledPlugins();
        this.observations.prepare(this.plugins);
        this.shenyuLoaderService = shenyuLoaderService;
        ShenyuConfig.Scheduler config = shenyuConfig.getScheduler();
        this.scheduled = config.getEnabled();
        this.httpRequestBudget = shenyuConfig.getHttpRequestBudget();
        if (scheduled) {
            if (Objects.equals(config.getType(), "fixed")) {
                this.scheduler = Schedulers.newParallel("shenyu-work-threads", config.getThreads());
            } else {
                this.scheduler = Schedulers.boundedElastic();
            }
        }
    }

    /**
     * Instantiates a new shenyu web handler backed by a shared plugin catalog.
     *
     * @param pluginCatalog       shared authoritative plugin catalog
     * @param shenyuLoaderService shenyuLoaderService
     * @param shenyuConfig        plugins config
     */
    public ShenyuWebHandler(final ShenyuPluginCatalog pluginCatalog, final ShenyuLoaderService shenyuLoaderService, final ShenyuConfig shenyuConfig) {
        this(pluginCatalog, shenyuLoaderService, shenyuConfig, PluginObservationManager.disabled());
    }

    /**
     * Instantiates an optionally observed handler backed by a shared plugin catalog.
     *
     * @param pluginCatalog shared authoritative plugin catalog
     * @param shenyuLoaderService shenyuLoaderService
     * @param shenyuConfig plugins config
     * @param observations optional bounded observation owner
     */
    public ShenyuWebHandler(final ShenyuPluginCatalog pluginCatalog, final ShenyuLoaderService shenyuLoaderService, final ShenyuConfig shenyuConfig,
                           final PluginObservationManager observations) {
        this.observations = Objects.isNull(observations) ? PluginObservationManager.disabled() : observations;
        this.pluginCatalog = Objects.requireNonNull(pluginCatalog, "pluginCatalog must not be null");
        this.plugins = this.pluginCatalog.getEnabledPlugins();
        this.observations.prepare(this.plugins);
        this.shenyuLoaderService = shenyuLoaderService;
        ShenyuConfig.Scheduler config = shenyuConfig.getScheduler();
        this.scheduled = config.getEnabled();
        this.httpRequestBudget = shenyuConfig.getHttpRequestBudget();
        if (scheduled) {
            if (Objects.equals(config.getType(), "fixed")) {
                this.scheduler = Schedulers.newParallel("shenyu-work-threads", config.getThreads());
            } else {
                this.scheduler = Schedulers.boundedElastic();
            }
        }
    }

    /**
     * Attach the revision store shared with the configuration subscriber.
     * @param revisions registry owned by this gateway application
     */
    public void setNamespaceRevisionRegistry(final NamespaceRevisionRegistry revisions) {
        this.revisions = Objects.requireNonNull(revisions);
    }

    /**
     * Start monotonic chain timing for a subscription, before any scheduler queueing.
     *
     * @param exchange context
     */
    public void before(final ServerWebExchange exchange) {
        exchange.getAttributes().put(Constants.CHAIN_START_TIME, System.nanoTime());
    }

    /**
     * Chain after operation.
     *
     * <p>It runs with the terminal signal of the request, not while the chain is assembled, so the
     * reported cost is the duration of the request and the trace id of the gateway span is already
     * populated. A long lived response, for example a streamed one, reports its timing once the
     * stream has ended. Each subscription starts its own timing; repeated cleanup of the same
     * subscription is ignored. The cost is reported in milliseconds.</p>
     *
     * @param exchange context
     */
    public void after(final ServerWebExchange exchange) {
        Map<String, Object> attributes = exchange.getAttributes();
        Object startTime = attributes.remove(Constants.CHAIN_START_TIME);
        if (Objects.isNull(startTime)) {
            return;
        }
        long cost = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - (long) startTime);
        LOG.debug("shenyu chain handle uri:{}, traceId:{}, cost:{}", exchange.getRequest().getPath(), TraceIdUtils.traceId(exchange), cost);
    }

    /**
     * Handle the web server exchange.
     *
     * <p>Timing includes scheduler queueing and asynchronous execution until completion, failure
     * or cancellation. Creating the publisher does not start timing. Each subscription creates
     * a fresh chain, so sequential subscriptions execute all plugins again.</p>
     *
     * @param exchange the current server exchange
     * @return {@code Mono<Void>} to indicate when request handling is complete
     */
    @Override
    public Mono<Void> handle(@NonNull final ServerWebExchange exchange) {
        return Mono.defer(() -> {
            if (!GatewayRuntimeMetrics.isTrackingEnabled()) {
                return executeChain(exchange);
            }
            GatewayRuntimeMetrics.incrementInFlightRequests();
            RequestMetricState state = new RequestMetricState();
            try {
                registerSseTracking(exchange, state);
                return executeChain(exchange).doFinally(signalType -> releaseRequestMetrics(exchange, state));
            } catch (Throwable throwable) {
                releaseRequestMetrics(exchange, state);
                throw throwable;
            }
        });
    }

    private Mono<Void> executeChain(final ServerWebExchange exchange) {
        before(exchange);
        if (ResponseCachePolicy.requiresOrigin(exchange.getRequest())) {
            exchange.getAttributes().put(ResponseCachePolicy.BYPASS_ATTRIBUTE, true);
        }
        ExecutableSnapshot executable = acquireExecutableSnapshot();
        Mono<Void> execute = revisions.execute(exchange,
                () -> new DefaultShenyuPluginChain(executable.plugins(), this::warnCacheBypassOnce, observations.start(), null).execute(exchange));
        if (scheduled) {
            execute = execute.subscribeOn(scheduler);
        }
        return limitAtAdmission(exchange, execute).doFinally(signalType -> {
            try {
                after(exchange);
            } finally {
                executable.lease().close();
            }
        });
    }

    /**
     * Reads the current plugin snapshot and leases its class loaders as one logical operation,
     * retrying with a fresh snapshot when a loader was retired between the two steps.
     *
     * @return a plugin snapshot pinned by its execution lease
     */
    private ExecutableSnapshot acquireExecutableSnapshot() {
        IllegalStateException lastRetired = null;
        for (int attempt = 0; attempt < LEASE_RETRY_ATTEMPTS; attempt++) {
            List<ShenyuPlugin> candidate = plugins;
            try {
                return new ExecutableSnapshot(candidate, pluginCatalog.acquireExecutionLease(candidate));
            } catch (IllegalStateException retiredLoader) {
                lastRetired = retiredLoader;
                LOG.debug("Retrying plugin execution lease for a retired class loader, attempt {}", attempt + 1);
            }
        }
        throw lastRetired;
    }

    private void registerSseTracking(final ServerWebExchange exchange, final RequestMetricState state) {
        exchange.getResponse().beforeCommit(() -> {
            MediaType contentType = resolveResponseContentType(exchange);
            if (isSseMediaType(contentType)) {
                state.markSseCommitted();
            }
            return Mono.empty();
        });
    }

    private MediaType resolveResponseContentType(final ServerWebExchange exchange) {
        try {
            return exchange.getResponse().getHeaders().getContentType();
        } catch (InvalidMediaTypeException ignored) {
            return null;
        }
    }

    private boolean isSseMediaType(final MediaType contentType) {
        return Objects.nonNull(contentType) && MediaType.TEXT_EVENT_STREAM.includes(contentType);
    }

    private void releaseRequestMetrics(final ServerWebExchange exchange, final RequestMetricState state) {
        state.release(exchange, this);
    }

    private Mono<Void> limitAtAdmission(final ServerWebExchange exchange, final Mono<Void> request) {
        if (Objects.isNull(httpRequestBudget) || httpRequestBudget.getTimeoutMillis() == 0
                || !httpRequestBudget.getPaths().contains(exchange.getRequest().getURI().getRawPath())) {
            return request;
        }
        SharedHttpRequestDeadline deadline = new SharedHttpRequestDeadline(exchange, httpRequestBudget.getTimeoutMillis());
        HttpRouteResponseHeaders headers = new HttpRouteResponseHeaders();
        exchange.getAttributes().put(HttpRouteResponseHeaders.ATTRIBUTE, headers);
        exchange.getAttributes().put(SharedHttpRequestDeadline.ATTRIBUTE, deadline);
        return deadline.limit(request).doOnError(SharedHttpRequestDeadline.Expired.class, error -> {
            budgetExpirations.increment();
            exchange.getAttributeOrDefault(HttpRouteResponseHeaders.ATTRIBUTE, headers).restore(exchange);
        }).doFinally(signal -> {
            if (exchange.getAttributes().remove(SharedHttpRequestDeadline.ATTRIBUTE, deadline)) {
                exchange.getAttributes().remove(HttpRouteResponseHeaders.ATTRIBUTE);
            }
        });
    }

    @Override
    public void bindTo(@NonNull final MeterRegistry registry) {
        FunctionCounter.builder("shenyu.shared.http.budget.exhausted", budgetExpirations, LongAdder::sum)
                .description("Requests that exhausted the shared HTTP time budget").register(registry);
    }

    /**
     * Gets plugins.
     *
     * @return the plugins
     */
    public List<ShenyuPlugin> getPlugins() {
        return plugins;
    }

    /**
     * Inspect bounded exporter/drop state without reading request data.
     * @return observation diagnostics
     */
    public PluginObservationManager.Stats observationStats() {
        return observations.stats();
    }

    /**
     * Gets an immutable snapshot of all installed plugins regardless of enablement.
     *
     * @return installed plugins
     */
    public List<ShenyuPlugin> getInstalledPlugins() {
        return pluginCatalog.getInstalledPlugins();
    }

    /**
     * Gets the shared authoritative plugin catalog backing this handler.
     *
     * @return the shared plugin catalog
     */
    public ShenyuPluginCatalog getPluginCatalog() {
        return pluginCatalog;
    }
    
    /**
     * Put ext plugins.
     *
     * @param extPlugins the ext plugins
     */
    public synchronized void putExtPlugins(final List<ShenyuPlugin> extPlugins) {
        replacePlugins(pluginCatalog.putExtPlugins(extPlugins));
    }

    /**
     * Remove only the plugin instances owned by a displaced extension loader.
     *
     * @param classLoader owner class loader
     */
    public synchronized void removeExtPluginsByClassLoader(final ClassLoader classLoader) {
        replacePlugins(pluginCatalog.removeExtPluginsByClassLoader(classLoader));
    }

    /**
     * Remove ext plugins.
     *
     * @param pluginNames plugin names
     */
    public synchronized void removeExtPlugins(final Set<String> pluginNames) {
        replacePlugins(pluginCatalog.removeExtPlugins(pluginNames));
    }

    /**
     * listen plugin handler event and handle plugin.
     *
     * @param event sort plugin event
     */
    @Override
    public void onApplicationEvent(final PluginHandlerEvent event) {
        PluginHandlerEventEnum stateEnums = event.getPluginStateEnums();
        PluginData pluginData = (PluginData) event.getSource();
        switch (stateEnums) {
            case ENABLED:
                onPluginEnabled(pluginData);
                break;
            case DELETE:
                onPluginRemoved(pluginData, true);
                break;
            case DISABLED:
                // disable or removed plugin.
                onPluginRemoved(pluginData, false);
                break;
            case SORTED:
                // copy a new one, or there will be concurrency problems
                replacePlugins(pluginCatalog.sortEnabledPlugins(Objects.isNull(pluginData) ? null : pluginData.getName()));
                break;
            default:
                throw new IllegalStateException("Unexpected value: " + event.getPluginStateEnums());
        }
    }

    private void warnCacheBypassOnce(final String key, final String message) {
        if (cacheBypassWarnings.add(key)) {
            LOG.warn("Response cache is bypassed: {}", message);
        }
    }

    /**
     * handle enabled plugins.
     *
     * @param pluginData plugin data
     */
    private synchronized void onPluginEnabled(final PluginData pluginData) {
        LOG.info("shenyu use plugin:[{}]", pluginData.getName());
        if (StringUtils.isNoneBlank(pluginData.getPluginJar())) {
            LOG.info("shenyu start load plugin [{}] from upload plugin jar", pluginData.getName());
            shenyuLoaderService.loadExtOrUploadPlugins(pluginData);
        }
        replacePlugins(pluginCatalog.enablePlugin(pluginData));
    }

    /**
     * handle removed or disabled plugin.
     *
     * @param pluginData plugin data
     * @param deleted    true when the plugin was deleted rather than disabled
     */
    private synchronized void onPluginRemoved(final PluginData pluginData, final boolean deleted) {
        replacePlugins(pluginCatalog.disableOrDeletePlugin(pluginData, deleted));
    }

    private void replacePlugins(final List<ShenyuPlugin> next) {
        this.plugins = next;
        observations.prepare(next);
    }

    private static class DefaultShenyuPluginChain implements ShenyuPluginChain {

        private int index;

        private final List<ShenyuPlugin> plugins;

        private final BiConsumer<String, String> bypassWarning;

        private final PluginObservationManager.Scope observation;

        private final HttpToolDispatchGuard guard;

        /**
         * Instantiates a new Default shenyu plugin chain.
         *
         * @param plugins the plugins
         * @param bypassWarning reports a cache bypass once per reason
         * @param observation bounded observation scope
         * @param guard validates the delegated route when present
         */
        DefaultShenyuPluginChain(final List<ShenyuPlugin> plugins, final BiConsumer<String, String> bypassWarning,
                                 final PluginObservationManager.Scope observation, final HttpToolDispatchGuard guard) {
            this.plugins = plugins;
            this.bypassWarning = bypassWarning;
            this.observation = observation;
            this.guard = guard;
        }

        @Override
        public ShenyuPluginChain fork() {
            return new DefaultShenyuPluginChain(plugins, bypassWarning, observation, guard);
        }

        @Override
        public ShenyuPluginChain fork(final HttpToolDispatchGuard toolGuard) {
            return new DefaultShenyuPluginChain(plugins, bypassWarning, observation, toolGuard);
        }

        /**
         * Delegate to the next {@code WebFilter} in the chain.
         *
         * @param exchange the current server exchange
         * @return {@code Mono<Void>} to indicate when request handling is complete
         */
        @Override
        public Mono<Void> execute(final ServerWebExchange exchange) {
            Mono<Void> next = Mono.defer(() -> {
                if (Objects.nonNull(guard)) {
                    guard.checkRoute(exchange);
                }
                if (this.index < plugins.size()) {
                    ShenyuPlugin plugin = plugins.get(this.index++);
                    if (Objects.nonNull(observation)) {
                        return observe(plugin, exchange);
                    }
                    boolean skip = plugin.skip(exchange);
                    if (skip) {
                        return this.execute(exchange);
                    }
                    applyCachePolicy(plugin, exchange);
                    try {
                        plugin.before(exchange);
                        return plugin.execute(exchange, this);
                    } finally {
                        plugin.after(exchange);
                    }
                }
                return Mono.empty();
            });
            return Objects.isNull(guard) ? next : next.contextWrite(context -> context.put(HttpToolDispatchGuard.class, guard));
        }

        private void applyCachePolicy(final ShenyuPlugin plugin, final ServerWebExchange exchange) {
            if (ResponseCachePolicy.isAuthenticationPlugin(plugin.named())
                    && (!(plugin instanceof AbstractShenyuPlugin) || ResponseCachePolicy.isCustomAuthenticationPlugin(plugin.named()))) {
                exchange.getAttributes().put(ResponseCachePolicy.BYPASS_ATTRIBUTE, true);
            }
            if (PluginEnum.CACHE.getName().equals(plugin.named())) {
                String lateSecurity = plugins.subList(index, plugins.size()).stream()
                        .map(ShenyuPlugin::named)
                        .filter(ResponseCachePolicy::isSecurityPlugin)
                        .findFirst()
                        .orElse(null);
                if (Objects.nonNull(lateSecurity)) {
                    // Metadata may change after this request captured its plugin order.
                    bypassWarning.accept("late:" + lateSecurity, "security plugin " + lateSecurity + " runs after cache");
                    exchange.getAttributes().put(ResponseCachePolicy.BYPASS_ATTRIBUTE, true);
                }
            }
        }

        private Mono<Void> observe(final ShenyuPlugin plugin, final ServerWebExchange exchange) {
            Object trace = exchange.getAttribute(Constants.SHENYU_AGENT_TRACE_ID);
            PluginObservationManager.Span span = observation.span(plugin, trace instanceof String ? (String) trace : "");
            final boolean skip;
            try {
                skip = plugin.skip(exchange);
            } catch (RuntimeException | AssertionError | LinkageError failure) {
                span.constructed(PluginObservationEvent.Kind.SKIP_ERROR);
                throw failure;
            }
            if (skip) {
                span.constructed(PluginObservationEvent.Kind.SKIPPED);
                return execute(exchange);
            }
            applyCachePolicy(plugin, exchange);
            Object previous = exchange.getAttributes().put(PluginObservationContext.KEY, span);
            ServerWebExchange previousExchange = PluginObservationContext.enter(exchange);
            try {
                final Mono<Void> result;
                try {
                    plugin.before(exchange);
                    result = plugin.execute(exchange, this);
                } finally {
                    plugin.after(exchange);
                }
                Mono<Void> observed = span.publisher(result);
                span.constructed(PluginObservationEvent.Kind.CONSTRUCTED);
                return observed;
            } catch (RuntimeException | AssertionError | LinkageError failure) {
                span.constructed(PluginObservationEvent.Kind.CONSTRUCTION_ERROR);
                throw failure;
            } finally {
                PluginObservationContext.exit(previousExchange);
                if (Objects.isNull(previous)) {
                    exchange.getAttributes().remove(PluginObservationContext.KEY);
                } else {
                    exchange.getAttributes().put(PluginObservationContext.KEY, previous);
                }
            }
        }
    }

    private static final class RequestMetricState {

        private boolean released;

        private boolean sseTracked;

        private synchronized void markSseCommitted() {
            if (!released && !sseTracked) {
                sseTracked = true;
                GatewayRuntimeMetrics.incrementSseStreams();
            }
        }

        private void release(final ServerWebExchange exchange, final ShenyuWebHandler handler) {
            boolean releaseInFlight = false;
            boolean releaseSse = false;
            synchronized (this) {
                if (!released) {
                    released = true;
                    releaseInFlight = true;
                    if (sseTracked) {
                        sseTracked = false;
                        releaseSse = true;
                    }
                }
            }
            if (releaseInFlight) {
                try {
                    handler.after(exchange);
                } finally {
                    GatewayRuntimeMetrics.decrementInFlightRequests();
                    if (releaseSse) {
                        GatewayRuntimeMetrics.decrementSseStreams();
                    }
                }
            } else if (releaseSse) {
                GatewayRuntimeMetrics.decrementSseStreams();
            }
        }
    }

    /**
     * A plugin snapshot paired with the execution lease pinning its extension class loaders.
     *
     * @param plugins enabled plugins in chain order
     * @param lease   execution lease to release when the request terminates
     */
    private record ExecutableSnapshot(List<ShenyuPlugin> plugins, PluginExecutionLease lease) {
    }

}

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
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.result.ShenyuResultWrap;
import org.apache.shenyu.plugin.api.utils.HttpRouteResponseHeaders;
import org.apache.shenyu.plugin.api.utils.HttpToolDispatchGuard;
import org.apache.shenyu.plugin.api.utils.TraceIdUtils;
import org.apache.shenyu.plugin.api.utils.WebFluxResultUtils;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.base.cache.PluginHandlerEvent;
import org.apache.shenyu.plugin.base.revision.NamespaceRevisionRegistry;
import org.apache.shenyu.plugin.base.utils.ResponseCachePolicy;
import org.apache.shenyu.plugin.base.utils.SharedHttpRequestDeadline;
import org.apache.shenyu.web.drain.DrainHandle;
import org.apache.shenyu.web.drain.GatewayDrainCoordinator;
import org.apache.shenyu.web.drain.GatewayDrainTimeoutException;
import org.apache.shenyu.web.loader.ShenyuLoaderService;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.context.ApplicationListener;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.InvalidMediaTypeException;
import org.springframework.http.MediaType;
import org.springframework.http.server.reactive.ServerHttpRequest;
import org.springframework.http.server.reactive.ServerHttpRequestDecorator;
import org.springframework.http.server.reactive.ServerHttpResponse;
import org.springframework.lang.NonNull;
import org.springframework.web.server.ServerWebExchange;
import org.springframework.web.server.WebHandler;
import reactor.core.publisher.Mono;
import reactor.core.scheduler.Scheduler;
import reactor.core.scheduler.Schedulers;
import reactor.netty.http.server.HttpServerRequest;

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

    private static final String CONNECTION_CLOSE = "close";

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

    private final GatewayDrainCoordinator drainCoordinator;

    private final LongAdder budgetExpirations = new LongAdder();

    private final Set<String> cacheBypassWarnings = ConcurrentHashMap.newKeySet();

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
        this(plugins, shenyuLoaderService, shenyuConfig, null);
    }

    /**
     * Instantiates a new shenyu web handler with optional runtime drain coordination.
     *
     * @param plugins the plugins
     * @param shenyuLoaderService shenyuLoaderService
     * @param shenyuConfig plugins config
     * @param drainCoordinator optional drain coordinator
     */
    public ShenyuWebHandler(final List<ShenyuPlugin> plugins, final ShenyuLoaderService shenyuLoaderService,
                            final ShenyuConfig shenyuConfig, final GatewayDrainCoordinator drainCoordinator) {
        this.pluginCatalog = new ShenyuPluginCatalog(plugins, this::warnCacheBypassOnce);
        this.plugins = this.pluginCatalog.getEnabledPlugins();
        this.shenyuLoaderService = shenyuLoaderService;
        ShenyuConfig.Scheduler config = shenyuConfig.getScheduler();
        this.scheduled = config.getEnabled();
        this.httpRequestBudget = shenyuConfig.getHttpRequestBudget();
        this.drainCoordinator = drainCoordinator;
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
        this.pluginCatalog = Objects.requireNonNull(pluginCatalog, "pluginCatalog must not be null");
        this.plugins = this.pluginCatalog.getEnabledPlugins();
        this.shenyuLoaderService = shenyuLoaderService;
        ShenyuConfig.Scheduler config = shenyuConfig.getScheduler();
        this.scheduled = config.getEnabled();
        this.httpRequestBudget = shenyuConfig.getHttpRequestBudget();
        this.drainCoordinator = null;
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
            if (Objects.isNull(drainCoordinator)) {
                return executeTracked(exchange);
            }
            DrainHandle handle = drainCoordinator.tryAdmit();
            if (Objects.isNull(handle)) {
                return rejectDraining(exchange);
            }
            HttpRouteResponseHeaders responseHeaders = HttpRouteResponseHeaders.forAdmission();
            exchange.getAttributes().put(HttpRouteResponseHeaders.ATTRIBUTE, responseHeaders);
            try {
                HttpHeaders gatewayHeaders = new HttpHeaders();
                gatewayHeaders.addAll(exchange.getResponse().getHeaders());
                return Mono.firstWithSignal(handle.expiry(), Mono.defer(() -> executeTracked(exchange)))
                        .onErrorResume(GatewayDrainTimeoutException.class, error -> {
                            handle.markExpired();
                            return terminateExpired(exchange, responseHeaders, gatewayHeaders, error);
                        })
                        .doFinally(signalType -> {
                            exchange.getAttributes().remove(HttpRouteResponseHeaders.ATTRIBUTE, responseHeaders);
                            handle.release();
                        });
            } catch (Throwable throwable) {
                exchange.getAttributes().remove(HttpRouteResponseHeaders.ATTRIBUTE, responseHeaders);
                handle.release();
                throw throwable;
            }
        });
    }

    private Mono<Void> executeTracked(final ServerWebExchange exchange) {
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
    }

    private Mono<Void> rejectDraining(final ServerWebExchange exchange) {
        exchange.getResponse().setStatusCode(HttpStatus.SERVICE_UNAVAILABLE);
        closeHttp1Connection(exchange);
        Object error = ShenyuResultWrap.error(exchange, ShenyuResultEnum.GATEWAY_DRAINING);
        return WebFluxResultUtils.result(exchange, error);
    }

    private Mono<Void> terminateExpired(final ServerWebExchange exchange,
                                        final HttpRouteResponseHeaders responseHeaders,
                                        final HttpHeaders gatewayHeaders,
                                        final GatewayDrainTimeoutException error) {
        ServerHttpResponse response = exchange.getResponse();
        if (response.isCommitted()) {
            return Mono.error(error);
        }
        try {
            // Stop late upstream callbacks from reapplying headers over the drain timeout response.
            responseHeaders.restore(exchange);
            if (response.isCommitted() || !response.setStatusCode(HttpStatus.GATEWAY_TIMEOUT)) {
                return Mono.error(error);
            }
            // Drop stale upstream response metadata so WebFluxResultUtils does not inherit upstream Content-Type while preserving custom ShenyuResult media types.
            exchange.getAttributes().remove(Constants.CLIENT_RESPONSE_ATTR);
            exchange.getAttributes().remove(Constants.ORIGINAL_RESPONSE_CONTENT_TYPE_ATTR);
            // Discard headers written after admission (including upstream native-copy headers) while keeping gateway headers such as CORS.
            response.getHeaders().clear();
            response.getHeaders().putAll(gatewayHeaders);
            response.getHeaders().remove(HttpHeaders.CONTENT_TYPE);
            closeHttp1Connection(exchange);
            Object result = ShenyuResultWrap.error(exchange, ShenyuResultEnum.GATEWAY_DRAIN_TIMEOUT);
            return WebFluxResultUtils.result(exchange, result);
        } catch (UnsupportedOperationException ex) {
            return Mono.error(error);
        }
    }

    private static void closeHttp1Connection(final ServerWebExchange exchange) {
        if (!isHttp2OrLater(exchange.getRequest())) {
            exchange.getResponse().getHeaders().set(HttpHeaders.CONNECTION, CONNECTION_CLOSE);
        }
    }

    private static boolean isHttp2OrLater(final ServerHttpRequest request) {
        try {
            return ServerHttpRequestDecorator.getNativeRequest(request) instanceof HttpServerRequest nativeRequest
                    && nativeRequest.version().majorVersion() >= 2;
        } catch (IllegalStateException | IllegalArgumentException | UnsupportedOperationException ex) {
            // Mock and non-Netty requests expose no HTTP protocol version.
            return false;
        }
    }

    private Mono<Void> executeChain(final ServerWebExchange exchange) {
        before(exchange);
        if (ResponseCachePolicy.requiresOrigin(exchange.getRequest())) {
            exchange.getAttributes().put(ResponseCachePolicy.BYPASS_ATTRIBUTE, true);
        }
        ExecutableSnapshot executable = acquireExecutableSnapshot();
        Mono<Void> execute = revisions.execute(exchange,
                () -> new DefaultShenyuPluginChain(executable.plugins(), this::warnCacheBypassOnce, null).execute(exchange));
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
        HttpRouteResponseHeaders existingHeaders = exchange.getAttribute(HttpRouteResponseHeaders.ATTRIBUTE);
        boolean ownsHeaders = !HttpRouteResponseHeaders.isAdmissionOwned(exchange);
        HttpRouteResponseHeaders headers = ownsHeaders ? new HttpRouteResponseHeaders() : existingHeaders;
        if (ownsHeaders) {
            exchange.getAttributes().put(HttpRouteResponseHeaders.ATTRIBUTE, headers);
        }
        exchange.getAttributes().put(SharedHttpRequestDeadline.ATTRIBUTE, deadline);
        return deadline.limit(request).doOnError(SharedHttpRequestDeadline.Expired.class, error -> {
            budgetExpirations.increment();
            headers.restore(exchange);
        }).doFinally(signal -> {
            if (exchange.getAttributes().remove(SharedHttpRequestDeadline.ATTRIBUTE, deadline) && ownsHeaders) {
                exchange.getAttributes().remove(HttpRouteResponseHeaders.ATTRIBUTE, headers);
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
        this.plugins = pluginCatalog.putExtPlugins(extPlugins);
    }

    /**
     * Remove only the plugin instances owned by a displaced extension loader.
     *
     * @param classLoader owner class loader
     */
    public synchronized void removeExtPluginsByClassLoader(final ClassLoader classLoader) {
        this.plugins = pluginCatalog.removeExtPluginsByClassLoader(classLoader);
    }

    /**
     * Remove ext plugins.
     *
     * @param pluginNames plugin names
     */
    public synchronized void removeExtPlugins(final Set<String> pluginNames) {
        this.plugins = pluginCatalog.removeExtPlugins(pluginNames);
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
                this.plugins = pluginCatalog.sortEnabledPlugins(Objects.isNull(pluginData) ? null : pluginData.getName());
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
        this.plugins = pluginCatalog.enablePlugin(pluginData);
    }

    /**
     * handle removed or disabled plugin.
     *
     * @param pluginData plugin data
     * @param deleted    true when the plugin was deleted rather than disabled
     */
    private synchronized void onPluginRemoved(final PluginData pluginData, final boolean deleted) {
        this.plugins = pluginCatalog.disableOrDeletePlugin(pluginData, deleted);
    }

    private static class DefaultShenyuPluginChain implements ShenyuPluginChain {

        private int index;

        private final List<ShenyuPlugin> plugins;

        private final BiConsumer<String, String> bypassWarning;

        private final HttpToolDispatchGuard guard;

        /**
         * Instantiates a new Default shenyu plugin chain.
         *
         * @param plugins the plugins
         * @param bypassWarning reports a cache bypass once per reason
         */
        DefaultShenyuPluginChain(final List<ShenyuPlugin> plugins, final BiConsumer<String, String> bypassWarning,
                                 final HttpToolDispatchGuard guard) {
            this.plugins = plugins;
            this.bypassWarning = bypassWarning;
            this.guard = guard;
        }

        @Override
        public ShenyuPluginChain fork() {
            return new DefaultShenyuPluginChain(plugins, bypassWarning, guard);
        }

        @Override
        public ShenyuPluginChain fork(final HttpToolDispatchGuard toolGuard) {
            return new DefaultShenyuPluginChain(plugins, bypassWarning, toolGuard);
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
                    boolean skip = plugin.skip(exchange);
                    if (skip) {
                        return this.execute(exchange);
                    }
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

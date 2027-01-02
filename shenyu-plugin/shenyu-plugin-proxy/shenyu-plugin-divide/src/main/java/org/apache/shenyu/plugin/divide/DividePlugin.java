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

package org.apache.shenyu.plugin.divide;

import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.canary.CanaryConfig;
import org.apache.shenyu.common.dto.convert.rule.sticky.DeterministicKeyConfig;
import org.apache.shenyu.common.dto.convert.rule.sticky.StickySessionConfig;
import org.apache.shenyu.common.dto.convert.rule.impl.DivideRuleHandle;
import org.apache.shenyu.common.enums.HttpRetryBackoffSpecEnum;
import org.apache.shenyu.common.enums.LoadBalanceEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.RetryEnum;
import org.apache.shenyu.common.enums.RpcTypeEnum;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.loadbalancer.spi.AdaptiveLoadBalancer;
import org.apache.shenyu.loadbalancer.spi.AdaptiveOutcome;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.utils.HttpToolDispatchGuard;
import org.apache.shenyu.plugin.api.context.CanaryContext;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.result.ShenyuResultWrap;
import org.apache.shenyu.plugin.api.utils.HttpRouteDeadline;
import org.apache.shenyu.plugin.api.utils.HttpRouteResponseHeaders;
import org.apache.shenyu.plugin.api.utils.RequestUrlUtils;
import org.apache.shenyu.plugin.api.utils.WebFluxResultUtils;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.base.utils.LoadbalancerUtils;
import org.apache.shenyu.plugin.base.utils.SharedHttpRequestDeadline;
import org.apache.shenyu.plugin.base.utils.UpstreamAttemptOwner;
import org.apache.shenyu.plugin.base.utils.UpstreamRoutingContext;
import org.apache.shenyu.plugin.divide.canary.CanaryDecision;
import org.apache.shenyu.plugin.divide.canary.CanaryDecisionService;
import org.apache.shenyu.plugin.divide.canary.DefaultCanaryDecisionService;
import org.apache.shenyu.plugin.divide.handler.DividePluginDataHandler;
import org.apache.shenyu.plugin.divide.handler.DivideStreamRetirement;
import org.apache.shenyu.loadbalancer.factory.LoadBalancerFactory;
import org.apache.shenyu.loadbalancer.entity.LoadBalanceData;
import org.apache.shenyu.plugin.divide.sticky.DeterministicKeyExtractor;
import org.apache.shenyu.plugin.divide.sticky.StickySessionAffinity;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.HttpStatusCode;
import reactor.core.publisher.SignalType;
import org.springframework.http.server.reactive.ServerHttpRequestDecorator;
import org.springframework.lang.NonNull;
import org.apache.shenyu.plugin.base.circuitbreaker.ShenyuLocalRejectException;
import org.springframework.web.server.ResponseStatusException;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;

import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.Optional;
import java.util.Map;
import java.util.Objects;
import java.util.function.Consumer;

/**
 * Divide Plugin.
 */
public class DividePlugin extends AbstractShenyuPlugin {

    /** Exchange attribute carrying a bounded developer routing decision reason. */
    public static final String PROFILE_REASON = DividePlugin.class.getName() + ".profileReason";

    private static final Logger LOG = LoggerFactory.getLogger(DividePlugin.class);

    private static final String P2C = "p2c";

    private static final String LEAST_ACTIVE = "leastActive";

    private static final String SHORTEST_RESPONSE = "shortestResponse";

    private static final String ADAPTIVE = "adaptive";

    private final DivideProfileRoutes profileRoutes;

    private final CanaryDecisionService canaryDecisionService;

    private final StickySessionAffinity stickySessionAffinity = new StickySessionAffinity();

    private final DeterministicKeyExtractor deterministicKeyExtractor = new DeterministicKeyExtractor();

    private final UpstreamCircuitBreaker circuitBreaker;

    private final DivideStreamRetirement streamRetirement;

    public DividePlugin() {
        this(new DefaultCanaryDecisionService());
    }

    public DividePlugin(final CanaryDecisionService canaryDecisionService) {
        this(canaryDecisionService, UpstreamCircuitBreaker.getInstance());
    }

    /**
     * Create the Divide plugin with its gateway-scoped upstream circuit breaker.
     *
     * @param canaryDecisionService request partition decision service
     * @param circuitBreaker the gateway's breaker
     */
    public DividePlugin(final CanaryDecisionService canaryDecisionService, final UpstreamCircuitBreaker circuitBreaker) {
        this(canaryDecisionService, DivideProfileRoutes.DEFAULT, circuitBreaker);
    }

    /**
     * Create the Divide plugin with its namespace policy and gateway-scoped breaker.
     *
     * @param canaryDecisionService request partition decision service
     * @param profileRoutes namespace profile policy
     * @param circuitBreaker the gateway's breaker
     */
    public DividePlugin(final CanaryDecisionService canaryDecisionService, final DivideProfileRoutes profileRoutes, final UpstreamCircuitBreaker circuitBreaker) {
        this(canaryDecisionService, profileRoutes, circuitBreaker, null);
    }

    /**
     * Create the Divide plugin with its namespace policy, gateway-scoped breaker, and optional stream retirement policy.
     *
     * @param canaryDecisionService request partition decision service
     * @param profileRoutes namespace profile policy
     * @param circuitBreaker the gateway's breaker
     * @param streamRetirement optional stream retirement coordinator
     */
    public DividePlugin(final CanaryDecisionService canaryDecisionService, final DivideProfileRoutes profileRoutes,
                        final UpstreamCircuitBreaker circuitBreaker, final DivideStreamRetirement streamRetirement) {
        this.canaryDecisionService = Objects.requireNonNull(canaryDecisionService);
        this.profileRoutes = Objects.requireNonNull(profileRoutes);
        this.circuitBreaker = Objects.requireNonNull(circuitBreaker);
        this.streamRetirement = streamRetirement;
    }

    @Override
    protected String getRawPath(final ServerWebExchange exchange) {
        return RequestUrlUtils.getRewrittenRawPath(exchange);
    }

    @Override
    protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selector, final RuleData rule) {
        if (Objects.isNull(streamRetirement)) {
            return executeMatched(exchange, chain, selector, rule);
        }
        return streamRetirement.track(exchange, selector, rule, () -> executeMatched(exchange, chain, selector, rule));
    }

    private Mono<Void> executeMatched(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selector, final RuleData rule) {
        return Mono.defer(() -> {
            DivideRuleHandle handle = buildRuleHandle(rule);
            // The matched rule can be removed before this deferred lookup.
            if (Objects.isNull(handle)) {
                return handleRuleIfNull(named(), exchange, chain);
            }
            if (Objects.isNull(handle.getRequestTimeout())) {
                exchange.getAttributes().remove(HttpRouteDeadline.REQUEST);
                if (!exchange.getAttributes().containsKey(SharedHttpRequestDeadline.ATTRIBUTE)) {
                    exchange.getAttributes().remove(HttpRouteResponseHeaders.ATTRIBUTE);
                }
                return executeRequest(exchange, chain, selector, rule, handle);
            }
            HttpRouteDeadline deadline = new HttpRouteDeadline(handle.getRequestTimeout());
            exchange.getAttributes().put(HttpRouteDeadline.REQUEST, deadline);
            if (!exchange.getAttributes().containsKey(SharedHttpRequestDeadline.ATTRIBUTE)) {
                exchange.getAttributes().remove(HttpRouteResponseHeaders.ATTRIBUTE);
            }
            HttpRouteResponseHeaders headers = (HttpRouteResponseHeaders) exchange.getAttributes()
                    .computeIfAbsent(HttpRouteResponseHeaders.ATTRIBUTE, key -> new HttpRouteResponseHeaders());
            return deadline.limit(Mono.defer(() -> executeRequest(exchange, chain, selector, rule, handle)))
                    .onErrorMap(java.util.concurrent.TimeoutException.class, HttpRouteDeadline::gatewayTimeout)
                    .doOnError(ResponseStatusException.class, error -> {
                        if (HttpStatus.GATEWAY_TIMEOUT.equals(error.getStatusCode())) {
                            headers.restore(exchange);
                        }
                    });
        });
    }

    private Mono<Void> executeRequest(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selector,
                                      final RuleData rule, final DivideRuleHandle ruleHandle) {
        // A re-entered exchange must not inherit a previous selector's partition or pool group.
        exchange.getAttributes().remove(PROFILE_REASON);
        exchange.getAttributes().remove(UpstreamRoutingContext.ATTRIBUTE);
        exchange.getAttributes().remove(UpstreamAttemptOwner.ATTRIBUTE);
        exchange.getAttributes().remove(Constants.SHENYU_CANARY_CONTEXT);
        exchange.getAttributes().remove(Constants.HTTP_POOL_GROUP);
        if (Objects.isNull(ruleHandle.getStreamIdleTimeout())) {
            exchange.getAttributes().remove(Constants.STREAM_IDLE_TIMEOUT);
        } else {
            exchange.getAttributes().put(Constants.STREAM_IDLE_TIMEOUT, ruleHandle.getStreamIdleTimeout());
        }
        ShenyuContext shenyuContext = exchange.getAttribute(Constants.CONTEXT);
        Objects.requireNonNull(shenyuContext);
        final ServerWebExchange effectiveExchange = limitChunkedRequestBody(exchange, ruleHandle);
        if (ruleHandle.getHeaderMaxSize() > 0) {
            long headerSize = calculateHeaderSize(effectiveExchange.getRequest().getHeaders());
            if (headerSize > ruleHandle.getHeaderMaxSize()) {
                LOG.error("request header is too large");
                Object error = ShenyuResultWrap.error(exchange, ShenyuResultEnum.REQUEST_HEADER_TOO_LARGE);
                return WebFluxResultUtils.result(exchange, error);
            }
        }
        if (ruleHandle.getRequestMaxSize() > 0) {
            if (effectiveExchange.getRequest().getHeaders().getContentLength() > ruleHandle.getRequestMaxSize()) {
                LOG.error("request entity is too large");
                Object error = ShenyuResultWrap.error(exchange, ShenyuResultEnum.REQUEST_ENTITY_TOO_LARGE);
                return WebFluxResultUtils.result(exchange, error);
            }
        }
        if (profileRoutes.participates(selector.getId())) {
            boolean canary = Objects.nonNull(ruleHandle.getCanary()) && ruleHandle.getCanary().isEnabled();
            return profileRoutes.select(effectiveExchange, selector, rule, canary, circuitBreaker).flatMap(candidates -> {
                if (candidates.getUpstreams().isEmpty()) {
                    exchange.getResponse().setStatusCode(HttpStatus.SERVICE_UNAVAILABLE);
                    return WebFluxResultUtils.result(exchange, ShenyuResultWrap.error(exchange, ShenyuResultEnum.CANNOT_FIND_HEALTHY_UPSTREAM_URL));
                }
                return candidates.recordProbeOutcome(Mono.defer(() -> forwardSelected(effectiveExchange, chain, selector, rule, ruleHandle, candidates)));
            });
        }
        return routeLegacy(effectiveExchange, chain, selector, rule, ruleHandle);
    }

    private Mono<Void> routeLegacy(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selector,
                                   final RuleData rule, final DivideRuleHandle ruleHandle) {
        boolean canaryRouting = Objects.nonNull(ruleHandle.getCanary())
                && CollectionUtils.isEmpty(exchange.getRequest().getHeaders().get(Constants.SPECIFY_DOMAIN));
        // Resolve the intent even for an empty pool so rejected requests can be attributed.
        List<Upstream> upstreamList = canaryRouting
                ? selectPartition(exchange, selector.getId(), rule.getId(), ruleHandle.getCanary())
                : UpstreamCacheManager.getInstance().findUpstreamListBySelectorId(selector.getId());
        if (CollectionUtils.isEmpty(upstreamList)) {
            if (canaryRouting) {
                exchange.getResponse().setStatusCode(HttpStatus.SERVICE_UNAVAILABLE);
                reportCanary(exchange);
            }
            LOG.error("divide upstream configuration error： {}", selector);
            Object error = ShenyuResultWrap.error(exchange, ShenyuResultEnum.CANNOT_FIND_HEALTHY_UPSTREAM_URL);
            return WebFluxResultUtils.result(exchange, error);
        }
        String requested = exchange.getRequest().getHeaders().getFirst(Constants.SPECIFY_DOMAIN);
        final CircuitBreakerCandidates candidates = CircuitBreakerCandidates.filter(selector.getId(), upstreamList, requested, circuitBreaker);
        final List<Upstream> breakeredUpstreamList = candidates.getUpstreams();
        if (CollectionUtils.isEmpty(breakeredUpstreamList)) {
            if (canaryRouting) {
                exchange.getResponse().setStatusCode(HttpStatus.SERVICE_UNAVAILABLE);
                rejectCanary(exchange);
            }
            LOG.warn("all upstreams of selector {} are blocked by the circuit breaker, fail fast", selector.getId());
            Object error = ShenyuResultWrap.error(exchange, ShenyuResultEnum.CANNOT_FIND_HEALTHY_UPSTREAM_URL);
            return WebFluxResultUtils.result(exchange, error);
        }
        return candidates.recordProbeOutcome(Mono.defer(() -> forwardSelected(exchange, chain, selector, rule, ruleHandle, candidates)));
    }

    private List<Upstream> selectPartition(final ServerWebExchange exchange, final String selectorId, final String ruleId,
                                           final CanaryConfig config) {
        long start = System.nanoTime();
        CanaryDecision decision = canaryDecisionService.decide(exchange, ruleId, config);
        long decisionDuration = System.nanoTime() - start;
        CanaryDecision actual = decision;
        Map<String, String> labels = decision == CanaryDecision.CANARY ? config.getCanaryLabels() : config.getStableLabels();
        List<Upstream> candidates = UpstreamCacheManager.getInstance().findUpstreamListByLabels(selectorId, labels);
        if (candidates.isEmpty() && decision == CanaryDecision.CANARY && "STABLE".equals(config.getFallbackPolicy())) {
            actual = CanaryDecision.STABLE;
            labels = config.getStableLabels();
            candidates = UpstreamCacheManager.getInstance().findUpstreamListByLabels(selectorId, labels);
        }
        String rejectReason = candidates.isEmpty()
                ? (actual == CanaryDecision.CANARY ? CanaryContext.CANARY_POOL_EMPTY : CanaryContext.STABLE_POOL_EMPTY) : null;
        exchange.getAttributes().put(Constants.SHENYU_CANARY_CONTEXT, new CanaryContext(selectorId, ruleId, decision.getName(), null,
                actual != decision && !candidates.isEmpty() ? CanaryContext.CANARY_POOL_EMPTY : null, rejectReason, decisionDuration));
        // Retry the resolved partition, including an initial fallback, without repeating the decision.
        exchange.getAttributes().put(UpstreamRoutingContext.ATTRIBUTE, DividePluginDataHandler.routingContext(selectorId, labels));
        // Resolve the pool before circuit-breaker probes and load balancing; neither may escape it.
        return candidates;
    }

    private Mono<Void> forwardSelected(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selector,
                                        final RuleData rule, final DivideRuleHandle ruleHandle, final CircuitBreakerCandidates candidates) {
        List<Upstream> breakeredUpstreamList = candidates.getUpstreams();
        exchange.getAttributes().put(UpstreamCircuitBreaker.ATTRIBUTE, circuitBreaker);
        exchange.getAttributes().put(UpstreamCircuitBreaker.HALF_OPEN_PROBE, candidates.isProbe());
        List<String> specifyDomains = exchange.getRequest().getHeaders().get(Constants.SPECIFY_DOMAIN);
        Upstream upstream;
        boolean p2cReserved = false;
        if (candidates.isProbe()) {
            upstream = breakeredUpstreamList.get(0);
            p2cReserved = reserveProbe(ruleHandle, upstream);
        } else if (CollectionUtils.isNotEmpty(specifyDomains)) {
            // an explicit specify-domain request is an operations override and never affinity-bound
            String requested = specifyDomains.get(0);
            Upstream requestedUpstream = breakeredUpstreamList.stream()
                    .filter(u -> u.getUrl().equals(requested))
                    .findFirst()
                    .orElse(null);
            if (Objects.nonNull(requestedUpstream)) {
                // the copy is not the cache object and P2C is not reserved for it
                upstream = Upstream.builder()
                        .url(requestedUpstream.getUrl())
                        .protocol(requestedUpstream.getProtocol())
                        .weight(requestedUpstream.getWeight())
                        .warmup(requestedUpstream.getWarmup())
                        .status(requestedUpstream.isStatus())
                        .instanceId(requestedUpstream.getInstanceId())
                        .build();
            } else {
                upstream = LoadbalancerUtils.getForExchange(breakeredUpstreamList, ruleHandle.getLoadBalance(), exchange);
                p2cReserved = P2C.equals(ruleHandle.getLoadBalance());
            }
        } else if (stickySessionAffinity.isActive(ruleHandle.getSticky())) {
            upstream = resolveWithAffinity(exchange, rule, ruleHandle, breakeredUpstreamList);
            p2cReserved = P2C.equals(ruleHandle.getLoadBalance());
            if (Objects.isNull(upstream)) {
                return WebFluxResultUtils.result(exchange,
                        ShenyuResultWrap.error(exchange, ShenyuResultEnum.CANNOT_FIND_HEALTHY_UPSTREAM_URL));
            }
        } else {
            upstream = LoadbalancerUtils.getForExchange(breakeredUpstreamList, ruleHandle.getLoadBalance(), exchange);
            p2cReserved = P2C.equals(ruleHandle.getLoadBalance());
        }
        if (Objects.isNull(upstream)) {
            rejectCanary(exchange);
            LOG.error("divide has no upstream");
            Object error = ShenyuResultWrap.error(exchange, ShenyuResultEnum.CANNOT_FIND_HEALTHY_UPSTREAM_URL);
            return WebFluxResultUtils.result(exchange, error);
        }
        final UpstreamAttemptOwner attemptOwner = installAttemptOwner(exchange, ruleHandle, upstream, p2cReserved);
        // a sticky binding is committed for the target chosen here, before the response headers
        // are committed: a downstream retry to another target never rewrites the binding (#8037)
        if (stickySessionAffinity.isActive(ruleHandle.getSticky())
                && CollectionUtils.isEmpty(specifyDomains) && !candidates.isProbe()) {
            stickySessionAffinity.writeCookie(exchange, rule.getId(), upstream, ruleHandle.getSticky());
        }
        // set domain
        String domain = upstream.buildDomain();
        exchange.getAttributes().put(Constants.HTTP_DOMAIN, domain);
        // set the http timeout
        exchange.getAttributes().put(Constants.HTTP_TIME_OUT, ruleHandle.getTimeout());
        exchange.getAttributes().put(Constants.HTTP_RETRY, ruleHandle.getRetry());
        exchange.getAttributes().put(Constants.PRESERVE_RAW_QUERY, ruleHandle.isPreserveRawQuery());
        // set retry strategy stuff
        exchange.getAttributes().put(Constants.HTTP_RETRY_BACK_OFF_SPEC, StringUtils.defaultIfEmpty(ruleHandle.getRetryBackOffSpec(), HttpRetryBackoffSpecEnum.getDefault()));
        exchange.getAttributes().put(Constants.RETRY_STRATEGY, StringUtils.defaultIfEmpty(ruleHandle.getRetryStrategy(), RetryEnum.CURRENT.getName()));
        exchange.getAttributes().put(Constants.LOAD_BALANCE, StringUtils.defaultIfEmpty(ruleHandle.getLoadBalance(), LoadBalanceEnum.RANDOM.getName()));
        exchange.getAttributes().put(Constants.DIVIDE_SELECTOR_ID, selector.getId());
        if (StringUtils.isNotEmpty(ruleHandle.getPoolGroup())) {
            exchange.getAttributes().put(Constants.HTTP_POOL_GROUP, ruleHandle.getPoolGroup());
        }
        CanaryContext observation = exchange.getAttribute(Constants.SHENYU_CANARY_CONTEXT);
        if (Objects.nonNull(observation)) {
            observation.setActualPartition(Objects.nonNull(observation.getFallbackReason()) ? CanaryDecision.STABLE.getName() : observation.getIntendedPartition());
            reportCanary(exchange);
        }
        return forwardWithCircuitBreaker(exchange, chain, ruleHandle, candidates.getBreakerKey(upstream), upstream,
                attemptOwner, candidates.isProbe());
    }

    /**
     * A half-open probe skips the load balancer, so reserve here for the algorithms that
     * otherwise count the selection.
     *
     * @param ruleHandle the divide rule handle
     * @param upstream the probe target
     * @return true when the probe reserved a P2C attempt
     */
    private boolean reserveProbe(final DivideRuleHandle ruleHandle, final Upstream upstream) {
        if (P2C.equals(ruleHandle.getLoadBalance())) {
            upstream.getInflight().incrementAndGet();
            upstream.setLastPicked(System.currentTimeMillis());
            return true;
        }
        if (SHORTEST_RESPONSE.equals(ruleHandle.getLoadBalance())) {
            upstream.getInflight().incrementAndGet();
        } else if (ADAPTIVE.equals(ruleHandle.getLoadBalance())) {
            upstream.getInflight().incrementAndGet();
            upstream.setLastPicked(System.currentTimeMillis());
        }
        return false;
    }

    private void rejectCanary(final ServerWebExchange exchange) {
        CanaryContext context = exchange.getAttribute(Constants.SHENYU_CANARY_CONTEXT);
        if (Objects.nonNull(context)) {
            context.setActualPartition(null);
            context.setFallbackReason(null);
            context.setRejectReason(CanaryContext.NO_UPSTREAM_SELECTED);
            reportCanary(exchange);
        }
    }

    private void reportCanary(final ServerWebExchange exchange) {
        CanaryContext context = exchange.getAttribute(Constants.SHENYU_CANARY_CONTEXT);
        if (Objects.isNull(context)) {
            return;
        }
        LOG.debug("canary routing selector={} rule={} intended={} actual={} fallback={} reject={}", context.getSelectorId(), context.getRuleId(),
                context.getIntendedPartition(), context.getActualPartition(), context.getFallbackReason(), context.getRejectReason());
        Consumer<CanaryContext> callback = exchange.getAttribute(Constants.METRICS_CANARY);
        if (Objects.nonNull(callback)) {
            try {
                callback.accept(context);
            } catch (RuntimeException ex) {
                LOG.debug("Unable to report Canary routing observation", ex);
            }
        }
    }

    @Override
    public String named() {
        return PluginEnum.DIVIDE.getName();
    }

    @Override
    public boolean skip(final ServerWebExchange exchange) {
        return skipExcept(exchange, RpcTypeEnum.HTTP);
    }

    @Override
    public int getOrder() {
        return PluginEnum.DIVIDE.getCode();
    }

    @Override
    protected Mono<Void> handleSelectorIfNull(final String pluginName, final ServerWebExchange exchange, final ShenyuPluginChain chain) {
        return WebFluxResultUtils.noSelectorResult(pluginName, exchange);
    }

    @Override
    protected Mono<Void> handleRuleIfNull(final String pluginName, final ServerWebExchange exchange, final ShenyuPluginChain chain) {
        return WebFluxResultUtils.noRuleResult(pluginName, exchange);
    }

    /**
     * Forward the request through the plugin chain and record its outcome into
     * the built-in circuit breaker, keeping the load-balance specific triggers.
     *
     * @param exchange the current server exchange
     * @param chain the plugin chain
     * @param ruleHandle the divide rule handle
     * @param breakerKey the key already computed when filtering candidates
     * @param upstream the chosen upstream
     * @param probe whether the caller already attached exclusive probe accounting
     * @return {@code Mono<Void>} to indicate when request processing is complete
     */
    private UpstreamAttemptOwner installAttemptOwner(final ServerWebExchange exchange, final DivideRuleHandle ruleHandle,
                                                     final Upstream upstream, final boolean p2cReserved) {
        final boolean leastActive = LEAST_ACTIVE.equals(ruleHandle.getLoadBalance());
        if (leastActive) {
            // Least active compares outstanding requests, so the choice is reserved here; the
            // terminal release runs when the response body is done, or a failed failover
            // attempt releases itself earlier (#8158).
            upstream.getInflight().incrementAndGet();
        }
        final UpstreamAttemptOwner attemptOwner;
        if (leastActive) {
            attemptOwner = new UpstreamAttemptOwner(serving -> serving.getInflight().decrementAndGet());
        } else if (P2C.equals(ruleHandle.getLoadBalance()) && p2cReserved) {
            attemptOwner = new UpstreamAttemptOwner(this::responseTrigger);
        } else if (SHORTEST_RESPONSE.equals(ruleHandle.getLoadBalance())) {
            // Selection, a half-open probe, or a binding hit already reserved this attempt.
            // Failover moves the owner; the terminal release runs once when the body is done (#7973, #8158).
            attemptOwner = new UpstreamAttemptOwner(this::releaseShortestResponseInflight);
        } else {
            attemptOwner = null;
        }
        if (Objects.nonNull(attemptOwner)) {
            attemptOwner.move(upstream);
            exchange.getAttributes().put(UpstreamAttemptOwner.ATTRIBUTE, attemptOwner);
        }
        return attemptOwner;
    }

    private Mono<Void> forwardWithCircuitBreaker(final ServerWebExchange exchange, final ShenyuPluginChain chain,
                                                 final DivideRuleHandle ruleHandle, final String breakerKey, final Upstream upstream,
                                                 final UpstreamAttemptOwner attemptOwner, final boolean probe) {
        Mono<Void> response = Mono.deferContextual(context -> {
            if (context.hasKey(HttpToolDispatchGuard.class)) {
                context.get(HttpToolDispatchGuard.class).bind(upstream.buildDomain());
            }
            return chain.execute(exchange);
        });
        if (SHORTEST_RESPONSE.equals(ruleHandle.getLoadBalance())) {
            long beginTime = System.currentTimeMillis();
            response = response.doOnSuccess(e -> successResponseTrigger(upstream, beginTime));
        } else if (ADAPTIVE.equals(ruleHandle.getLoadBalance())) {
            // the attempt's own start time feeds the adaptive scoring, so overlapping
            // attempts never share a timestamp the way the p2c lag attribution does
            long beginTime = System.currentTimeMillis();
            response = response.doFinally(signalType -> adaptiveFeedback(upstream, exchange, beginTime, signalType));
        }
        if (Objects.nonNull(attemptOwner)) {
            // the owner names whichever attempt is serving; failover moves it, and this terminal
            // release runs when the response body is done, errors or is cancelled (#8158)
            response = response.doFinally(signalType -> attemptOwner.releaseCurrent());
        }
        if (probe) {
            return response;
        }
        // when retries are possible, every attempt records its own outcome: the initial
        // attempt through the initial breaker key published for the HTTP client, each
        // failover target through the retry strategy. Attributing the whole downstream
        // chain (retries and body write-back included) to the initial upstream would let
        // a successful failover credit the failed upstream and never open its breaker
        // (#8156). Without retries the chain has a single attempt, so the terminal
        // recording stays here, keeping the local-rejection classification.
        final int retryTimes = (int) Optional.ofNullable(exchange.getAttribute(Constants.HTTP_RETRY)).orElse(0);
        if (retryTimes > 0) {
            exchange.getAttributes().remove(UpstreamCircuitBreaker.CLIENT_ACCOUNTING);
            exchange.getAttributes().put(UpstreamCircuitBreaker.INITIAL_BREAKER_KEY, breakerKey);
            // the HTTP client marks CLIENT_ACCOUNTING and records each attempt's outcome itself;
            // when no client handles the chain (or it never starts), keep the ordinary
            // whole-chain recording as a fallback so the configured breaker still counts
            return circuitBreaker.trackOutcomeIf(response, breakerKey,
                    () -> !Boolean.TRUE.equals(exchange.getAttributes().get(UpstreamCircuitBreaker.CLIENT_ACCOUNTING)),
                    () -> exchange.getAttribute(UpstreamCircuitBreaker.INITIAL_FAILOVER_LOCAL_REJECTION));
        }
        return circuitBreaker.trackOutcome(response, breakerKey,
                () -> exchange.getAttribute(UpstreamCircuitBreaker.INITIAL_FAILOVER_LOCAL_REJECTION));
    }

    /**
     * Pair the adaptive selection's in-flight reservation with the attempt outcome and
     * feed the classified result into the adaptive scoring: a downstream cancellation
     * says nothing about the upstream, a 4xx is neutral, a 5xx or a transport failure
     * penalizes through the synthetic failure latency floor.
     *
     * @param upstream the upstream that served the attempt
     * @param exchange the current server exchange
     * @param beginTime the attempt's own start time
     * @param signalType the completion signal
     */
    private void adaptiveFeedback(final Upstream upstream, final ServerWebExchange exchange,
                                  final long beginTime, final SignalType signalType) {
        upstream.getInflight().decrementAndGet();
        if (SignalType.CANCEL.equals(signalType)) {
            return;
        }
        AdaptiveOutcome outcome;
        if (SignalType.ON_ERROR.equals(signalType)) {
            outcome = AdaptiveOutcome.TRANSPORT_ERROR;
        } else {
            HttpStatusCode status = exchange.getResponse().getStatusCode();
            if (Objects.isNull(status)) {
                outcome = AdaptiveOutcome.SUCCESS;
            } else if (status.is5xxServerError()) {
                outcome = AdaptiveOutcome.SERVER_ERROR;
            } else if (status.is4xxClientError()) {
                outcome = AdaptiveOutcome.CLIENT_ERROR;
            } else {
                outcome = AdaptiveOutcome.SUCCESS;
            }
        }
        AdaptiveLoadBalancer.feedback(upstream, System.currentTimeMillis() - beginTime, outcome);
    }

    /**
     * Honors the request's sticky binding when it points at an admitted candidate,
     * otherwise selects with the base algorithm or, under the STRICT policy,
     * rejects the request instead of silently moving the session (#8037).
     *
     * @param exchange the current server exchange
     * @param rule the matched rule, the binding scope
     * @param ruleHandle the divide rule handle
     * @param breakeredUpstreamList the candidates after canary and breaker admission
     * @return the selected upstream, or null when the request must be rejected
     */
    private Upstream resolveWithAffinity(final ServerWebExchange exchange, final RuleData rule,
                                         final DivideRuleHandle ruleHandle, final List<Upstream> breakeredUpstreamList) {
        final StickySessionConfig sticky = ruleHandle.getSticky();
        final StickySessionAffinity.Resolution resolution =
                stickySessionAffinity.resolve(exchange, rule.getId(), sticky, breakeredUpstreamList);
        final Upstream bound = resolution.getBound();
        if (Objects.nonNull(bound)) {
            if (P2C.equals(ruleHandle.getLoadBalance()) || ADAPTIVE.equals(ruleHandle.getLoadBalance())) {
                // a binding hit skips the pairing selection, which normally reserves the
                // attempt: the same accounting must apply or the count drifts down
                bound.getInflight().incrementAndGet();
                bound.setLastPicked(System.currentTimeMillis());
            } else if (SHORTEST_RESPONSE.equals(ruleHandle.getLoadBalance())) {
                // A binding hit skips selection, which is where shortestResponse reserves inflight.
                bound.getInflight().incrementAndGet();
            }
            return bound;
        }
        if (resolution.isBindingPresent() && stickySessionAffinity.isStrict(sticky)) {
            // only a presented binding whose target is not eligible rejects the request;
            // a request without a binding is a new session and must be allocated (#8037)
            LOG.warn("sticky session binding is not eligible and the policy is STRICT, rejecting the request");
            exchange.getResponse().setStatusCode(HttpStatus.SERVICE_UNAVAILABLE);
            return null;
        }
        // a configured deterministic key maps a binding-less request onto the admitted
        // candidates by the consistent hash ring; it is key hashing, not a binding —
        // no separate cookie is written for it and a missing key falls back to the
        // algorithm (#8037). The key is a sub-mode of the sticky configuration: it is
        // evaluated inside the affinity path, so sticky itself must be active (enabled
        // with usable binding secrets), which keeps one configuration surface.
        final Upstream keyed = resolveWithDeterministicKey(exchange, sticky, ruleHandle, breakeredUpstreamList);
        if (Objects.nonNull(keyed)) {
            return keyed;
        }
        return LoadbalancerUtils.getForExchange(breakeredUpstreamList, ruleHandle.getLoadBalance(), exchange);
    }

    private Upstream resolveWithDeterministicKey(final ServerWebExchange exchange, final StickySessionConfig sticky,
                                                 final DivideRuleHandle ruleHandle, final List<Upstream> breakeredUpstreamList) {
        final DeterministicKeyConfig keyConfig = Objects.nonNull(sticky) ? sticky.getKey() : null;
        if (Objects.isNull(keyConfig) || !keyConfig.isConfigured()) {
            return null;
        }
        final String key = deterministicKeyExtractor.extract(exchange, keyConfig);
        if (Objects.isNull(key)) {
            return null;
        }
        final LoadBalanceData data = new LoadBalanceData();
        data.setHashKey(key);
        final Upstream upstream = LoadBalancerFactory.selector(breakeredUpstreamList, LoadBalanceEnum.HASH.getName(), data);
        if (Objects.nonNull(upstream) && (P2C.equals(ruleHandle.getLoadBalance()) || ADAPTIVE.equals(ruleHandle.getLoadBalance()))) {
            // the hash pick skips the pairing selection, which normally reserves the
            // attempt: the same accounting must apply or the count drifts down
            upstream.getInflight().incrementAndGet();
            upstream.setLastPicked(System.currentTimeMillis());
        } else if (Objects.nonNull(upstream) && SHORTEST_RESPONSE.equals(ruleHandle.getLoadBalance())) {
            // The hash pick skips shortestResponse selection, which is where inflight is reserved.
            upstream.getInflight().incrementAndGet();
        }
        return upstream;
    }

    private DivideRuleHandle buildRuleHandle(final RuleData rule) {
        return DividePluginDataHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(rule));
    }

    private void responseTrigger(final Upstream upstream) {
        long now = System.currentTimeMillis();
        upstream.getInflight().decrementAndGet();
        long stamp = upstream.getResponseStamp();
        upstream.setResponseStamp(now);
        long td = now - stamp;
        if (td < 0) {
            td = 0;
        }
        double w = Math.exp((double) -td / (double) 600);

        long lag = now - upstream.getLastPicked();
        if (lag < 0) {
            lag = 0;
        }
        long oldLag = upstream.getLag();
        if (oldLag == 0) {
            w = 0;
        }
        lag = (int) ((double) oldLag * w + (double) lag * (1.0 - w));
        upstream.setLag(lag);
    }

    private void successResponseTrigger(final Upstream upstream, final long beginTime) {
        upstream.getSucceededElapsed().addAndGet(System.currentTimeMillis() - beginTime);
        upstream.getSucceeded().incrementAndGet();
    }

    private void releaseShortestResponseInflight(final Upstream upstream) {
        upstream.getInflight().updateAndGet(current -> current > 0 ? current - 1 : 0);
    }

    /**
     * A positive requestMaxSize must also cover chunked / unknown-length bodies: the
     * Content-Length header is absent (-1) there, so the limit is enforced on the actual
     * bytes while the request body streams through.
     */
    private ServerWebExchange limitChunkedRequestBody(final ServerWebExchange exchange, final DivideRuleHandle ruleHandle) {
        if (ruleHandle.getRequestMaxSize() <= 0 || exchange.getRequest().getHeaders().getContentLength() >= 0) {
            return exchange;
        }
        final long maxSize = ruleHandle.getRequestMaxSize();
        return exchange.mutate().request(new ServerHttpRequestDecorator(exchange.getRequest()) {
            private long forwarded;

            @Override
            @NonNull
            public Flux<DataBuffer> getBody() {
                return Flux.defer(() -> {
                    forwarded = 0;
                    // The overflowing chunk is owned by this operator and is released before the
                    // error is propagated. doOnDiscard covers chunks that an upstream publisher
                    // has already queued when the body is cancelled or fails before forwarding.
                    return super.getBody()
                            .doOnDiscard(DataBuffer.class, DataBufferUtils::release)
                            .doOnNext(buffer -> {
                                forwarded += buffer.readableByteCount();
                                if (forwarded > maxSize) {
                                    DataBufferUtils.release(buffer);
                                    LOG.error("request entity is too large");
                                    throw new ShenyuLocalRejectException(HttpStatus.PAYLOAD_TOO_LARGE, "request entity is too large");
                                }
                            });
                });
            }
        }).build();
    }

    /**
     * Calculate request header size in bytes.
     * Header size includes field names, field values, and line delimiters (": " and CRLF) per header line,
     * plus the terminating CRLF of the HTTP header section. If headers is null or empty, 0L is returned.
     * Note: This measures the header field section; request line and HTTP/2 pseudo-headers are not included.
     *
     * @param headers the http headers
     * @return total header size in bytes
     */
    long calculateHeaderSize(final HttpHeaders headers) {
        if (Objects.isNull(headers) || headers.isEmpty()) {
            return 0L;
        }
        long headerSize = 0L;
        for (Map.Entry<String, List<String>> entry : headers.entrySet()) {
            // Uses UTF-8 byte counting conservatively across HTTP/1.1 and HTTP/2 without protocol branching.
            int nameSize = entry.getKey().getBytes(StandardCharsets.UTF_8).length;
            List<String> values = entry.getValue();
            if (CollectionUtils.isEmpty(values)) {
                headerSize += nameSize + 4L;
            } else {
                for (String value : values) {
                    int valueSize = Objects.isNull(value) ? 0 : value.getBytes(StandardCharsets.UTF_8).length;
                    headerSize += nameSize + valueSize + 4L;
                }
            }
        }
        return headerSize + 2L;
    }
}

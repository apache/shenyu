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

package org.apache.shenyu.plugin.httpclient;

import java.net.SocketTimeoutException;
import java.net.URI;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Supplier;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.lang3.exception.ExceptionUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.enums.HeaderUniqueStrategyEnum;
import org.apache.shenyu.common.enums.HttpRetryBackoffSpecEnum;
import org.apache.shenyu.common.enums.RetryEnum;
import org.apache.shenyu.common.enums.UniqueHeaderEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.exception.StreamIdleTimeoutException;
import org.apache.shenyu.common.utils.LogUtils;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.base.circuitbreaker.ShenyuLocalRejectException;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.result.ShenyuResultWrap;
import org.apache.shenyu.plugin.api.tracing.TraceContextCarrier;
import org.apache.shenyu.plugin.api.tracing.TraceContextPropagator;
import org.apache.shenyu.plugin.api.utils.HttpRouteDeadline;
import org.apache.shenyu.plugin.api.utils.HttpRouteResponseHeaders;
import org.apache.shenyu.plugin.api.utils.HttpToolDispatchGuard;
import org.apache.shenyu.plugin.api.utils.WebFluxResultUtils;
import org.apache.shenyu.plugin.base.circuitbreaker.LocalPoolRejectionException;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.apache.shenyu.plugin.base.utils.SharedHttpRequestDeadline;
import org.apache.shenyu.plugin.base.utils.UpstreamRoutingContext;
import org.apache.shenyu.spi.ExtensionLoader;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferLimitException;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.apache.shenyu.plugin.base.utils.UpstreamAttemptObservation;
import org.apache.shenyu.plugin.base.utils.UpstreamAttemptObserver;
import org.apache.shenyu.plugin.base.utils.UpstreamAttemptObserverHolder;
import org.apache.shenyu.plugin.base.utils.UpstreamAttemptRecorder;
import org.springframework.http.HttpStatus;
import org.springframework.http.InvalidMediaTypeException;
import org.springframework.http.MediaType;
import org.springframework.web.server.ResponseStatusException;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.netty.internal.shaded.reactor.pool.PoolAcquirePendingLimitException;
import reactor.util.context.ContextView;


/**
 * The type abstract http client plugin.
 */
public abstract class AbstractHttpClientPlugin<R> implements ShenyuPlugin {

    protected static final Logger LOG = LoggerFactory.getLogger(AbstractHttpClientPlugin.class);

    /**
     * Attribute key of the holder that owns the single request-body aggregation subscription.
     */
    private static final String CACHED_REQUEST_BODY_HOLDER = AbstractHttpClientPlugin.class.getName() + ".cachedRequestBodyHolder";

    /**
     * The propagator of the http protocol, null while tracing is not available.
     */
    private static final TraceContextPropagator TRACE_CONTEXT_PROPAGATOR = loadTraceContextPropagator();

    private static final long DEFAULT_TIMEOUT_MILLIS = 3000L;

    private final long maxInMemorySize;

    protected AbstractHttpClientPlugin(final long maxInMemorySize) {
        this.maxInMemorySize = maxInMemorySize;
    }

    @Override
    public final Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
        return Mono.deferContextual(context -> {
            HttpToolDispatchGuard guard = context.getOrDefault(HttpToolDispatchGuard.class, exchange.getAttribute(HttpToolDispatchGuard.ATTRIBUTE));
            Mono<Void> response = execute(exchange, chain, guard);
            return Objects.isNull(guard) ? response : response.contextWrite(current -> current.put(HttpToolDispatchGuard.class, guard));
        });
    }

    private Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain, final HttpToolDispatchGuard guard) {
        final ShenyuContext shenyuContext = exchange.getAttribute(Constants.CONTEXT);
        Objects.requireNonNull(shenyuContext);
        final URI uri = exchange.getAttribute(Constants.HTTP_URI);
        if (Objects.isNull(uri)) {
            Object error = ShenyuResultWrap.error(exchange, ShenyuResultEnum.CANNOT_FIND_URL);
            return WebFluxResultUtils.result(exchange, error);
        }
        if (Objects.nonNull(guard)) {
            guard.verify(exchange, uri);
        }
        Long idleMillis = exchange.getAttribute(Constants.STREAM_IDLE_TIMEOUT);
        return execute(exchange, chain, uri, Objects.isNull(idleMillis) ? null : new ResponseBodyIdleTimeout(idleMillis), guard);
    }

    private Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain, final URI uri,
                               final ResponseBodyIdleTimeout idleTimeout, final HttpToolDispatchGuard guard) {
        if (Objects.nonNull(idleTimeout)) {
            exchange.getAttributes().computeIfAbsent(HttpRouteResponseHeaders.ATTRIBUTE, key -> new HttpRouteResponseHeaders());
        }
        final long timeout = (long) Optional.ofNullable(exchange.getAttribute(Constants.HTTP_TIME_OUT)).orElse(DEFAULT_TIMEOUT_MILLIS);
        final Duration duration = Duration.ofMillis(timeout);
        final int retryTimes = retryCount(exchange, guard);
        final String retryStrategy = (String) Optional.ofNullable(exchange.getAttribute(Constants.RETRY_STRATEGY)).orElseGet(RetryEnum.CURRENT::getName);
        final String httpMethod = Objects.nonNull(exchange.getRequest().getMethod())
                ? exchange.getRequest().getMethod().name() : "UNKNOWN";
        LogUtils.debug(LOG, () -> String.format("The request urlPath is: %s, retryTimes is : %s, retryStrategy is : %s", uri, retryTimes, retryStrategy));
        final boolean cacheRequestBody = retryTimes > 0 && isRequestBodyRequired(httpMethod);
        final Flux<DataBuffer> requestBody = cacheRequestBody
                ? getCachedRequestBody(exchange)
                : exchange.getRequest().getBody();
        final Mono<R> response = withAttemptTimeout(exchange, duration,
                () -> checkedAttempt(exchange, uri, () -> doRequest(exchange, httpMethod, uri, requestBody)))
                .doOnError(error -> logRequestFailure(guard, error));
        // every transport subscription is one observed attempt: the observation is created
        // inside the client once the client is resolved and the attempt deadline is
        // admitted, so CURRENT resubscriptions and failover attempts each get their own
        // identity, and the serving attempt's terminal outcome is recorded when the
        // downstream chain (response body included) terminates (#8209)
        final Mono<R> retriedResponse = retryTimes <= 0
                ? response
                : executeWithRetry(response, exchange, duration, retryTimes);
        Mono<Void> result = retriedResponse
                .contextWrite(context -> Objects.isNull(idleTimeout) ? context.delete(ResponseBodyIdleTimeout.class)
                        : context.put(ResponseBodyIdleTimeout.class, idleTimeout))
                .onErrorMap(ShenyuException.class, th -> new ResponseStatusException(HttpStatus.SERVICE_UNAVAILABLE,
                        ShenyuResultEnum.CANNOT_FIND_HEALTHY_UPSTREAM_URL_AFTER_FAILOVER.getMsg(), th))
                .onErrorMap(AbstractHttpClientPlugin::mapUpstreamTimeout)
                .onErrorMap(DataBufferLimitException.class, th -> new ShenyuLocalRejectException(HttpStatus.PAYLOAD_TOO_LARGE,
                        "Request body exceeds the maxInMemorySize limit and cannot be cached for retry", th))
                .flatMap(responseValue -> writeAcceptedResponse(exchange, chain, responseValue))
                .doFinally(signalType -> finishObservedAttempt(exchange, signalType));
        Mono<Void> watched = watchIdle(exchange, result, idleTimeout);
        return releaseRequestResources(exchange, watched, idleTimeout, cacheRequestBody);
    }

    private void logRequestFailure(final HttpToolDispatchGuard guard, final Throwable error) {
        if (Objects.nonNull(guard) && !LocalPoolRejectionException.isLocalRejection(error)) {
            // A connector exception may embed the outbound Authorization header.
            LOG.error("Delegated HTTP transport failed ({})", error.getClass().getName());
        } else {
            LocalPoolRejectionReporter.INSTANCE.logAttemptError(LOG, error);
        }
    }

    private int retryCount(final ServerWebExchange exchange, final HttpToolDispatchGuard guard) {
        // Both delegated calls and circuit-breaker probes must stay on their one selected attempt.
        return Objects.nonNull(guard) || Boolean.TRUE.equals(exchange.getAttribute(UpstreamCircuitBreaker.HALF_OPEN_PROBE))
                ? 0 : (int) Optional.ofNullable(exchange.getAttribute(Constants.HTTP_RETRY)).orElse(0);
    }

    private Mono<Void> watchIdle(final ServerWebExchange exchange, final Mono<Void> result, final ResponseBodyIdleTimeout idleTimeout) {
        if (Objects.nonNull(idleTimeout)) {
            return idleTimeout.watch(result).onErrorMap(StreamIdleTimeoutException.class, error -> {
                LOG.warn("{} {}", exchange.getLogPrefix(), error.getMessage());
                if (exchange.getResponse().isCommitted()) {
                    return error;
                }
                exchange.<HttpRouteResponseHeaders>getRequiredAttribute(HttpRouteResponseHeaders.ATTRIBUTE).restore(exchange);
                return new ResponseStatusException(HttpStatus.GATEWAY_TIMEOUT, error.getMessage(), error);
            });
        }
        return result;
    }

    private Mono<Void> releaseRequestResources(final ServerWebExchange exchange, final Mono<Void> result,
                                               final ResponseBodyIdleTimeout idleTimeout, final boolean cacheRequestBody) {
        // The aggregation subscription intentionally outlives individual retry attempts: a timed out
        // attempt must not discard the body that a later retry still needs. It is disposed when the
        // logical request terminates, which also releases the buffers accumulated so far.
        boolean ownsResponse = Objects.nonNull(idleTimeout) || exchange.getAttributes().containsKey(HttpRouteDeadline.REQUEST)
                || exchange.getAttributes().containsKey(SharedHttpRequestDeadline.ATTRIBUTE);
        Mono<Void> owned = ownsResponse
                ? result.doFinally(signal -> {
                    if (exchange.getAttributes().remove(HttpRouteDeadline.ATTEMPT) instanceof HttpRouteDeadline attempt) {
                        attempt.abandon();
                    }
                }) : result;
        return cacheRequestBody ? owned.doFinally(signalType -> disposeCachedRequestBody(exchange)) : owned;
    }

    static <T> Mono<T> checkedAttempt(final ServerWebExchange exchange, final URI target, final Supplier<Mono<T>> send) {
        UpstreamRoutingContext routing = exchange.getAttribute(UpstreamRoutingContext.ATTRIBUTE);
        if (Objects.isNull(routing) || !routing.requiresMembershipCheck()) {
            return send.get();
        }
        // Retry publishers can resubscribe after discovery changed or the same address was relabelled.
        return Mono.defer(() -> {
            String selectorId = exchange.getAttribute(Constants.DIVIDE_SELECTOR_ID);
            boolean probe = Boolean.TRUE.equals(exchange.getAttribute(UpstreamCircuitBreaker.HALF_OPEN_PROBE));
            if (probe && !DefaultRetryStrategy.isSameUpstream(target, URI.create(exchange.getRequiredAttribute(Constants.HTTP_DOMAIN)))) {
                return Mono.error(new ResponseStatusException(HttpStatus.SERVICE_UNAVAILABLE, "Developer profile probe target changed"));
            }
            UpstreamCircuitBreaker circuitBreaker = exchange.getAttributeOrDefault(
                    UpstreamCircuitBreaker.ATTRIBUTE, UpstreamCircuitBreaker.getInstance());
            boolean eligible = routing.currentCandidates(selectorId).stream()
                    .filter(node -> DefaultRetryStrategy.isSameUpstream(target, URI.create(node.buildDomain())))
                    .anyMatch(node -> probe || circuitBreaker.isRequestAllowed(UpstreamCircuitBreaker.buildKey(selectorId, node)));
            return eligible ? send.get() : Mono.error(new ResponseStatusException(HttpStatus.SERVICE_UNAVAILABLE, "Developer profile upstream unavailable"));
        }).contextWrite(context -> context.put(ProfileHttpClientConnector.PROFILE_ATTEMPT, true));
    }

    private Mono<Void> writeAcceptedResponse(final ServerWebExchange exchange, final ShenyuPluginChain chain, final R response) {
        SharedHttpRequestDeadline shared = exchange.getAttribute(SharedHttpRequestDeadline.ATTRIBUTE);
        if (Objects.nonNull(shared)) {
            shared.acceptedHeaders(responseMediaType(response));
        }
        HttpRouteDeadline attempt = exchange.getAttribute(HttpRouteDeadline.ATTEMPT);
        if (Objects.isNull(attempt)) {
            return chain.execute(exchange);
        }
        return attempt.finish(Mono.defer(() -> chain.execute(exchange)))
                .onErrorMap(TimeoutException.class, HttpRouteDeadline::gatewayTimeout);
    }

    /**
     * Read the accepted upstream response's Content-Type before gateway header changes.
     * @param response the accepted response
     * @return the upstream Content-Type, or null if unavailable
     */
    protected String upstreamContentType(final R response) {
        return null;
    }

    private MediaType responseMediaType(final R response) {
        String contentType = upstreamContentType(response);
        if (StringUtils.isBlank(contentType)) {
            return null;
        }
        try {
            return MediaType.parseMediaType(contentType);
        } catch (InvalidMediaTypeException ex) {
            // The response cannot opt out of the body deadline without a recognized media type.
            return null;
        }
    }

    static <T> Mono<T> withAttemptTimeout(final ServerWebExchange exchange, final Duration duration, final Supplier<Mono<T>> send) {
        HttpRouteDeadline request = exchange.getAttribute(HttpRouteDeadline.REQUEST);
        SharedHttpRequestDeadline shared = exchange.getAttribute(SharedHttpRequestDeadline.ATTRIBUTE);
        if (Objects.isNull(request) && Objects.isNull(shared) && !exchange.getAttributes().containsKey(Constants.STREAM_IDLE_TIMEOUT)) {
            return limitHeaders(markLocalPoolRejection(send.get()), duration)
                    .doOnError(error -> finishCurrentObservation(exchange, reactor.core.publisher.SignalType.ON_ERROR))
                    .doOnCancel(() -> finishCurrentObservation(exchange, reactor.core.publisher.SignalType.CANCEL));
        }
        return Mono.deferContextual(context -> {
            if (Objects.nonNull(shared) && shared.expired()) {
                return Mono.error(new SharedHttpRequestDeadline.Expired());
            }
            if (Objects.nonNull(request) && request.expired()) {
                return Mono.error(HttpRouteDeadline.gatewayTimeout(null));
            }
            // An opted-in legacy request needs the same response ownership, but only headers have an absolute budget.
            HttpRouteDeadline attempt = new HttpRouteDeadline(Objects.isNull(request) ? 0 : duration.toMillis());
            exchange.getAttributes().put(HttpRouteDeadline.ATTEMPT, attempt);
            ResponseBodyIdleTimeout idle = context.getOrDefault(ResponseBodyIdleTimeout.class, null);
            Mono<T> timedAttempt = markLocalPoolRejection(send.get());
            Mono<T> sendAttempt = Objects.isNull(idle) ? timedAttempt : idle.bindAttempt(timedAttempt);
            Mono<T> response = Objects.isNull(request) ? limitHeaders(sendAttempt, duration) : attempt.limit(sendAttempt);
            // the timeout and deadline operators sit outside the transport attempt, so a
            // gateway deadline cancels the attempt subscription and only this boundary sees
            // the TimeoutException: record the attempt as ERROR here instead of letting the
            // inner cancellation classify it as a downstream CANCEL (#8209)
            return response
                    .doOnError(error -> {
                        attempt.abandon();
                        finishCurrentObservation(exchange, reactor.core.publisher.SignalType.ON_ERROR);
                    })
                    .doOnCancel(() -> {
                        attempt.abandon();
                        finishCurrentObservation(exchange, reactor.core.publisher.SignalType.CANCEL);
                    });
        });
    }

    private static <T> Mono<T> markLocalPoolRejection(final Mono<T> attempt) {
        return attempt.onErrorMap(error -> !LocalPoolRejectionException.isLocalRejection(error)
                        && ExceptionUtils.indexOfType(error, PoolAcquirePendingLimitException.class) >= 0,
                LocalPoolRejectionException::new);
    }

    private static <T> Mono<T> limitHeaders(final Mono<T> response, final Duration duration) {
        return response.timeout(duration, Mono.error(() -> new TimeoutException("Response took longer than timeout: " + duration)));
    }


    protected Mono<R> observeAttempt(final ServerWebExchange exchange, final URI uri,
                                   final String httpMethod, final Mono<R> attempt) {
        final UpstreamAttemptObserver observer = UpstreamAttemptObserverHolder.get();
        if (!UpstreamAttemptObserverHolder.isInstrumented()) {
            return attempt;
        }
        return Mono.defer(() -> {
            final UpstreamAttemptRecorder recorder = UpstreamAttemptRecorder.started(
                    exchange.getAttribute(Constants.DIVIDE_SELECTOR_ID),
                    uri.getScheme() + "://",
                    uri.getHost() + (uri.getPort() > 0 ? ":" + uri.getPort() : ""),
                    httpMethod,
                    // reuse the trace id of the gateway span; this adapter creates no span (#8209)
                    exchange.getAttribute(Constants.SHENYU_AGENT_TRACE_ID));
            exchange.getAttributes().put(UpstreamAttemptRecorder.CURRENT_ATTRIBUTE, recorder);
            final UpstreamAttemptObservation observation = recorder.observation();
            try {
                observer.onAttemptStarted(observation);
            } catch (RuntimeException e) {
                LOG.warn("upstream attempt observer failed on start", e);
            }
            // the terminal outcome of a failed or cancelled attempt is recorded by the
            // timeout boundary outside this transport subscription (withAttemptTimeout), so a
            // gateway deadline keeps its ERROR classification while a downstream cancellation
            // stays CANCELLED (#8209)
            return attempt.doOnNext(r -> {
                try {
                    // the transport records the headers at its response-header boundary
                    // (Netty responseConnection / WebClient onRawStatus), before a retryable
                    // status is turned into an error; this emission only covers transports
                    // without such a hook, and the first record wins
                    if (recorder.headersReady(extractStatusCode(r))) {
                        observer.onHeadersReady(observation);
                    }
                } catch (RuntimeException e) {
                    LOG.warn("upstream attempt observer failed on headers ready", e);
                }
            });
        });
    }

    /**
     * Records the response headers of the current transport attempt at the transport's
     * response-header boundary, before a retryable status is turned into an error. Both
     * HTTP clients convert a retryable response such as a 503 into an error after its
     * headers arrived; recording here keeps the failed attempt's status and its time to
     * headers instead of losing them with the error (#8209).
     *
     * @param exchange the current exchange
     * @param statusCode the status code received with the headers
     */
    protected void recordUpstreamHeaders(final ServerWebExchange exchange, final int statusCode) {
        if (!UpstreamAttemptObserverHolder.isInstrumented()) {
            return;
        }
        final UpstreamAttemptRecorder recorder = exchange.getAttribute(UpstreamAttemptRecorder.CURRENT_ATTRIBUTE);
        if (Objects.isNull(recorder)) {
            return;
        }
        try {
            final UpstreamAttemptObservation observation = recorder.observation();
            if (recorder.headersReady(statusCode)) {
                UpstreamAttemptObserverHolder.get().onHeadersReady(observation);
            }
        } catch (RuntimeException e) {
            LOG.warn("upstream attempt observer failed on headers ready", e);
        }
    }

    private void finishObservedAttempt(final ServerWebExchange exchange, final reactor.core.publisher.SignalType signalType) {
        finishCurrentObservation(exchange, signalType);
    }

    private static void finishCurrentObservation(final ServerWebExchange exchange,
                                                 final reactor.core.publisher.SignalType signalType) {
        final UpstreamAttemptRecorder recorder = exchange.getAttribute(UpstreamAttemptRecorder.CURRENT_ATTRIBUTE);
        if (Objects.nonNull(recorder)) {
            finishObservation(recorder, signalType);
        }
    }

    private static void finishObservation(final UpstreamAttemptRecorder recorder,
                                          final reactor.core.publisher.SignalType signalType) {
        final UpstreamAttemptObservation.Outcome outcome;
        if (signalType == reactor.core.publisher.SignalType.ON_ERROR) {
            outcome = UpstreamAttemptObservation.Outcome.ERROR;
        } else if (signalType == reactor.core.publisher.SignalType.CANCEL) {
            outcome = UpstreamAttemptObservation.Outcome.CANCELLED;
        } else {
            // a rejected status reaching the terminal callback (e.g. drained after a 5xx
            // with no retries) is a failed attempt, not a successful one (#8209)
            final Integer status = recorder.observation().getHeadersStatus();
            outcome = Objects.nonNull(status) && (status < 200 || status >= 300)
                    ? UpstreamAttemptObservation.Outcome.ERROR
                    : UpstreamAttemptObservation.Outcome.COMPLETED;
        }
        if (recorder.finish(outcome)) {
            try {
                UpstreamAttemptObserverHolder.get().onAttemptFinished(recorder.observation());
            } catch (RuntimeException e) {
                LOG.warn("upstream attempt observer failed on finish", e);
            }
        }
    }

    /**
     * The response status observed in the attempt's response object, or null when this
     * client does not expose one. The default keeps the observation hook optional and
     * source-compatible for clients outside this repository: a subclass that does not
     * override it still records headers-ready timing, only without a status (#8209).
     *
     * @param response the attempt's response object
     * @return the status code, or null
     */
    protected Integer extractStatusCode(final R response) {
        return null;
    }

    private static Throwable mapUpstreamTimeout(final Throwable throwable) {
        for (Throwable cause : ExceptionUtils.getThrowableList(throwable)) {
            // Retry strategies may already have assigned a status such as 408 or 503.
            if (cause instanceof ResponseStatusException) {
                return throwable;
            }
            if (cause instanceof TimeoutException || cause instanceof SocketTimeoutException
                    || cause instanceof io.netty.channel.ConnectTimeoutException
                    || cause instanceof io.netty.handler.timeout.TimeoutException) {
                return new ResponseStatusException(HttpStatus.GATEWAY_TIMEOUT,
                        StringUtils.defaultIfBlank(cause.getMessage(), "Upstream request timed out"), throwable);
            }
        }
        return throwable;
    }

    private Mono<R> executeWithRetry(final Mono<R> response, final ServerWebExchange exchange, final Duration duration, final int retryTimes) {
        final RetryStrategy<R> strategy;
        final String retryStrategyType = (String) Optional.ofNullable(exchange.getAttribute(Constants.HTTP_RETRY_BACK_OFF_SPEC))
                .orElse(HttpRetryBackoffSpecEnum.getDefault());
        final HttpRetryBackoffSpecEnum spec = HttpRetryBackoffSpecEnum.acquireByName(retryStrategyType);
        switch (spec) {
            case EXPONENTIAL_BACKOFF:
                strategy = new ExponentialRetryBackoffStrategy<>(this);
                break;
            case FIXED_BACKOFF:
                strategy = new FixedRetryStrategy<>(this);
                break;
            default:
                strategy = new DefaultRetryStrategy<>(this);
        }
        return strategy.execute(response, exchange, duration, retryTimes);
    }

    /**
     * Injects the trace context of the request into the carrier of the outgoing call, so that the
     * upstream service continues the trace of the client.
     *
     * @param exchange the current exchange
     * @param carrier the carrier of the outgoing call
     */
    protected void injectTraceContext(final ServerWebExchange exchange, final TraceContextCarrier carrier) {
        if (Objects.isNull(TRACE_CONTEXT_PROPAGATOR)) {
            return;
        }
        TRACE_CONTEXT_PROPAGATOR.inject(exchange, carrier);
    }

    /**
     * Loads the propagator of the http protocol.
     *
     * <p>Tracing is optional for a deployment, so a propagator which cannot be loaded must never break
     * the http client plugin. Either the tracing module is not on the classpath at all, which is the
     * normal case, or it is there while one of its dependencies is missing: the second case fails
     * while the implementation class is initialized, which raises an error rather than an exception,
     * and it would otherwise fail the initialization of this plugin and take every forwarded request
     * with it.</p>
     *
     * @return the trace context propagator, null while tracing is not available and the trace context
     *         of the client keeps being forwarded as it is
     */
    private static TraceContextPropagator loadTraceContextPropagator() {
        return loadTraceContextPropagator(() -> ExtensionLoader.getExtensionLoader(TraceContextPropagator.class)
                .getJoin(TraceContextPropagator.HTTP));
    }

    /**
     * Loads the propagator of the http protocol from the given lookup, which keeps the failure paths
     * of the call above testable.
     *
     * @param lookup the lookup of the propagator
     * @return the trace context propagator, null while tracing is not available
     */
    static TraceContextPropagator loadTraceContextPropagator(final Supplier<TraceContextPropagator> lookup) {
        try {
            return lookup.get();
        } catch (IllegalArgumentException ex) {
            // no propagator is registered for the http protocol, tracing is not installed
            LOG.debug("shenyu tracing is not available, the trace context of the client is forwarded as it is");
            return null;
        } catch (RuntimeException | LinkageError ex) {
            // tracing is installed but could not be loaded, forwarding is not affected by that
            LOG.warn("shenyu tracing could not load its trace context propagator, the trace context of the client is forwarded as it is", ex);
            return null;
        }
    }

    /**
     * Cache the request body as byte[] so it can be replayed during retry.
     *
     * <p>The original body Flux from the Netty channel is single-use; without caching,
     * retry attempts would send an empty body.
     *
     * <p>Idempotent: the cached Flux is stored in exchange attributes so that both
     * CURRENT (retryWhen) and FAILOVER (resend) paths share the same replayable instance.
     * The aggregation subscription itself is owned by a holder which can be disposed when the
     * logical request terminates, so that a cancelled request does not keep pooled buffers.
     *
     * @param exchange the server web exchange
     * @return a replayable Flux of DataBuffer
     */
    protected Flux<DataBuffer> getCachedRequestBody(final ServerWebExchange exchange) {
        Flux<DataBuffer> cached = exchange.getAttribute(Constants.CACHED_REQUEST_BODY);
        if (Objects.nonNull(cached)) {
            return cached;
        }
        final int joinLimit = (int) Math.min(maxInMemorySize, Integer.MAX_VALUE);
        final CachedRequestBody cachedRequestBody = new CachedRequestBody(
                DataBufferUtils.join(exchange.getRequest().getBody(), joinLimit)
                        .map(AbstractHttpClientPlugin::readBytes)
                        .defaultIfEmpty(new byte[0]));
        cached = cachedRequestBody.asFlux(exchange);
        exchange.getAttributes().put(Constants.CACHED_REQUEST_BODY, cached);
        exchange.getAttributes().put(CACHED_REQUEST_BODY_HOLDER, cachedRequestBody);
        return cached;
    }

    private static void disposeCachedRequestBody(final ServerWebExchange exchange) {
        final CachedRequestBody cachedRequestBody = exchange.getAttribute(CACHED_REQUEST_BODY_HOLDER);
        if (Objects.nonNull(cachedRequestBody)) {
            cachedRequestBody.dispose();
        }
    }

    private static byte[] readBytes(final DataBuffer dataBuffer) {
        byte[] bytes = new byte[dataBuffer.readableByteCount()];
        dataBuffer.read(bytes);
        DataBufferUtils.release(dataBuffer);
        return bytes;
    }


    /**
     * Process the Web request.
     *
     * @param exchange    the current server exchange
     * @param httpMethod  http method, eg.POST
     * @param uri         the request uri
     * @param body        the request body
     * @return {@code Mono<Void>} to indicate when request processing is complete
     */
    protected abstract Mono<R> doRequest(ServerWebExchange exchange, String httpMethod,
                                         URI uri, Flux<DataBuffer> body);

    protected boolean isRequestBodyRequired(final String httpMethod) {
        return !"GET".equals(httpMethod) && !"HEAD".equals(httpMethod);
    }

    protected boolean shouldFailover(final ServerWebExchange exchange, final int statusCode) {
        String retryStrategy = exchange.getAttribute(Constants.RETRY_STRATEGY);
        return RetryEnum.FAILOVER.getName().equals(retryStrategy) && statusCode >= 500 && statusCode < 600;
    }

    protected void duplicateHeaders(final ServerWebExchange exchange, final HttpHeaders headers, final UniqueHeaderEnum uniqueHeaderEnum) {
        final String duplicateHeader = exchange.getAttribute(uniqueHeaderEnum.getName());
        if (StringUtils.isEmpty(duplicateHeader)) {
            return;
        }
        List<String> duplicateHeaderList = Arrays.asList(StringUtils.split(duplicateHeader, Constants.SEPARATOR_CHARS));
        if (CollectionUtils.isEmpty(duplicateHeaderList)) {
            return;
        }
        HeaderUniqueStrategyEnum strategy = exchange.getAttributeOrDefault(uniqueHeaderEnum.getStrategy(), HeaderUniqueStrategyEnum.RETAIN_FIRST);
        for (String headerKey : duplicateHeaderList) {
            this.duplicate(headers, headerKey, strategy);
        }
    }
    
    protected void duplicate(final HttpHeaders headers, final String header, final HeaderUniqueStrategyEnum strategy) {
        List<String> headerValues = headers.get(header);
        if (Objects.isNull(headerValues) || headerValues.size() <= 1) {
            return;
        }
        switch (strategy) {
            case RETAIN_FIRST:
                headers.set(header, headerValues.get(0));
                break;
            case RETAIN_LAST:
                headers.set(header, headerValues.get(headerValues.size() - 1));
                break;
            case RETAIN_UNIQUE:
                headers.put(header, new ArrayList<>(new LinkedHashSet<>(headerValues)));
                break;
            default:
                throw new IllegalStateException("Unexpected value: " + strategy);
        }
    }

    /**
     * Aggregates the request body once and replays the aggregated bytes to every retry.
     *
     * <p>Cancelling one subscriber only stops that replay; {@link #dispose()} cancels the
     * aggregation subscription itself, which releases the pooled buffers accumulated by
     * {@link DataBufferUtils#join}.
     */
    private static final class CachedRequestBody {

        private final Mono<byte[]> aggregation;

        private final Sinks.One<byte[]> body = Sinks.one();

        private final AtomicReference<Disposable> subscription = new AtomicReference<>();

        private final AtomicBoolean started = new AtomicBoolean();

        private final AtomicBoolean disposed = new AtomicBoolean();

        CachedRequestBody(final Mono<byte[]> aggregation) {
            this.aggregation = aggregation;
        }

        Flux<DataBuffer> asFlux(final ServerWebExchange exchange) {
            return Mono.deferContextual(contextView -> {
                start(contextView);
                return body.asMono();
            }).flatMapMany(bytes -> {
                if (bytes.length == 0) {
                    return Flux.empty();
                }
                // ServerHttpRequest has no bufferFactory() API in Spring; the response's
                // factory shares the same allocator, and NettyHttpClientPlugin.doRequest
                // requires NettyDataBuffer from it.
                return Flux.just(exchange.getResponse().bufferFactory().wrap(bytes));
            });
        }

        void dispose() {
            if (disposed.compareAndSet(false, true)) {
                final Disposable current = subscription.get();
                if (Objects.nonNull(current)) {
                    current.dispose();
                }
            }
        }

        private void start(final ContextView contextView) {
            if (!started.compareAndSet(false, true)) {
                return;
            }
            final Disposable current = aggregation.contextWrite(contextView)
                    .subscribe(body::tryEmitValue, body::tryEmitError);
            subscription.set(current);
            if (disposed.get()) {
                current.dispose();
            }
        }
    }
}

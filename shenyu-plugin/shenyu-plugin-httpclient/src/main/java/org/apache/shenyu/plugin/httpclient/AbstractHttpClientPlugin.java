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
import org.apache.shenyu.common.utils.LogUtils;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.base.circuitbreaker.ShenyuLocalRejectException;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.apache.shenyu.plugin.api.result.ShenyuResultEnum;
import org.apache.shenyu.plugin.api.result.ShenyuResultWrap;
import org.apache.shenyu.plugin.api.tracing.TraceContextCarrier;
import org.apache.shenyu.plugin.api.tracing.TraceContextPropagator;
import org.apache.shenyu.plugin.api.utils.HttpRouteDeadline;
import org.apache.shenyu.plugin.api.utils.WebFluxResultUtils;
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
import org.springframework.web.server.ResponseStatusException;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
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

    private final long maxInMemorySize;

    protected AbstractHttpClientPlugin(final long maxInMemorySize) {
        this.maxInMemorySize = maxInMemorySize;
    }

    @Override
    public final Mono<Void> execute(final ServerWebExchange exchange, final ShenyuPluginChain chain) {
        final ShenyuContext shenyuContext = exchange.getAttribute(Constants.CONTEXT);
        Objects.requireNonNull(shenyuContext);
        final URI uri = exchange.getAttribute(Constants.HTTP_URI);
        if (Objects.isNull(uri)) {
            Object error = ShenyuResultWrap.error(exchange, ShenyuResultEnum.CANNOT_FIND_URL);
            return WebFluxResultUtils.result(exchange, error);
        }
        final long timeout = (long) Optional.ofNullable(exchange.getAttribute(Constants.HTTP_TIME_OUT)).orElse(3000L);
        final Duration duration = Duration.ofMillis(timeout);
        // A probe must describe one attempt against its recovering target.
        // Retrying it (including failover) could turn that target's failure into
        // another target's success and incorrectly close the original breaker.
        final int retryTimes = Boolean.TRUE.equals(exchange.getAttribute(UpstreamCircuitBreaker.HALF_OPEN_PROBE))
                ? 0 : (int) Optional.ofNullable(exchange.getAttribute(Constants.HTTP_RETRY)).orElse(0);
        final String retryStrategy = (String) Optional.ofNullable(exchange.getAttribute(Constants.RETRY_STRATEGY)).orElseGet(RetryEnum.CURRENT::getName);
        final String httpMethod = Objects.nonNull(exchange.getRequest().getMethod())
                ? exchange.getRequest().getMethod().name() : "UNKNOWN";
        LogUtils.debug(LOG, () -> String.format("The request urlPath is: %s, retryTimes is : %s, retryStrategy is : %s", uri, retryTimes, retryStrategy));
        final boolean cacheRequestBody = retryTimes > 0 && isRequestBodyRequired(httpMethod);
        final Flux<DataBuffer> requestBody = cacheRequestBody
                ? getCachedRequestBody(exchange)
                : exchange.getRequest().getBody();
        final Mono<R> response = withAttemptTimeout(exchange, duration, () -> doRequest(exchange, httpMethod, uri, requestBody))
                .doOnError(e -> LOG.error(e.getMessage(), e));
        // every transport subscription is one observed attempt: the observation is created
        // inside the client once the client is resolved and the attempt deadline is
        // admitted, so CURRENT resubscriptions and failover attempts each get their own
        // identity, and the serving attempt's terminal outcome is recorded when the
        // downstream chain (response body included) terminates (#8209)
        final Mono<R> retriedResponse = retryTimes <= 0
                ? response
                : executeWithRetry(response, exchange, duration, retryTimes);
        final Mono<Void> result = retriedResponse
                .onErrorMap(ShenyuException.class, th -> new ResponseStatusException(HttpStatus.SERVICE_UNAVAILABLE,
                        ShenyuResultEnum.CANNOT_FIND_HEALTHY_UPSTREAM_URL_AFTER_FAILOVER.getMsg(), th))
                .onErrorMap(AbstractHttpClientPlugin::mapUpstreamTimeout)
                .onErrorMap(DataBufferLimitException.class, th -> new ShenyuLocalRejectException(HttpStatus.PAYLOAD_TOO_LARGE,
                        "Request body exceeds the maxInMemorySize limit and cannot be cached for retry", th))
                .flatMap(o -> {
                    HttpRouteDeadline attempt = exchange.getAttribute(HttpRouteDeadline.ATTEMPT);
                    return Objects.isNull(attempt) ? chain.execute(exchange)
                            : attempt.finish(Mono.defer(() -> chain.execute(exchange)))
                                    .onErrorMap(TimeoutException.class, HttpRouteDeadline::gatewayTimeout);
                })
                .doFinally(signalType -> finishObservedAttempt(exchange, signalType));
        // The aggregation subscription intentionally outlives individual retry attempts: a timed out
        // attempt must not discard the body that a later retry still needs. It is disposed when the
        // logical request terminates, which also releases the buffers accumulated so far.
        Mono<Void> owned = exchange.getAttributes().containsKey(HttpRouteDeadline.REQUEST)
                ? result.doFinally(signal -> {
                    if (exchange.getAttributes().remove(HttpRouteDeadline.ATTEMPT) instanceof HttpRouteDeadline attempt) {
                        attempt.abandon();
                    }
                }) : result;
        return cacheRequestBody ? owned.doFinally(signalType -> disposeCachedRequestBody(exchange)) : owned;
    }

    static <T> Mono<T> withAttemptTimeout(final ServerWebExchange exchange, final Duration duration, final Supplier<Mono<T>> send) {
        HttpRouteDeadline request = exchange.getAttribute(HttpRouteDeadline.REQUEST);
        if (Objects.isNull(request)) {
            return send.get()
                    .timeout(duration, Mono.error(() -> new TimeoutException("Response took longer than timeout: " + duration)))
                    .doOnError(error -> finishCurrentObservation(exchange, reactor.core.publisher.SignalType.ON_ERROR))
                    .doOnCancel(() -> finishCurrentObservation(exchange, reactor.core.publisher.SignalType.CANCEL));
        }
        return Mono.defer(() -> {
            if (request.expired()) {
                return Mono.error(HttpRouteDeadline.gatewayTimeout(null));
            }
            HttpRouteDeadline attempt = new HttpRouteDeadline(duration.toMillis());
            exchange.getAttributes().put(HttpRouteDeadline.ATTEMPT, attempt);
            // the timeout and deadline operators sit outside the transport attempt, so a
            // gateway deadline cancels the attempt subscription and only this boundary sees
            // the TimeoutException: record the attempt as ERROR here instead of letting the
            // inner cancellation classify it as a downstream CANCEL (#8209)
            return attempt.limit(send.get())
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

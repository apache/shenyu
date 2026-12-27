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

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.enums.LoadBalanceEnum;
import org.apache.shenyu.common.enums.RetryEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.UriUtils;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.api.utils.HttpRouteDeadline;
import org.apache.shenyu.plugin.api.utils.RequestUrlUtils;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.apache.shenyu.plugin.base.utils.LoadbalancerUtils;
import org.apache.shenyu.plugin.base.utils.SharedHttpRequestDeadline;
import org.apache.shenyu.plugin.base.utils.UpstreamAttemptOwner;
import org.apache.shenyu.plugin.base.utils.UpstreamRoutingContext;
import org.apache.shenyu.plugin.httpclient.exception.ShenyuTimeoutException;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.http.HttpStatus;
import org.apache.shenyu.plugin.base.circuitbreaker.ShenyuLocalRejectException;
import org.springframework.web.server.ResponseStatusException;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;
import reactor.util.retry.Retry;
import reactor.util.retry.RetryBackoffSpec;

import java.net.URI;
import java.time.Duration;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Predicate;
import java.util.stream.Collectors;


/**
 * Default Retry Policy Class
 * Keep the original default request retry test without any changes.
 * @param <R> Request Response Type
 */
public class DefaultRetryStrategy<R> implements RetryStrategy<R> {
    private static final Logger LOG = LoggerFactory.getLogger(DefaultRetryStrategy.class);

    // RetryBackoffSpec is copy-on-write; request-specific limits and callbacks are derived below.
    private static final RetryBackoffSpec CURRENT_RETRY_TEMPLATE = Retry.backoff(1, Duration.ofMillis(20L))
            .maxBackoff(Duration.ofSeconds(20L))
            .transientErrors(true)
            .jitter(0.5d)
            .filter(DefaultRetryStrategy::isRetryable);

    private final AbstractHttpClientPlugin<R> httpClientPlugin;

    public DefaultRetryStrategy(final AbstractHttpClientPlugin<R> httpClientPlugin) {
        this.httpClientPlugin = httpClientPlugin;
    }

    @Override
    public Mono<R> execute(final Mono<R> clientResponse, final ServerWebExchange exchange, final Duration duration, final int retryTimes) {
        final String retryStrategy = (String) Optional.ofNullable(exchange.getAttribute(Constants.RETRY_STRATEGY)).orElseGet(() -> "current");
        if (RetryEnum.CURRENT.getName().equals(retryStrategy)) {
            //old version of DividePlugin and SpringCloudPlugin will run on this
            RetryBackoffSpec retryBackoffSpec = CURRENT_RETRY_TEMPLATE.maxAttempts(retryTimes)
                    .onRetryExhaustedThrow((retryBackoffSpecErr, retrySignal) -> {
                        if (exchange.getAttributes().containsKey(HttpRouteDeadline.REQUEST) && retrySignal.failure() instanceof TimeoutException) {
                            return retrySignal.failure();
                        }
                        throw new ShenyuTimeoutException("Request timeout, the maximum number of retry times has been exceeded");
                    });
            return RetryTimeoutUtils.limitSequence(clientResponse.retryWhen(retryBackoffSpec), exchange, duration, retryTimes, Duration.ofSeconds(20))
                    .onErrorMap(ShenyuTimeoutException.class, th -> new ResponseStatusException(HttpStatus.REQUEST_TIMEOUT, th.getMessage(), th))
                    .onErrorMap(java.util.concurrent.TimeoutException.class, th -> new ResponseStatusException(HttpStatus.GATEWAY_TIMEOUT, th.getMessage(), th));
        }
        return executeFailover(clientResponse, exchange, duration, retryTimes, Duration.ZERO, th -> true);
    }

    private static boolean isRetryable(final Throwable error) {
        return (error instanceof TimeoutException || error instanceof io.netty.channel.ConnectTimeoutException
                || error instanceof io.netty.handler.timeout.ReadTimeoutException || error instanceof IllegalStateException)
                && !(error instanceof org.springframework.core.io.buffer.DataBufferLimitException);
    }

    /**
     * Retry eligible failures on another upstream after the configured delay.
     *
     * @param clientResponse original request response
     * @param exchange current exchange
     * @param duration timeout per request
     * @param retryTimes number of retries
     * @param backoff delay before selecting the next upstream
     * @param retryFilter eligible failures
     * @return response after failover
     */
    Mono<R> executeFailover(final Mono<R> clientResponse, final ServerWebExchange exchange, final Duration duration,
                           final int retryTimes, final Duration backoff, final Predicate<Throwable> retryFilter) {
        final Set<URI> exclude = new HashSet<>(Collections.singletonList(Objects.requireNonNull(exchange.getAttribute(Constants.HTTP_URI))));
        // a gateway-local rejection (e.g. the request-body limit) is not an upstream
        // failure: failover must not consume a retry on it and the exhausted-retries
        // mapping must not replace it with a 503 that would count toward the breaker
        final Predicate<Throwable> retryable = th -> !(th instanceof ShenyuLocalRejectException) && retryFilter.test(th);
        final AtomicReference<Throwable> lastError = new AtomicReference<>();
        Mono<R> result = trackInitialAttempt(clientResponse, exchange, lastError);
        for (int i = 0; i < retryTimes; i++) {
            result = result.onErrorResume(retryable, th -> {
                lastError.set(th);
                return backoff.isZero()
                        ? resend(exchange, duration, exclude, lastError)
                        : Mono.delay(backoff).flatMap(ignored -> resend(exchange, duration, exclude, lastError));
            });
        }
        return mapFailoverErrors(result);
    }

    /**
     * Retry eligible failures on another upstream using the supplied backoff policy.
     *
     * @param clientResponse original request response
     * @param exchange current exchange
     * @param duration timeout per request
     * @param retry retry policy
     * @return response after failover
     */
    Mono<R> executeFailover(final Mono<R> clientResponse, final ServerWebExchange exchange, final Duration duration, final Retry retry) {
        return mapFailoverErrors(Mono.defer(() -> {
            final Set<URI> exclude = new HashSet<>(Collections.singletonList(Objects.requireNonNull(exchange.getAttribute(Constants.HTTP_URI))));
            final AtomicBoolean firstAttempt = new AtomicBoolean(true);
            final AtomicReference<Throwable> lastError = new AtomicReference<>();
            final Mono<R> initial = trackInitialAttempt(clientResponse, exchange, lastError);
            return Mono.defer(() -> firstAttempt.compareAndSet(true, false) ? initial : resend(exchange, duration, exclude, lastError))
                    .retryWhen(retry);
        }));
    }

    private Mono<R> trackInitialAttempt(final Mono<R> response, final ServerWebExchange exchange,
                                        final AtomicReference<Throwable> lastError) {
        final Mono<R> primary = response.doOnError(error -> {
            lastError.set(error);
            exchange.getAttributes().put(UpstreamCircuitBreaker.INITIAL_FAILOVER_LOCAL_REJECTION,
                    UpstreamCircuitBreaker.isLocalReject(error));
        });
        final UpstreamAttemptOwner owner = exchange.getAttribute(UpstreamAttemptOwner.ATTRIBUTE);
        if (Objects.isNull(owner)) {
            return primary;
        }
        // Release a failed attempt before waiting for a retry (#8158). A successful response
        // stays reserved until its body finishes. A late callback must not release the standby.
        final Upstream initial = owner.current();
        return primary.doFinally(signal -> {
            if (signal != SignalType.ON_COMPLETE) {
                owner.release(initial, signal, lastError.get());
            }
        });
    }

    private Mono<R> mapFailoverErrors(final Mono<R> response) {
        return response.onErrorMap(ShenyuException.class, th -> new ResponseStatusException(HttpStatus.SERVICE_UNAVAILABLE,
                        "CANNOT_FIND_HEALTHY_UPSTREAM_URL_AFTER_FAILOVER", th))
                .onErrorMap(java.util.concurrent.TimeoutException.class, th -> new ResponseStatusException(HttpStatus.GATEWAY_TIMEOUT, th.getMessage(), th));
    }

    private List<Upstream> retryCandidates(final ServerWebExchange exchange, final String selectorId,
                                           final Set<URI> exclude, final UpstreamCircuitBreaker circuitBreaker) {
        // Refresh health/topology without losing the request's resolved label partition.
        final UpstreamRoutingContext routing = exchange.getAttribute(UpstreamRoutingContext.ATTRIBUTE);
        final List<Upstream> availableUpstreamList = Objects.isNull(routing)
                ? UpstreamCacheManager.getInstance().findUpstreamListBySelectorId(selectorId)
                : routing.currentCandidates(selectorId);
        if (Objects.isNull(availableUpstreamList)) {
            return Collections.emptyList();
        }
        return availableUpstreamList.stream().filter(data -> {
            final URI upstreamUri = URI.create(data.buildDomain());
            for (URI needToExclude : exclude) {
                if (isSameUpstream(needToExclude, upstreamUri)) {
                    return false;
                }
            }
            return true;
        })
                //skip upstreams that are still blocked by the built-in circuit breaker
                .filter(data -> circuitBreaker.isRequestAllowed(UpstreamCircuitBreaker.buildKey(selectorId, data)))
                .collect(Collectors.toList());
    }

    private Mono<R> resend(final ServerWebExchange exchange,
                           final Duration duration,
                           final Set<URI> exclude,
                           final AtomicReference<Throwable> lastError) {
        final UpstreamAttemptOwner owner = exchange.getAttribute(UpstreamAttemptOwner.ATTRIBUTE);
        if (Objects.nonNull(owner)) {
            // reaching a resend means the previous attempt failed; release that attempt before
            // selecting and reserving the next one. The release is idempotent with the failure
            // callback that may run just after this method starts (#8158).
            owner.releaseCurrent(SignalType.ON_ERROR, lastError.get());
        }
        SharedHttpRequestDeadline shared = exchange.getAttribute(SharedHttpRequestDeadline.ATTRIBUTE);
        if (Objects.nonNull(shared) && shared.expired()) {
            return Mono.error(new SharedHttpRequestDeadline.Expired());
        }
        final String selectorId = exchange.getAttribute(Constants.DIVIDE_SELECTOR_ID);
        final String loadBalance = exchange.getAttribute(Constants.LOAD_BALANCE);
        final UpstreamCircuitBreaker circuitBreaker = exchange.getAttributeOrDefault(
                UpstreamCircuitBreaker.ATTRIBUTE, UpstreamCircuitBreaker.getInstance());
        final List<Upstream> upstreamList = retryCandidates(exchange, selectorId, exclude, circuitBreaker);
        if (upstreamList.isEmpty()) {
            // no need to retry anymore
            return Mono.error(new ShenyuException("CANNOT_FIND_HEALTHY_UPSTREAM_URL_AFTER_FAILOVER"));
        }
        final Upstream upstream = LoadbalancerUtils.getForExchange(upstreamList, loadBalance, exchange);
        if (Objects.isNull(upstream)) {
            // no need to retry anymore
            return Mono.error(new ShenyuException("CANNOT_FIND_HEALTHY_UPSTREAM_URL_AFTER_FAILOVER"));
        }
        final boolean ownerPresent = Objects.nonNull(owner);
        final long unownedAttemptStartMillis = ownerPresent ? 0L : System.currentTimeMillis();
        final AtomicReference<Throwable> retryError = new AtomicReference<>();
        boolean reserved = false;
        try {
            reserved = reserveRetryTarget(upstream, loadBalance);
            if (ownerPresent) {
                // Transfer ownership before constructing the request: a succeeded attempt is
                // released by the terminal callback when its body finishes, a failed one by the
                // callback below. A synchronous failure after this point releases the new target.
                owner.move(upstream);
            }
            final URI newUri = RequestUrlUtils.buildRequestUri(exchange, upstream.buildDomain());
            // in order not to affect the next retry call, newUri needs to be excluded
            exclude.add(newUri);
            final String breakerKey = UpstreamCircuitBreaker.buildKey(selectorId, upstream);
            Mono<R> retryResponse = AbstractHttpClientPlugin.withAttemptTimeout(exchange, duration,
                    () -> AbstractHttpClientPlugin.checkedAttempt(exchange, newUri,
                            () -> httpClientPlugin.doRequest(exchange, exchange.getRequest().getMethod().name(), newUri, httpClientPlugin.getCachedRequestBody(exchange))))
                    .doOnError(e -> {
                        retryError.set(e);
                        lastError.set(e);
                        LocalPoolRejectionReporter.INSTANCE.logAttemptError(LOG, e);
                    });
            if (ownerPresent) {
                retryResponse = retryResponse.doFinally(signal -> {
                    if (signal != SignalType.ON_COMPLETE) {
                        // identity CAS: an immediate resend may already have moved ownership to the
                        // next attempt, and this callback must never release that newer target
                        owner.release(upstream, signal, retryError.get());
                    }
                });
            } else if (reserved) {
                // no Divide attempt owner (non-Divide caller): keep the previous accounting
                retryResponse = retryResponse.doFinally(signal ->
                        releaseUnownedRetryAttempt(upstream, exchange, unownedAttemptStartMillis, signal, retryError.get()));
            }
            return circuitBreaker.trackOutcome(retryResponse, breakerKey);
        } catch (RuntimeException ex) {
            if (ownerPresent) {
                owner.release(upstream, SignalType.ON_ERROR, ex);
            } else if (reserved) {
                releaseUnownedRetryAttempt(upstream, exchange, unownedAttemptStartMillis, SignalType.ON_ERROR, ex);
            }
            throw ex;
        }
    }

    private boolean reserveRetryTarget(final Upstream upstream, final String loadBalance) {
        if (LoadBalanceEnum.LEAST_ACTIVITY.getName().equals(loadBalance)) {
            // Least active compares outstanding requests but does not reserve on select.
            upstream.getInflight().incrementAndGet();
            return true;
        }
        // P2C, shortestResponse and adaptive selection already incremented the retry target.
        // Do not increment again. An owner releases that reservation with the attempt;
        // without one, the completion callback below releases it once.
        return LoadBalanceEnum.P2C.getName().equals(loadBalance)
                || LoadBalanceEnum.SHORTEST_RESPONSE.getName().equals(loadBalance)
                || LoadBalanceEnum.ADAPTIVE.getName().equals(loadBalance);
    }

    private void releaseUnownedRetryAttempt(final Upstream upstream, final ServerWebExchange exchange,
                                            final long unownedAttemptStartMillis, final SignalType signal,
                                            final Throwable error) {
        if (LoadBalanceEnum.ADAPTIVE.getName().equals(exchange.getAttribute(Constants.LOAD_BALANCE))) {
            UpstreamAttemptOwner.releaseAdaptive(upstream, exchange,
                    System.currentTimeMillis() - unownedAttemptStartMillis, signal, error);
        } else {
            upstream.getInflight().decrementAndGet();
        }
    }

    static boolean isSameUpstream(final URI first, final URI second) {
        final String firstScheme = first.getScheme().toLowerCase(Locale.ROOT);
        final String secondScheme = second.getScheme().toLowerCase(Locale.ROOT);
        return firstScheme.equals(secondScheme)
                && first.getHost().equalsIgnoreCase(second.getHost())
                && UriUtils.getActualPort(firstScheme, first.getPort()) == UriUtils.getActualPort(secondScheme, second.getPort());
    }
}

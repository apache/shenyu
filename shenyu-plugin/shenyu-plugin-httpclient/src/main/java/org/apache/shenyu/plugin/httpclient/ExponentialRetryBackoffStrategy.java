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

import io.netty.channel.ConnectTimeoutException;
import io.netty.handler.timeout.ReadTimeoutException;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.enums.RetryEnum;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.apache.shenyu.plugin.httpclient.exception.ShenyuUpstreamStatusException;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.http.HttpMethod;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;
import reactor.netty.http.client.PrematureCloseException;
import reactor.util.retry.Retry;
import reactor.util.retry.RetryBackoffSpec;

import java.net.ConnectException;
import java.net.SocketTimeoutException;
import java.time.Duration;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicReference;
import java.util.concurrent.TimeoutException;

/**
 * Exponential Retry Backoff Strategy.
 *
 */
public class ExponentialRetryBackoffStrategy<R> implements RetryStrategy<R> {
    private static final Logger LOG = LoggerFactory.getLogger(ExponentialRetryBackoffStrategy.class);

    private final AbstractHttpClientPlugin<R> httpClientPlugin;

    /**
     * The serving-attempt sink handed to failover attempts, so a failover target's
     * success is credited at its body phase and its body errors are recorded (#8156).
     */
    private final AtomicReference<UpstreamCircuitBreaker.ServingAttempt> servingAttempt;

    public ExponentialRetryBackoffStrategy(final AbstractHttpClientPlugin<R> httpClientPlugin) {
        this(httpClientPlugin, null);
    }

    public ExponentialRetryBackoffStrategy(final AbstractHttpClientPlugin<R> httpClientPlugin,
                                           final AtomicReference<UpstreamCircuitBreaker.ServingAttempt> servingAttempt) {
        this.httpClientPlugin = httpClientPlugin;
        this.servingAttempt = servingAttempt;
    }

    /**
     * Execute retry policy.
     *
     * @param response    The Mono object of the response
     * @param exchange    Current Server Exchange Object
     * @param duration    Timeout
     * @param retryTimes  Number of retries
     * @return Response Mono object after retry processing
     */
    public Mono<R> execute(final Mono<R> response, final ServerWebExchange exchange, final Duration duration, final int retryTimes) {
        boolean failover = RetryEnum.FAILOVER.getName().equals(exchange.getAttribute(Constants.RETRY_STRATEGY));
        RetryBackoffSpec retrySpec = initDefaultBackoff(exchange, retryTimes, failover);
        Mono<R> retriedResponse = failover
                ? new DefaultRetryStrategy<>(httpClientPlugin, servingAttempt).executeFailover(response, exchange, duration, retrySpec)
                : RetryTimeoutUtils.checkCurrentReadiness(response, exchange).retryWhen(retrySpec);
        return RetryTimeoutUtils.limitSequence(retriedResponse, exchange, duration, retryTimes, Duration.ofSeconds(5))
                .doOnError(e -> LOG.error(e.getMessage(), e));
    }

    private RetryBackoffSpec initDefaultBackoff(final ServerWebExchange exchange, final int retryTimes, final boolean failover) {
        return Retry.backoff(retryTimes, Duration.ofMillis(500))
                .maxBackoff(Duration.ofSeconds(5))
                .filter(throwable -> HttpMethod.GET.equals(exchange.getRequest().getMethod())
                        && (isTransientFailure(throwable) || failover && throwable instanceof ShenyuUpstreamStatusException))
                // Add 50% random jitter to the delay time of each retry
                .jitter(0.5d)
                .onRetryExhaustedThrow((retrySpec, retrySignal) -> retrySignal.failure());
    }

    private boolean isTransientFailure(final Throwable throwable) {
        Throwable cause = throwable;
        while (Objects.nonNull(cause)) {
            if (cause instanceof TimeoutException
                    || cause instanceof ConnectTimeoutException
                    || cause instanceof ReadTimeoutException
                    || cause instanceof ConnectException
                    || cause instanceof SocketTimeoutException
                    || cause instanceof PrematureCloseException) {
                return true;
            }
            cause = cause.getCause();
        }
        return false;
    }
}

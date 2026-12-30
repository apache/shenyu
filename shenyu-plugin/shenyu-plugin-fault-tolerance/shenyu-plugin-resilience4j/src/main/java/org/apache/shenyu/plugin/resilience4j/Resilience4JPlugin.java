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

package org.apache.shenyu.plugin.resilience4j;

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.Resilience4JHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.UriUtils;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.resilience4j.build.Resilience4JBuilder;
import org.apache.shenyu.plugin.resilience4j.conf.Resilience4JConf;
import org.apache.shenyu.plugin.resilience4j.executor.CombinedExecutor;
import org.apache.shenyu.plugin.resilience4j.executor.Executor;
import org.apache.shenyu.plugin.resilience4j.executor.RateLimiterExecutor;
import org.apache.shenyu.plugin.resilience4j.handler.Resilience4JHandler;
import org.springframework.http.HttpStatus;
import org.springframework.http.HttpStatusCode;
import org.springframework.web.client.HttpStatusCodeException;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Consumer;
import java.util.function.Function;

/**
 * Resilience4J plugin.
 */
public class Resilience4JPlugin extends AbstractShenyuPlugin {

    private final CombinedExecutor combinedExecutor;

    private final RateLimiterExecutor ratelimiterExecutor;

    public Resilience4JPlugin(final CombinedExecutor combinedExecutor,
                              final RateLimiterExecutor ratelimiterExecutor) {
        this.combinedExecutor = combinedExecutor;
        this.ratelimiterExecutor = ratelimiterExecutor;
    }

    @Override
    protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain, final SelectorData selector, final RuleData rule) {
        final ShenyuContext shenyuContext = exchange.getAttribute(Constants.CONTEXT);
        Objects.requireNonNull(shenyuContext);
        String key = CacheKeyUtils.INST.getKey(rule);
        Mono<Void> upstream = chain.execute(exchange);
        // the executors register the limiter and breaker of the key while they assemble the Mono. Doing that inside
        // computeIfPresent makes it atomic with Resilience4JHandler, which evicts and replaces handles of the same key
        // through compute: a request registers entries only for the current handle, never for one removed or replaced
        // in between, and an eviction after the registration resets what was registered
        AtomicReference<Mono<Void>> protectedUpstream = new AtomicReference<>();
        Resilience4JHandler.CACHED_HANDLE.get().getAllCache().computeIfPresent(key, (cachedKey, handle) -> {
            protectedUpstream.set(protect(exchange, upstream, cachedKey, handle));
            return handle;
        });
        return Objects.isNull(protectedUpstream.get()) ? upstream : protectedUpstream.get();
    }

    private Mono<Void> protect(final ServerWebExchange exchange, final Mono<Void> upstream, final String key, final Resilience4JHandle handle) {
        // build from the cached handle: the default rule of a non-continued selector carries no handle JSON
        Resilience4JConf conf = Resilience4JBuilder.build(key, handle);
        if (handle.getCircuitEnable() == 1) {
            return combined(exchange, upstream, conf);
        }
        return rateLimiter(exchange, upstream, conf);
    }

    private Mono<Void> rateLimiter(final ServerWebExchange exchange, final Mono<Void> upstream, final Resilience4JConf conf) {
        return ratelimiterExecutor.run(
                upstream, fallback(ratelimiterExecutor, exchange, null), conf)
                .onErrorResume(throwable -> ratelimiterExecutor.withoutFallback(exchange, throwable));
    }

    private Mono<Void> combined(final ServerWebExchange exchange, final Mono<Void> upstream, final Resilience4JConf conf) {
        return combinedExecutor.run(
                upstream.doOnSuccess(v -> {
                    HttpStatusCode status = exchange.getResponse().getStatusCode();
                    if (Objects.isNull(status) || !status.is2xxSuccessful()) {
                        exchange.getResponse().setStatusCode(null);
                        throw new CircuitBreakerStatusCodeException(Objects.isNull(status) ? HttpStatus.INTERNAL_SERVER_ERROR : status);
                    }
                }), fallback(combinedExecutor, exchange, conf.getFallBackUri()), conf);
    }

    private Function<Throwable, Mono<Void>> fallback(final Executor executor,
                                                     final ServerWebExchange exchange, final String uri) {
        return throwable -> executor.fallback(exchange, UriUtils.createUri(uri), throwable).doFinally(monoV -> {
            final Consumer<HttpStatusCode> consumer = exchange.getAttribute(Constants.METRICS_RESILIENCE4J);
            Optional.ofNullable(consumer).ifPresent(c -> c.accept(observedStatus(exchange, throwable)));
        });
    }

    /**
     * The status the METRICS_RESILIENCE4J callback observes for a failed request.
     * {@link #combined} clears the response status before throwing, so fall back to the
     * status carried by the thrown {@link HttpStatusCodeException} when the response has none.
     *
     * @param exchange the exchange
     * @param throwable the failure that triggered the fallback
     * @return the observed status, or null when unknown
     */
    private static HttpStatusCode observedStatus(final ServerWebExchange exchange, final Throwable throwable) {
        HttpStatusCode status = exchange.getResponse().getStatusCode();
        if (Objects.isNull(status) && throwable instanceof HttpStatusCodeException) {
            return ((HttpStatusCodeException) throwable).getStatusCode();
        }
        return status;
    }

    @Override
    public int getOrder() {
        return PluginEnum.RESILIENCE4J.getCode();
    }

    @Override
    public String named() {
        return PluginEnum.RESILIENCE4J.getName();
    }

    public static class CircuitBreakerStatusCodeException extends HttpStatusCodeException {

        public CircuitBreakerStatusCodeException(final HttpStatusCode statusCode) {
            super(statusCode);
        }
    }
}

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

package org.apache.shenyu.plugin.cache;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.impl.CacheRuleHandle;
import org.apache.shenyu.common.dto.convert.selector.CacheUpstream;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
import org.apache.shenyu.plugin.base.lifecycle.SharedResourcePool.Lease;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.base.utils.ResponseCachePolicy;
import org.apache.shenyu.plugin.cache.cache.ApplicationConfigCache;
import org.apache.shenyu.plugin.cache.cache.ResponseSingleFlight;
import org.apache.shenyu.plugin.cache.handler.CachePluginDataHandler;
import org.apache.shenyu.plugin.cache.utils.CacheUtils;
import org.reactivestreams.Publisher;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.server.reactive.ServerHttpRequestDecorator;
import org.springframework.http.server.reactive.ServerHttpResponseDecorator;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.scheduler.Schedulers;
import reactor.util.annotation.NonNull;
import reactor.util.context.Context;

import java.time.Duration;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Caches responses only for bodyless GET requests.
 */
public class CachePlugin extends AbstractShenyuPlugin {

    private static final Logger LOG = LoggerFactory.getLogger(CachePlugin.class);

    private static final long WARN_INTERVAL_NANOS = TimeUnit.MINUTES.toNanos(1);

    private final ConcurrentMap<String, Long> lastReadWarnings = new ConcurrentHashMap<>();

    private final CacheResourceLeases resourceLeases;

    public CachePlugin() {
        this(CacheResourceLeases.defaultInstance());
    }

    public CachePlugin(final CacheResourceLeases resourceLeases) {
        this.resourceLeases = resourceLeases;
    }

    @Override
    public Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain,
                                final SelectorData selector, final RuleData rule) {
        if (Boolean.TRUE.equals(exchange.getAttribute(ResponseCachePolicy.BYPASS_ATTRIBUTE)) || ResponseCachePolicy.requiresOrigin(exchange.getRequest())) {
            return chain.execute(exchange);
        }
        final CacheRuleHandle cacheRuleHandle = buildRuleHandle(rule);
        if (Objects.isNull(cacheRuleHandle)) {
            return chain.execute(exchange);
        }
        return exchange.getRequest().getBody().switchOnFirst((signal, body) -> {
            if (signal.isOnError()) {
                return Mono.error(Objects.requireNonNull(signal.getThrowable()));
            }
            if (signal.hasValue()) {
                ServerHttpRequestDecorator request = new ServerHttpRequestDecorator(exchange.getRequest()) {
                    @Override
                    @NonNull
                    public Flux<DataBuffer> getBody() {
                        return body;
                    }
                };
                return Mono.defer(() -> chain.execute(exchange.mutate().request(request).build()));
            }
            return executeCache(exchange, chain, selector, cacheRuleHandle, rule.getId());
        }).doOnDiscard(DataBuffer.class, DataBufferUtils::release).then();
    }

    private Mono<Void> executeCache(final ServerWebExchange exchange, final ShenyuPluginChain chain,
                                   final SelectorData selector, final CacheRuleHandle cacheRuleHandle, final String ruleId) {
        CacheUpstream cacheUpstream = GsonUtils.getInstance().fromJson(selector.getHandle(), CacheUpstream.class);
        final String selectorId = selector.getId();
        final String responseKey = CacheUtils.responseKey(exchange, selectorId, ruleId);
        String owner = resourceLeases.selectedOwner(cacheUpstream);
        if (Objects.nonNull(owner)) {
            return resourceLeases.use(owner, selector.getNamespaceId(),
                    lease -> lookup(exchange, chain, new CacheRequest(selectorId, responseKey, cacheRuleHandle, lease.resource().cache(), lease, true)),
                    () -> chain.execute(exchange));
        }
        ICache cache = getCache(selectorId, cacheUpstream);
        return lookup(exchange, chain, new CacheRequest(selectorId, responseKey, cacheRuleHandle, cache, null, true));
    }

    private Mono<Void> lookup(final ServerWebExchange exchange, final ShenyuPluginChain chain, final CacheRequest request) {
        if (Objects.isNull(request.cache())) {
            return fillCache(exchange, chain, request);
        }
        final Duration readTimeout = CacheUtils.getReadTimeout();
        return Mono.defer(() -> request.cache().getData(request.key()))
                // a client without a connection keeps the read queued, it must not keep the exchange and its response as well
                .contextWrite(ignored -> Context.empty())
                .onTerminateDetach()
                // a Redis client that lost its connection reports an error only after a minute
                .timeout(readTimeout)
                .map(packet -> new Lookup(CachedResponse.decode(packet), request))
                .defaultIfEmpty(new Lookup(Optional.empty(), request))
                .onErrorResume(error -> {
                    // the upstream can still answer when the cache backend cannot
                    logReadFailure(request.selectorId(), readTimeout, error);
                    return Mono.just(new Lookup(Optional.empty(), request.withoutStore()));
                })
                .flatMap(found -> found.response().filter(cached -> cached.matches(exchange.getRequest()))
                        .map(cached -> cached.writeTo(exchange.getResponse()))
                        .orElseGet(() -> fillCache(exchange, chain, found.request())));
    }

    private void logReadFailure(final String selectorId, final Duration readTimeout, final Throwable error) {
        if (claimReadWarning(selectorId)) {
            LOG.warn("Failed to read the response cache of selector {} (readTimeoutMillis={}), calling the upstream instead. Repeats within a minute are logged at debug level: {}",
                    selectorId, readTimeout.toMillis(), error.toString());
        } else {
            LOG.debug("Failed to read the response cache of selector {} (readTimeoutMillis={}), calling the upstream instead: {}", selectorId, readTimeout.toMillis(), error.toString());
        }
    }

    private boolean claimReadWarning(final String selectorId) {
        final long now = System.nanoTime();
        final Long last = lastReadWarnings.putIfAbsent(selectorId, now);
        final boolean claimed = Objects.isNull(last) || now - last >= WARN_INTERVAL_NANOS && lastReadWarnings.replace(selectorId, last, now);
        if (claimed) {
            // the other selectors may have been deleted in the meantime
            lastReadWarnings.values().removeIf(other -> now - other >= WARN_INTERVAL_NANOS);
        }
        return claimed;
    }

    private Mono<Void> fillCache(final ServerWebExchange exchange, final ShenyuPluginChain chain, final CacheRequest request) {
        final ResponseSingleFlight singleFlight = request.singleFlight();
        final Optional<ResponseSingleFlight.Fill> owned = singleFlight.lead(request.key(), request.cache());
        if (owned.isEmpty()) {
            final Optional<Mono<Optional<byte[]>>> followed = singleFlight.follow(request.key(), request.cache());
            if (followed.isPresent()) {
                return followed.get().flatMap(packet -> packet
                        .flatMap(CachedResponse::decode)
                        .filter(response -> response.matches(exchange.getRequest()))
                        .map(response -> response.writeTo(exchange.getResponse()))
                        .orElseGet(() -> forward(exchange, chain, request, null)));
            }
        }
        final ResponseSingleFlight.Fill fill = owned.orElse(null);
        final Mono<Void> forward = forward(exchange, chain, request, fill);
        return Objects.isNull(fill) ? forward : forward.doFinally(ignored -> fill.release());
    }

    private Mono<Void> forward(final ServerWebExchange exchange, final ShenyuPluginChain chain,
                               final CacheRequest request, final ResponseSingleFlight.Fill fill) {
        return chain.execute(exchange.mutate().response(new CacheHttpResponse(exchange, request, fill)).build());
    }

    /**
     * get and init ICache.
     *
     * @param selectorId selectorId
     * @param cacheUpstream cacheUpstream
     * @return ICache
     */
    private ICache getCache(final String selectorId, final CacheUpstream cacheUpstream) {
        if (Objects.isNull(cacheUpstream) || StringUtils.isBlank(cacheUpstream.getUrl())) {
            return CacheUtils.getCache();
        }
        ICache cache = ApplicationConfigCache.getInstance().get(selectorId);
        if (Objects.isNull(cache)) {
            cache = ApplicationConfigCache.getInstance().init(selectorId, cacheUpstream);
        }
        return cache;
    }

    @Override
    public int getOrder() {
        return PluginEnum.CACHE.getCode();
    }

    @Override
    public String named() {
        return PluginEnum.CACHE.getName();
    }
    
    private CacheRuleHandle buildRuleHandle(final RuleData rule) {
        return CachePluginDataHandler.CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(rule));
    }

    private static ICache currentCache(final String selectorId) {
        ICache selector = Objects.isNull(selectorId) ? null : ApplicationConfigCache.getInstance().get(selectorId);
        return Objects.isNull(selector) ? CacheUtils.getCache() : selector;
    }

    private record Lookup(Optional<CachedResponse> response, CacheRequest request) {
    }

    private record CacheRequest(String selectorId, String key, CacheRuleHandle rule, ICache cache, Lease<CacheResourceLeases.Backend> lease, boolean storable) {

        CacheRequest withoutStore() {
            return new CacheRequest(selectorId, key, rule, cache, lease, false);
        }

        ResponseSingleFlight singleFlight() {
            return Objects.isNull(lease) ? CacheUtils.getSingleFlight() : lease.resource().singleFlight();
        }

        Mono<Boolean> store(final byte[] packet) {
            if (!storable) {
                // A client without a connection keeps every response it is asked to store until it reconnects.
                return Mono.empty();
            }
            if (Objects.nonNull(lease)) {
                // Subscribe the child before the response releases its lease. Only the Redis work
                // moves to the worker, so a queued fill is still charged to its original generation.
                return lease.useChild(backend -> Mono.defer(() -> backend.cache().cacheData(key, packet, rule.getTimeoutSeconds()))
                        .subscribeOn(Schedulers.boundedElastic())).singleOrEmpty();
            }
            // Only the backend that missed may receive this response. A replacement may already hold a newer value.
            if (Objects.isNull(cache) || cache != currentCache(selectorId)) {
                return Mono.empty();
            }
            return cache.cacheData(key, packet, rule.getTimeoutSeconds()).subscribeOn(Schedulers.boundedElastic());
        }
    }

    static class CacheHttpResponse extends ServerHttpResponseDecorator {

        private final ServerWebExchange exchange;

        private final CacheRequest request;

        private final ResponseSingleFlight.Fill fill;

        CacheHttpResponse(final ServerWebExchange exchange,
                          final CacheRuleHandle cacheRuleHandle,
                          final String selectorId, final String responseKey) {
            this(exchange, new CacheRequest(selectorId, responseKey, cacheRuleHandle, currentCache(selectorId), null, true), null);
        }

        CacheHttpResponse(final ServerWebExchange exchange, final CacheRequest request, final ResponseSingleFlight.Fill fill) {
            super(exchange.getResponse());
            this.exchange = exchange;
            this.request = request;
            this.fill = fill;
        }

        @Override
        @NonNull
        public Mono<Void> writeWith(@NonNull final Publisher<? extends DataBuffer> body) {
            return DataBufferUtils.join(body).map(dataBuffer -> {
                byte[] bytes = new byte[dataBuffer.readableByteCount()];
                try {
                    dataBuffer.read(bytes);
                } finally {
                    DataBufferUtils.release(dataBuffer);
                }
                return bytes;
            }).defaultIfEmpty(new byte[0]).flatMap(this::writeBody);
        }

        @Override
        @NonNull
        public Mono<Void> setComplete() {
            return writeBody(new byte[0]);
        }

        private Mono<Void> writeBody(final byte[] bytes) {
            return Mono.defer(() -> {
                if (isCommitted()) {
                    return Mono.empty();
                }
                boolean noBody = HttpStatus.NO_CONTENT.equals(getStatusCode()) || HttpStatus.NOT_MODIFIED.equals(getStatusCode());
                byte[] body = noBody ? new byte[0] : bytes;
                getHeaders().remove(HttpHeaders.TRANSFER_ENCODING);
                if (noBody) {
                    getHeaders().remove(HttpHeaders.CONTENT_LENGTH);
                } else {
                    getHeaders().setContentLength(body.length);
                }
                AtomicReference<Optional<CachedResponse>> captured = new AtomicReference<>(Optional.empty());
                getDelegate().beforeCommit(() -> {
                    try {
                        captured.set(CachedResponse.capture(exchange.getRequest(), getDelegate(), body));
                    } catch (RuntimeException ex) {
                        LOG.warn("Failed to capture response cache metadata", ex);
                    }
                    return Mono.empty();
                });
                Mono<Void> write = body.length == 0 ? super.setComplete() : super.writeWith(Mono.just(bufferFactory().wrap(body)));
                return write.doOnSuccess(ignored -> publish(captured.get()));
            });
        }

        /**
         * Store the captured response and hand the same bytes to the requests waiting on this fill.
         *
         * @param response the captured response, empty when this response cannot be reused
         */
        private void publish(final Optional<CachedResponse> response) {
            if (response.isEmpty()) {
                releaseFill();
                return;
            }
            final byte[] packet = response.get().encode();
            if (Objects.nonNull(fill)) {
                // Claim the fill first, so a leader released after the fill timeout does not store and
                // overwrite a fresher entry a newer fill already cached, although its own caller still
                // gets this response. Complete the cache write before notifying followers: with an
                // asynchronous backend the write is still in flight after it is scheduled, and a
                // follower that cannot replay this packet fills the key itself and caches a fresher
                // entry, which this leader's late store must not overwrite afterwards.
                fill.complete(Optional.of(packet), () -> storeCache(packet));
                return;
            }
            storeCache(packet).subscribe();
        }

        private void releaseFill() {
            if (Objects.nonNull(fill)) {
                fill.release();
            }
        }

        private Mono<Boolean> storeCache(final byte[] packet) {
            // Subscribe on the caller thread so a claimed fill acquires its child lease before
            // the request releases its own. CacheRequest schedules the backend work.
            return Mono.defer(() -> request.store(packet))
                    .onErrorResume(error -> {
                        LOG.warn("Failed to store response cache entry");
                        return Mono.just(Boolean.FALSE);
                    });
        }
    }
}

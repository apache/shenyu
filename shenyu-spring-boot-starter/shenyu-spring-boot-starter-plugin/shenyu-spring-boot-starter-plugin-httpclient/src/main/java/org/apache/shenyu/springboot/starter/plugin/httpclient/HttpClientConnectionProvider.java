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

package org.apache.shenyu.springboot.starter.plugin.httpclient;

import io.netty.resolver.AddressResolverGroup;
import org.apache.shenyu.common.metrics.HttpClientPoolAutoscalingMetrics;
import org.apache.shenyu.common.metrics.HttpClientPoolAutoscalingMetrics.Outcome;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;
import reactor.core.publisher.Sinks;
import reactor.netty.Connection;
import reactor.netty.ConnectionObserver;
import reactor.netty.http.client.HttpClientInfos;
import reactor.netty.http.client.HttpClientState;
import reactor.netty.resources.ConnectionProvider;
import reactor.netty.transport.TransportConfig;
import reactor.util.context.Context;

import java.net.SocketAddress;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.CancellationException;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.Supplier;

/**
 * Connect HTTP request cancellation to pending acquisitions, independently of metrics enablement.
 * Delegation matches the Reactor Netty 1.1.20 ConnectionProvider API; re-check forwarded methods on upgrades.
 */
final class HttpClientConnectionProvider implements ConnectionProvider {

    private static final Object CANCELLATION = new Object();

    private static final Object ACQUIRE_RECORDED = new Object();

    private static final int MAX_CAUSE_DEPTH = 16;

    // Reactor Netty shades io.projectreactor.netty:reactor-netty-core's reactor-pool dependency internally,
    // and ShenYu does not declare reactor-pool directly, so match both shaded and unshaded exception names.
    private static final String SHADED_PENDING_LIMIT_EXCEPTION =
            "reactor.netty.internal.shaded.reactor.pool.PoolAcquirePendingLimitException";

    private static final String UNSHADED_PENDING_LIMIT_EXCEPTION =
            "reactor.pool.PoolAcquirePendingLimitException";

    private final ConnectionProvider delegate;

    private final HttpClientPoolMetrics metrics;

    private final HttpClientPoolAutoscalingMetrics autoscalingMetrics;

    HttpClientConnectionProvider(final ConnectionProvider delegate, final boolean metricsEnabled) {
        this(delegate, metricsEnabled, createDefaultAutoscalingMetrics(delegate));
    }

    HttpClientConnectionProvider(final ConnectionProvider delegate,
                                 final boolean metricsEnabled,
                                 final HttpClientPoolAutoscalingMetrics autoscalingMetrics) {
        this.delegate = Objects.requireNonNull(delegate, "delegate must not be null");
        this.metrics = metricsEnabled ? new HttpClientPoolMetrics(delegate.name()) : null;
        this.autoscalingMetrics = autoscalingMetrics;
        if (Objects.nonNull(this.autoscalingMetrics)) {
            if (Objects.nonNull(this.metrics)) {
                this.autoscalingMetrics.setExternalPendingSupplier(this.metrics::pendingAcquires);
            }
            this.autoscalingMetrics.register();
        }
    }

    private static HttpClientPoolAutoscalingMetrics createDefaultAutoscalingMetrics(final ConnectionProvider delegate) {
        Objects.requireNonNull(delegate, "delegate must not be null");
        String poolName = delegate.name();
        if (Objects.isNull(poolName) || poolName.isBlank()) {
            return null;
        }
        return new HttpClientPoolAutoscalingMetrics(poolName, delegate.maxConnections(), -1);
    }

    static Mono<? extends Connection> propagateCancellation(final Mono<? extends Connection> connector) {
        return Mono.defer(() -> {
            Sinks.Empty<Void> cancellation = Sinks.empty();
            return connector.contextWrite(context -> context.put(CANCELLATION, cancellation.asMono()))
                    .doOnCancel(cancellation::tryEmitEmpty);
        });
    }

    Mono<? extends Connection> observeConnect(final Mono<? extends Connection> connector) {
        if (Objects.isNull(autoscalingMetrics)) {
            return propagateCancellation(connector);
        }
        return Mono.defer(() -> {
            Sinks.Empty<Void> cancellation = Sinks.empty();
            AtomicBoolean acquireRecorded = new AtomicBoolean(false);
            return connector
                    .contextWrite(context -> Context.of(context)
                            .put(CANCELLATION, cancellation.asMono())
                            .put(ACQUIRE_RECORDED, acquireRecorded))
                    .doOnCancel(cancellation::tryEmitEmpty)
                    // Reactor Netty emits CONFIGURED / STREAM_CONFIGURED once the stream/connection is acquired;
                    // failures or cancellations before that boundary are recorded below, while later response
                    // completion acts only as a fallback when no state-change signal occurred.
                    .doOnNext(ignored -> finishOnce(acquireRecorded, Outcome.SUCCESS))
                    .doOnError(cause -> finishOnce(acquireRecorded, classifyOutcome(cause)))
                    .doFinally(signalType -> {
                        if (signalType == SignalType.CANCEL) {
                            finishOnce(acquireRecorded, Outcome.CANCELLED);
                        }
                    });
        });
    }

    void onConnectionStateChange(final Connection connection, final ConnectionObserver.State state) {
        if (Objects.isNull(autoscalingMetrics)) {
            return;
        }
        if (state != ConnectionObserver.State.CONFIGURED && state != HttpClientState.STREAM_CONFIGURED) {
            return;
        }
        if (connection instanceof HttpClientInfos infos) {
            AtomicBoolean recorded = infos.currentContextView().getOrDefault(ACQUIRE_RECORDED, null);
            if (Objects.nonNull(recorded)) {
                finishOnce(recorded, Outcome.SUCCESS);
            }
        }
    }

    @Override
    public Mono<? extends Connection> acquire(final TransportConfig config, final ConnectionObserver observer,
                                              final Supplier<? extends SocketAddress> remoteAddress, final AddressResolverGroup<?> resolver) {
        return Mono.deferContextual(context -> {
            Mono<? extends Connection> pending = delegate.acquire(config, observer, remoteAddress, resolver);
            if (Objects.nonNull(autoscalingMetrics)) {
                AtomicBoolean contextRecorded = context.getOrDefault(ACQUIRE_RECORDED, null);
                pending = observeAutoscaling(pending, contextRecorded);
            }
            if (Objects.nonNull(metrics)) {
                pending = metrics.observe(pending);
            }
            return context.hasKey(CANCELLATION)
                    ? pending.takeUntilOther(context.<Mono<Void>>get(CANCELLATION))
                            .switchIfEmpty(Mono.error(new CancellationException("HTTP connection acquisition cancelled")))
                    : pending;
        });
    }

    private Mono<? extends Connection> observeAutoscaling(final Mono<? extends Connection> acquisition,
                                                          final AtomicBoolean contextRecorded) {
        if (Objects.nonNull(contextRecorded)) {
            // When observeConnect owns the lifecycle, defer SUCCESS until CONFIGURED / STREAM_CONFIGURED
            // so initial HTTP/2 stream-open failures after physical connection borrow are still captured,
            // and ignore downstream cancels arriving after a connection was already delivered.
            return Mono.defer(() -> {
                AtomicBoolean connectionDelivered = new AtomicBoolean(false);
                return acquisition
                        .doOnNext(ignored -> connectionDelivered.set(true))
                        .doOnError(cause -> finishOnce(contextRecorded, classifyOutcome(cause)))
                        .doOnCancel(() -> {
                            if (!connectionDelivered.get()) {
                                finishOnce(contextRecorded, Outcome.CANCELLED);
                            }
                        });
            });
        }
        return Mono.defer(() -> {
            AtomicBoolean recorded = new AtomicBoolean(false);
            return acquisition
                    .doOnNext(connection -> finishOnce(recorded, Outcome.SUCCESS))
                    .doOnError(cause -> finishOnce(recorded, classifyOutcome(cause)))
                    .doOnCancel(() -> finishOnce(recorded, Outcome.CANCELLED))
                    .doFinally(signalType -> finishOnce(recorded, Outcome.ERROR));
        });
    }

    private void finishOnce(final AtomicBoolean recorded, final Outcome outcome) {
        if (recorded.compareAndSet(false, true)) {
            autoscalingMetrics.recordOutcome(outcome);
        }
    }

    static Outcome classifyOutcome(final Throwable cause) {
        Throwable current = cause;
        int depth = 0;
        while (Objects.nonNull(current) && depth < MAX_CAUSE_DEPTH) {
            if (isPoolAcquirePendingLimit(current)) {
                return Outcome.REJECTED;
            }
            if (current instanceof TimeoutException) {
                return Outcome.TIMEOUT;
            }
            if (current instanceof CancellationException) {
                return Outcome.CANCELLED;
            }
            Throwable next = current.getCause();
            if (next == current) {
                break;
            }
            current = next;
            depth++;
        }
        return Outcome.ERROR;
    }

    private static boolean isPoolAcquirePendingLimit(final Throwable throwable) {
        for (Class<?> type = throwable.getClass(); Objects.nonNull(type); type = type.getSuperclass()) {
            String className = type.getName();
            if (SHADED_PENDING_LIMIT_EXCEPTION.equals(className) || UNSHADED_PENDING_LIMIT_EXCEPTION.equals(className)) {
                return true;
            }
        }
        return false;
    }

    @Override
    public void disposeWhen(final SocketAddress remoteAddress) {
        delegate.disposeWhen(remoteAddress);
    }

    @Override
    public void dispose() {
        delegate.dispose();
        unregisterResources();
    }

    @Override
    public Mono<Void> disposeLater() {
        return delegate.disposeLater().doOnSuccess(ignored -> unregisterResources());
    }

    private void unregisterResources() {
        if (Objects.nonNull(autoscalingMetrics)) {
            autoscalingMetrics.unregister();
        }
        if (Objects.nonNull(metrics)) {
            metrics.close();
        }
    }

    @Override
    public boolean isDisposed() {
        return delegate.isDisposed();
    }

    @Override
    public int maxConnections() {
        return delegate.maxConnections();
    }

    @Override
    public Map<SocketAddress, Integer> maxConnectionsPerHost() {
        return delegate.maxConnectionsPerHost();
    }

    @Override
    public Builder mutate() {
        // The delegate builder creates an unwrapped provider. Callers must re-wrap its result to
        // retain request cancellation propagation and acquisition metrics.
        return delegate.mutate();
    }

    @Override
    public String name() {
        return delegate.name();
    }
}

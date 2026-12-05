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

    private static final String SHADED_PENDING_LIMIT_EXCEPTION =
            "reactor.netty.internal.shaded.reactor.pool.PoolAcquirePendingLimitException";

    private static final String UNSHADED_PENDING_LIMIT_EXCEPTION =
            "reactor.pool.PoolAcquirePendingLimitException";

    private static final String SHADED_ACQUIRE_TIMEOUT_EXCEPTION =
            "reactor.netty.internal.shaded.reactor.pool.PoolAcquireTimeoutException";

    private static final String UNSHADED_ACQUIRE_TIMEOUT_EXCEPTION =
            "reactor.pool.PoolAcquireTimeoutException";

    private final ConnectionProvider delegate;

    private final HttpClientPoolMetrics metrics;

    private final HttpClientPoolAutoscalingMetrics autoscalingMetrics;

    HttpClientConnectionProvider(final ConnectionProvider delegate, final boolean metricsEnabled) {
        this(delegate, metricsEnabled, -1);
    }

    HttpClientConnectionProvider(final ConnectionProvider delegate,
                                 final boolean metricsEnabled,
                                 final int maxPendingAcquires) {
        this(delegate, metricsEnabled, Objects.nonNull(delegate.name())
                ? new HttpClientPoolAutoscalingMetrics(delegate.name(), delegate.maxConnections(), maxPendingAcquires)
                : null);
    }

    HttpClientConnectionProvider(final ConnectionProvider delegate,
                                 final boolean metricsEnabled,
                                 final HttpClientPoolAutoscalingMetrics autoscalingMetrics) {
        this.delegate = delegate;
        this.metrics = metricsEnabled ? new HttpClientPoolMetrics(delegate.name()) : null;
        this.autoscalingMetrics = autoscalingMetrics;
        if (Objects.nonNull(this.autoscalingMetrics)) {
            if (Objects.nonNull(this.metrics)) {
                this.autoscalingMetrics.setExternalPendingSupplier(this.metrics::pendingAcquires);
            }
            this.autoscalingMetrics.register();
        }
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
                    .doOnNext(ignored -> finishContextOnce(acquireRecorded, Outcome.SUCCESS))
                    .doOnError(cause -> recordConnectPoolFailure(cause, acquireRecorded))
                    .doFinally(signalType -> {
                        if (signalType == SignalType.CANCEL) {
                            finishContextOnce(acquireRecorded, Outcome.CANCELLED);
                        }
                    });
        });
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
        return Mono.defer(() -> {
            AtomicBoolean recorded = new AtomicBoolean(false);
            return acquisition
                    .doOnNext(connection -> finishOnce(recorded, contextRecorded, Outcome.SUCCESS))
                    .doOnError(cause -> finishOnce(recorded, contextRecorded, classifyOutcome(cause)))
                    .doOnCancel(() -> finishOnce(recorded, contextRecorded, Outcome.CANCELLED))
                    .doFinally(signalType -> finishOnce(recorded, contextRecorded, Outcome.ERROR));
        });
    }

    private void finishOnce(final AtomicBoolean recorded,
                            final AtomicBoolean contextRecorded,
                            final Outcome outcome) {
        if (recorded.compareAndSet(false, true)) {
            if (Objects.nonNull(contextRecorded)) {
                contextRecorded.set(true);
            }
            autoscalingMetrics.recordOutcome(outcome);
        }
    }

    private void finishContextOnce(final AtomicBoolean contextRecorded, final Outcome outcome) {
        if (contextRecorded.compareAndSet(false, true)) {
            autoscalingMetrics.recordOutcome(outcome);
        }
    }

    private void recordConnectPoolFailure(final Throwable cause, final AtomicBoolean contextRecorded) {
        Outcome poolFailure = classifyPoolFailure(cause);
        if (Objects.nonNull(poolFailure)) {
            finishContextOnce(contextRecorded, poolFailure);
        } else if (cause instanceof CancellationException) {
            finishContextOnce(contextRecorded, Outcome.CANCELLED);
        }
    }

    private static Outcome classifyPoolFailure(final Throwable cause) {
        Throwable current = cause;
        int depth = 0;
        while (Objects.nonNull(current) && depth < MAX_CAUSE_DEPTH) {
            if (isPoolAcquirePendingLimit(current)) {
                return Outcome.REJECTED;
            }
            if (isPoolAcquireTimeout(current)) {
                return Outcome.TIMEOUT;
            }
            Throwable next = current.getCause();
            if (next == current) {
                break;
            }
            current = next;
            depth++;
        }
        return null;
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
        return hasClassNameInHierarchy(throwable, SHADED_PENDING_LIMIT_EXCEPTION, UNSHADED_PENDING_LIMIT_EXCEPTION);
    }

    private static boolean isPoolAcquireTimeout(final Throwable throwable) {
        return hasClassNameInHierarchy(throwable, SHADED_ACQUIRE_TIMEOUT_EXCEPTION, UNSHADED_ACQUIRE_TIMEOUT_EXCEPTION);
    }

    private static boolean hasClassNameInHierarchy(final Throwable throwable,
                                                   final String shadedName,
                                                   final String unshadedName) {
        for (Class<?> type = throwable.getClass(); Objects.nonNull(type); type = type.getSuperclass()) {
            String className = type.getName();
            if (shadedName.equals(className) || unshadedName.equals(className)) {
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
        unregisterAutoscalingMetrics();
    }

    @Override
    public Mono<Void> disposeLater() {
        return delegate.disposeLater().doOnSuccess(ignored -> unregisterAutoscalingMetrics());
    }

    private void unregisterAutoscalingMetrics() {
        if (Objects.nonNull(autoscalingMetrics)) {
            autoscalingMetrics.unregister();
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

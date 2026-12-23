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

package org.apache.shenyu.plugin.base.utils;

import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.loadbalancer.spi.AdaptiveLoadBalancer;
import org.apache.shenyu.loadbalancer.spi.AdaptiveOutcome;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.springframework.http.HttpStatusCode;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.SignalType;

import java.util.Objects;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Consumer;

/**
 * Tracks which upstream attempt currently owns this request's inflight reservation.
 *
 * <p>An attempt owns a reservation exactly while it is the serving target. A failed
 * attempt releases only itself (identity CAS), a successful attempt hands ownership to
 * the final response lifetime, and a failover transfers ownership to the next target.
 * This keeps initial and retry attempts independently accountable (#8158).</p>
 */
public final class UpstreamAttemptOwner {

    /**
     * Exchange attribute containing the request's attempt owner.
     */
    public static final String ATTRIBUTE = UpstreamAttemptOwner.class.getName();

    private final AtomicReference<Attempt> current = new AtomicReference<>();

    private final AttemptReleaser releaser;

    /**
     * Create an owner for one request.
     *
     * @param releaser releases one attempt's reservation
     */
    public UpstreamAttemptOwner(final Consumer<Upstream> releaser) {
        this(toAttemptReleaser(releaser));
    }

    /**
     * Create an owner for one request with signal and attempt-latency awareness.
     *
     * @param releaser releases one attempt's reservation with terminal signal and elapsed millis
     */
    public UpstreamAttemptOwner(final AttemptReleaser releaser) {
        this.releaser = Objects.requireNonNull(releaser);
    }

    private static AttemptReleaser toAttemptReleaser(final Consumer<Upstream> releaser) {
        Objects.requireNonNull(releaser);
        return (serving, signalType, elapsedMillis, error) -> releaser.accept(serving);
    }

    /**
     * Get the upstream that currently owns the reservation.
     *
     * @return the current attempt, or null when no attempt is reserved
     */
    public Upstream current() {
        final Attempt serving = current.get();
        return Objects.nonNull(serving) ? serving.upstream() : null;
    }

    /**
     * Transfer ownership to a new attempt. A defensive previous value is released first.
     *
     * @param upstream the new attempt
     */
    public void move(final Upstream upstream) {
        if (Objects.isNull(upstream)) {
            return;
        }
        // Attempt timing is only load-bearing for adaptive owners; other algorithms ignore elapsedMillis.
        final Attempt previous = current.getAndSet(new Attempt(upstream, System.currentTimeMillis()));
        if (Objects.nonNull(previous) && previous.upstream() != upstream) {
            releaseAttempt(previous, SignalType.ON_ERROR, null);
        }
    }

    /**
     * Release the current attempt if one is reserved, assuming normal completion.
     */
    public void releaseCurrent() {
        releaseCurrent(SignalType.ON_COMPLETE, null);
    }

    /**
     * Release the current attempt if one is reserved, attributing the given completion signal.
     *
     * @param signalType the terminal signal observed for the current attempt
     */
    public void releaseCurrent(final SignalType signalType) {
        releaseCurrent(signalType, null);
    }

    /**
     * Release the current attempt if one is reserved, attributing the given signal and error.
     *
     * @param signalType the terminal signal observed for the current attempt
     * @param error the terminal error if any, used to spare gateway-local rejections from penalties
     */
    public void releaseCurrent(final SignalType signalType, final Throwable error) {
        final Attempt serving = current.getAndSet(null);
        if (Objects.nonNull(serving)) {
            releaseAttempt(serving, signalType, error);
        }
    }

    /**
     * Release a specific attempt only while it still owns the reservation.
     *
     * @param attempt the attempt that failed or was cancelled
     * @return true when this call released the attempt
     */
    public boolean release(final Upstream attempt) {
        return release(attempt, SignalType.ON_ERROR, null);
    }

    /**
     * Release a specific attempt only while it still owns the reservation, attributing the given signal.
     *
     * @param attempt the attempt that failed or was cancelled
     * @param signalType the terminal signal observed for the attempt
     * @return true when this call released the attempt
     */
    public boolean release(final Upstream attempt, final SignalType signalType) {
        return release(attempt, signalType, null);
    }

    /**
     * Release a specific attempt only while it still owns the reservation, attributing the given signal and error.
     *
     * @param attempt the attempt that failed or was cancelled
     * @param signalType the terminal signal observed for the attempt
     * @param error the terminal error if any, used to spare gateway-local rejections from penalties
     * @return true when this call released the attempt
     */
    public boolean release(final Upstream attempt, final SignalType signalType, final Throwable error) {
        if (Objects.isNull(attempt)) {
            return false;
        }
        final Attempt serving = current.get();
        if (Objects.nonNull(serving) && serving.upstream() == attempt && current.compareAndSet(serving, null)) {
            releaseAttempt(serving, signalType, error);
            return true;
        }
        return false;
    }

    /**
     * Release an adaptive load-balancer attempt and feed its classified outcome back into
     * {@link AdaptiveLoadBalancer}. Downstream cancellations release inflight without feedback.
     *
     * @param upstream the upstream that served the attempt
     * @param exchange the current server exchange
     * @param elapsedMillis the measured attempt latency in milliseconds
     * @param signalType the terminal signal observed for the attempt
     */
    public static void releaseAdaptive(final Upstream upstream, final ServerWebExchange exchange,
                                       final long elapsedMillis, final SignalType signalType) {
        releaseAdaptive(upstream, exchange, elapsedMillis, signalType, null);
    }

    /**
     * Release an adaptive load-balancer attempt and feed its classified outcome back into
     * {@link AdaptiveLoadBalancer}. Downstream cancellations and gateway-local rejections
     * release inflight without feedback so healthy upstreams are not penalized.
     *
     * @param upstream the upstream that served the attempt
     * @param exchange the current server exchange
     * @param elapsedMillis the measured attempt latency in milliseconds
     * @param signalType the terminal signal observed for the attempt
     * @param error the terminal error if any
     */
    public static void releaseAdaptive(final Upstream upstream, final ServerWebExchange exchange,
                                       final long elapsedMillis, final SignalType signalType,
                                       final Throwable error) {
        upstream.getInflight().decrementAndGet();
        if (SignalType.CANCEL.equals(signalType)
                || (SignalType.ON_ERROR.equals(signalType) && UpstreamCircuitBreaker.isLocalReject(error))) {
            return;
        }
        AdaptiveLoadBalancer.feedback(upstream, elapsedMillis, classifyAdaptiveOutcome(exchange, signalType));
    }

    private static AdaptiveOutcome classifyAdaptiveOutcome(final ServerWebExchange exchange,
                                                           final SignalType signalType) {
        if (SignalType.ON_ERROR.equals(signalType)) {
            return AdaptiveOutcome.TRANSPORT_ERROR;
        }
        final HttpStatusCode status = exchange.getResponse().getStatusCode();
        if (Objects.isNull(status)) {
            return AdaptiveOutcome.SUCCESS;
        }
        if (status.is5xxServerError()) {
            return AdaptiveOutcome.SERVER_ERROR;
        }
        if (status.is4xxClientError()) {
            return AdaptiveOutcome.CLIENT_ERROR;
        }
        return AdaptiveOutcome.SUCCESS;
    }

    private void releaseAttempt(final Attempt attempt, final SignalType signalType, final Throwable error) {
        final long elapsedMillis = Math.max(0L, System.currentTimeMillis() - attempt.startMillis());
        releaser.release(attempt.upstream(), Objects.nonNull(signalType) ? signalType : SignalType.ON_ERROR, elapsedMillis, error);
    }

    /**
     * Callback invoked when an upstream attempt releases its reservation.
     */
    @FunctionalInterface
    public interface AttemptReleaser {

        /**
         * Release one attempt's reservation.
         *
         * @param upstream the upstream that served the attempt
         * @param signalType the terminal signal observed for the attempt
         * @param elapsedMillis elapsed attempt duration in milliseconds
         * @param error the terminal error if any
         */
        void release(Upstream upstream, SignalType signalType, long elapsedMillis, Throwable error);
    }

    private record Attempt(Upstream upstream, long startMillis) {
    }
}

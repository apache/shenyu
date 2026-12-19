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

package org.apache.shenyu.plugin.base.circuitbreaker;

import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.base.concurrency.AdaptiveConcurrencyRejectedException;
import reactor.core.publisher.Mono;
import reactor.core.publisher.SignalType;

import java.util.Collections;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.function.BooleanSupplier;
import java.util.function.Supplier;
import java.util.stream.Collectors;

/**
 * A lightweight built-in circuit breaker for divide/http proxy upstreams.
 *
 * <p>State is tracked per selector-upstream pair. When an upstream accumulates
 * {@code failureThreshold} consecutive failures, its breaker opens and further
 * requests fail fast without sending any traffic to the upstream. After
 * {@code halfOpenWaitMillis} the breaker allows a single half-open probe
 * request; if the probe succeeds the breaker closes again, otherwise it
 * opens for another wait window.
 *
 * <p>This breaker is enabled by default and is fully independent from the
 * optional resilience4j plugin: when no failure occurs it only performs a few
 * map lookups, so the overhead on the happy path is negligible.
 */
public final class UpstreamCircuitBreaker {

    /**
     * Exchange attribute carrying the Divide breaker's instance into HTTP failover.
     */
    public static final String ATTRIBUTE = "shenyu.upstreamCircuitBreaker";

    /**
     * Exchange attribute marking an exclusive, single-attempt recovery probe.
     */
    public static final String HALF_OPEN_PROBE = "shenyu.upstreamCircuitBreaker.halfOpenProbe";

    /**
     * Whether the primary failure was a local rejection, present only after a primary error during failover.
     */
    public static final String INITIAL_FAILOVER_LOCAL_REJECTION = "shenyu.upstreamCircuitBreaker.initialFailoverLocalRejection";

    /**
     * The default number of consecutive failures before the breaker opens.
     */
    public static final int DEFAULT_FAILURE_THRESHOLD = 3;

    /**
     * The default wait time in milliseconds before a half-open probe is allowed.
     */
    public static final long DEFAULT_HALF_OPEN_WAIT_MILLIS = 10000L;

    private static final UpstreamCircuitBreaker INSTANCE =
            new UpstreamCircuitBreaker(DEFAULT_FAILURE_THRESHOLD, DEFAULT_HALF_OPEN_WAIT_MILLIS);

    private final int failureThreshold;

    private final long halfOpenWaitMillis;

    private final ConcurrentMap<String, CircuitBreakerState> breakers;

    private UpstreamCircuitBreaker(final int failureThreshold, final long halfOpenWaitMillis) {
        this.failureThreshold = failureThreshold;
        this.halfOpenWaitMillis = halfOpenWaitMillis;
        this.breakers = new ConcurrentHashMap<>(16);
    }

    /**
     * Get the default breaker used when no gateway-scoped instance is supplied.
     *
     * @return the shared {@link UpstreamCircuitBreaker} instance
     */
    public static UpstreamCircuitBreaker getInstance() {
        return INSTANCE;
    }

    /**
     * Create a breaker with custom thresholds.
     *
     * @param failureThreshold consecutive failures required to open the breaker
     * @param halfOpenWaitMillis wait time in milliseconds before a half-open probe is allowed
     * @return a new {@link UpstreamCircuitBreaker} instance
     */
    public static UpstreamCircuitBreaker create(final int failureThreshold, final long halfOpenWaitMillis) {
        return new UpstreamCircuitBreaker(failureThreshold, halfOpenWaitMillis);
    }

    /**
     * Build the breaker key for the given selector and upstream.
     *
     * @param selectorId the selector id the upstream belongs to
     * @param upstream the upstream
     * @return the breaker key
     */
    public static String buildKey(final String selectorId, final Upstream upstream) {
        return upstream.buildSelectorKey(selectorId);
    }

    /**
     * Whether a request to the given upstream is currently allowed.
     *
     * <p>Only CLOSED breakers allow ordinary requests. Recovery traffic must
     * acquire a probe and record its outcome through that probe.
     *
     * @param key the breaker key
     * @return true if a request may be sent to the upstream
     */
    public boolean isRequestAllowed(final String key) {
        CircuitBreakerState state = this.breakers.get(key);
        if (Objects.isNull(state)) {
            return true;
        }
        return state.isRequestAllowed();
    }

    /**
     * Atomically move an open breaker past its wait window into the half-open
     * state and grant a single probe request.
     *
     * @param key the breaker key
     * @return true if the caller is granted the probe request
     */
    public boolean tryAcquireHalfOpenProbe(final String key) {
        CircuitBreakerState state = this.breakers.get(key);
        if (Objects.isNull(state)) {
            return false;
        }
        return state.tryAcquireHalfOpen();
    }

    /**
     * Acquire an exclusive recovery probe tied to this state incarnation.
     *
     * @param key the breaker key
     * @return the acquired probe, or null when unavailable
     */
    public HalfOpenProbe acquireHalfOpenProbe(final String key) {
        CircuitBreakerState state = breakers.get(key);
        if (Objects.isNull(state)) {
            return null;
        }
        synchronized (state) {
            return state.tryAcquireHalfOpen() ? new HalfOpenProbe(key, state, state.generation) : null;
        }
    }

    /**
     * Record a successful request, closing the breaker and clearing failures.
     *
     * @param key the breaker key
     */
    public void recordSuccess(final String key) {
        CircuitBreakerState state = this.breakers.get(key);
        if (Objects.nonNull(state)) {
            state.recordSuccess();
        }
    }

    /**
     * Record a failed request; the breaker opens once the consecutive failure
     * threshold is reached or a half-open probe fails.
     *
     * @param key the breaker key
     */
    public void recordFailure(final String key) {
        this.breakers.computeIfAbsent(key, k -> new CircuitBreakerState(this.failureThreshold, this.halfOpenWaitMillis))
                .recordFailure();
    }

    /**
     * Re-open a breaker when its acquired half-open probe is cancelled.
     *
     * @param key the breaker key
     */
    public void recordProbeCancellation(final String key) {
        CircuitBreakerState state = this.breakers.get(key);
        if (Objects.nonNull(state)) {
            state.recordProbeCancellation();
        }
    }

    /**
     * Whether the breaker currently blocks requests for the given key.
     *
     * @param key the breaker key
     * @return true if ordinary requests are blocked
     */
    public boolean isBlocking(final String key) {
        CircuitBreakerState state = this.breakers.get(key);
        if (Objects.isNull(state)) {
            return false;
        }
        return state.isBlocking();
    }

    /**
     * Inspect ordinary admission and recovery without claiming a recovery probe.
     * @param key the existing selector and upstream key
     * @return the gateway-local phase and the remaining open wait in milliseconds
     */
    public Admission inspectAdmission(final String key) {
        CircuitBreakerState state = breakers.get(key);
        return Objects.isNull(state) ? Admission.ALLOWED : state.inspectAdmission();
    }

    /**
     * Remove the state for the given key, mainly for testing.
     *
     * @param key the breaker key
     */
    public void reset(final String key) {
        this.breakers.remove(key);
    }

    /**
     * Remove every breaker state owned by the given selector.
     *
     * <p>The selector id is the first segment of {@link #buildKey(String, Upstream)}, so
     * a selector deletion retires only its own state. Selector ids are generated
     * identifiers and are not expected to contain the {@code ':'} separator.
     *
     * @param selectorId the selector whose upstream state should be retired
     */
    public void resetSelector(final String selectorId) {
        if (Objects.isNull(selectorId)) {
            return;
        }
        String prefix = selectorId + ":";
        this.breakers.keySet().removeIf(key -> key.startsWith(prefix));
    }

    /**
     * Evict breaker state for upstreams of {@code selectorId} that are absent from {@code activeUpstreams}.
     *
     * @param selectorId selector identifier
     * @param activeUpstreams current active upstreams for the selector (empty or null evicts all for the selector)
     */
    public void evictRemoved(final String selectorId, final List<Upstream> activeUpstreams) {
        if (Objects.isNull(selectorId) || selectorId.isEmpty() || this.breakers.isEmpty()) {
            return;
        }
        String prefix = selectorId + ":";
        Set<String> activeKeys = Objects.isNull(activeUpstreams) || activeUpstreams.isEmpty()
                ? Collections.emptySet()
                : activeUpstreams.stream()
                        .filter(Objects::nonNull)
                        .map(upstream -> buildKey(selectorId, upstream))
                        .collect(Collectors.toSet());
        this.breakers.keySet().removeIf(key -> key.startsWith(prefix) && !activeKeys.contains(key));
    }

    /**
     * Whether an attempt was rejected by the gateway before contacting the upstream.
     *
     * @param error the attempt failure
     * @return true for explicitly marked gateway rejections
     */
    public static boolean isLocalReject(final Throwable error) {
        // A 408 from an exhausted upstream timeout still counts as a failure.
        return error instanceof ShenyuLocalRejectException
                || LocalPoolRejectionException.isLocalRejection(error)
                || error instanceof AdaptiveConcurrencyRejectedException;
    }

    /**
     * Record the ordinary request outcome against this breaker's state.
     *
     * @param <T> source element type
     * @param source the upstream call
     * @param key the breaker key
     * @return the wrapped call
     */
    public <T> Mono<T> trackOutcome(final Mono<T> source, final String key) {
        return trackOutcome(source, key, () -> null, () -> true);
    }

    /**
     * Track an outcome using the primary attempt's rejection status when failover ran.
     *
     * @param <T> source element type
     * @param source the upstream call, including any failover
     * @param key the primary breaker key
     * @param initialLocalRejection whether the primary was rejected locally, or null when it did not fail over
     * @return the wrapped call
     */
    public <T> Mono<T> trackOutcome(final Mono<T> source, final String key, final Supplier<Boolean> initialLocalRejection) {
        return trackOutcome(source, key, initialLocalRejection, () -> true);
    }

    /**
     * Track an outcome using the primary attempt's rejection status when failover ran, recording
     * only when {@code shouldRecord} holds and the attempt is not attributed to a local rejection
     * (a non-null {@code initialLocalRejection} takes precedence over the standby's terminal error).
     *
     * @param <T> source element type
     * @param source the upstream call, including any failover
     * @param key the primary breaker key
     * @param initialLocalRejection whether the primary was rejected locally, or null when it did not fail over
     * @param shouldRecord predicate evaluated at termination; false skips recording (null treated as true)
     * @return the wrapped call
     */
    public <T> Mono<T> trackOutcome(final Mono<T> source,
                                    final String key,
                                    final Supplier<Boolean> initialLocalRejection,
                                    final BooleanSupplier shouldRecord) {
        return Mono.defer(() -> {
            CircuitBreakerState initial = breakers.get(key);
            long generation = Objects.isNull(initial) ? 0 : initial.getGeneration();
            // gateway-local rejections (e.g. request-body limit, local pool rejection, or adaptive concurrency shedding)
            // are not upstream outcomes; classify the terminal error before the state machine
            final AtomicBoolean localReject = new AtomicBoolean(false);
            return source.doOnError(error -> localReject.set(isLocalReject(error)))
                    .doFinally(signal -> {
                        if (signal != SignalType.ON_COMPLETE && signal != SignalType.ON_ERROR) {
                            return;
                        }
                        if (Objects.nonNull(shouldRecord) && !shouldRecord.getAsBoolean()) {
                            return;
                        }
                        final Boolean primaryRejected = Objects.nonNull(initialLocalRejection)
                                ? initialLocalRejection.get()
                                : null;
                        // The standby may end differently from the primary attempt.
                        if (Objects.isNull(primaryRejected) ? localReject.get() : primaryRejected) {
                            return;
                        }
                        recordOrdinaryOutcome(key, initial, generation, signal);
                    });
        });
    }

    /**
     * Wrap a forwarded {@link Mono} so that its terminal signal is recorded as
     * a success or a failure of the upstream identified by the given key.
     *
     * @param <T> the element type of the source mono
     * @param source the mono executing the upstream call
     * @param key the breaker key
     * @return the wrapped mono with outcome recording attached
     */
    public static <T> Mono<T> recordOutcome(final Mono<T> source, final String key) {
        return INSTANCE.trackOutcome(source, key);
    }

    /**
     * Wrap a forwarded {@link Mono} so that its terminal signal is recorded as a success or
     * failure only when {@code shouldRecord} holds and the error is not a local concurrency rejection.
     *
     * @param <T> the element type of the source mono
     * @param source the mono executing the upstream call
     * @param key the breaker key
     * @param shouldRecord predicate evaluated at termination; false skips both success and failure recording
     * @return the wrapped mono with outcome recording attached
     */
    public static <T> Mono<T> recordOutcome(final Mono<T> source, final String key, final BooleanSupplier shouldRecord) {
        return INSTANCE.trackOutcome(source, key, () -> null, shouldRecord);
    }

    /**
     * Record a request's outcome, including cancellation of an already granted probe.
     * The granted probe is bound to its current state and generation before execution.
     * @param <T> the element type of the source mono
     * @param source the mono executing the upstream call
     * @param key the breaker key
     * @param probeGranted whether this request acquired the half-open probe
     * @return the wrapped mono with outcome recording attached
     */
    public static <T> Mono<T> recordOutcome(final Mono<T> source, final String key, final boolean probeGranted) {
        if (!probeGranted) {
            return recordOutcome(source, key);
        }
        CircuitBreakerState state = INSTANCE.breakers.get(key);
        if (Objects.isNull(state)) {
            return source;
        }
        synchronized (state) {
            return INSTANCE.new HalfOpenProbe(key, state, state.generation).recordOutcome(source);
        }
    }

    private void recordOrdinaryOutcome(final String key, final CircuitBreakerState initial, final long generation, final SignalType signal) {
        CircuitBreakerState current = breakers.get(key);
        if (Objects.isNull(initial)) {
            if (Objects.isNull(current) && signal == SignalType.ON_ERROR) {
                current = breakers.computeIfAbsent(key,
                        ignored -> new CircuitBreakerState(failureThreshold, halfOpenWaitMillis));
            }
        } else if (current != initial) {
            return;
        }
        if (Objects.nonNull(current)) {
            current.recordOrdinaryOutcome(generation, signal);
        }
    }

    /**
     * Read-only recovery observation. The remaining wait is meaningful only in WAITING.
     * @param phase ordinary admission or recovery phase
     * @param remainingWaitMillis remaining wait before a recovery probe may compete
     */
    public record Admission(String phase, long remainingWaitMillis) {
        private static final Admission ALLOWED = new Admission("ORDINARY_ALLOWED", 0);

        private static final Admission ELIGIBLE = new Admission("PROBE_ELIGIBLE", 0);

        private static final Admission PROBING = new Admission("PROBE_IN_FLIGHT", 0);
    }

    /**
     * A recovery request's exclusive permission and terminal-signal recorder.
     */
    public final class HalfOpenProbe {

        private final String key;

        private final CircuitBreakerState state;

        private final long generation;

        private HalfOpenProbe(final String key, final CircuitBreakerState state, final long generation) {
            this.key = key;
            this.state = state;
            this.generation = generation;
        }

        /**
         * Record completion, error or cancellation only for this probe.
         *
         * @param <T> source element type
         * @param source the exclusively selected upstream request
         * @return the request with probe outcome recording
         */
        public <T> Mono<T> recordOutcome(final Mono<T> source) {
            final AtomicBoolean localReject = new AtomicBoolean(false);
            return source
                    .doOnError(error -> localReject.set(isLocalReject(error)))
                    .doFinally(signal -> {
                        if (breakers.get(key) != state) {
                            return;
                        }
                        if (localReject.get()) {
                            // the gateway rejected the probe before it reached the upstream
                            // (e.g. an oversized body): an invalid probe, not a failed one —
                            // release the slot without changing the breaker state so a real
                            // request can still probe recovery
                            state.releaseProbe(generation);
                            return;
                        }
                        state.recordProbeOutcome(generation, signal);
                    });
        }
    }

    /**
     * Mutable state of a single breaker.
     */
    private static final class CircuitBreakerState {

        private enum State {
            /**
             * Requests flow normally.
             */
            CLOSED,
            /**
             * Requests fail fast until the wait window elapses.
             */
            OPEN,
            /**
             * A single probe request is in flight.
             */
            HALF_OPEN
        }

        private final int failureThreshold;

        private final long halfOpenWaitMillis;

        private State state;

        private int consecutiveFailures;

        private long openedAtMillis;

        private long generation;

        CircuitBreakerState(final int failureThreshold, final long halfOpenWaitMillis) {
            this.failureThreshold = failureThreshold;
            this.halfOpenWaitMillis = halfOpenWaitMillis;
            this.state = State.CLOSED;
        }

        synchronized boolean isRequestAllowed() {
            return this.state == State.CLOSED;
        }

        synchronized boolean isBlocking() {
            return !isRequestAllowed();
        }

        synchronized Admission inspectAdmission() {
            if (state == State.CLOSED) {
                return Admission.ALLOWED;
            }
            if (state == State.HALF_OPEN) {
                return Admission.PROBING;
            }
            long remaining = halfOpenWaitMillis - (System.currentTimeMillis() - openedAtMillis);
            return remaining > 0 ? new Admission("WAITING", remaining) : Admission.ELIGIBLE;
        }

        synchronized boolean tryAcquireHalfOpen() {
            if (this.state == State.OPEN
                    && System.currentTimeMillis() - this.openedAtMillis >= this.halfOpenWaitMillis) {
                this.state = State.HALF_OPEN;
                return true;
            }
            return false;
        }

        synchronized void recordSuccess() {
            if (this.state != State.CLOSED) {
                generation++;
            }
            this.state = State.CLOSED;
            this.consecutiveFailures = 0;
        }

        synchronized void recordFailure() {
            if (this.state == State.HALF_OPEN) {
                open();
                return;
            }
            this.consecutiveFailures++;
            if (this.consecutiveFailures >= this.failureThreshold) {
                open();
            }
        }

        synchronized void recordProbeCancellation() {
            if (this.state == State.HALF_OPEN) {
                open();
            }
        }

        private void open() {
            generation++;
            this.state = State.OPEN;
            this.openedAtMillis = System.currentTimeMillis();
        }

        synchronized long getGeneration() {
            return generation;
        }

        synchronized void recordOrdinaryOutcome(final long expectedGeneration, final SignalType signal) {
            if (state == State.CLOSED && generation == expectedGeneration) {
                if (signal == SignalType.ON_COMPLETE) {
                    recordSuccess();
                } else {
                    recordFailure();
                }
            }
        }

        synchronized void releaseProbe(final long expectedGeneration) {
            if (state == State.HALF_OPEN && generation == expectedGeneration) {
                // return to OPEN with the wait window already elapsed, so the next request
                // can immediately acquire a fresh probe
                state = State.OPEN;
                openedAtMillis = System.currentTimeMillis() - halfOpenWaitMillis;
            }
        }

        synchronized void recordProbeOutcome(final long expectedGeneration, final SignalType signal) {
            if (state == State.HALF_OPEN && generation == expectedGeneration) {
                if (signal == SignalType.ON_COMPLETE) {
                    recordSuccess();
                } else if (signal == SignalType.ON_ERROR || signal == SignalType.CANCEL) {
                    // A failed or cancelled upstream attempt leaves recovery unconfirmed.
                    open();
                }
            }
        }
    }
}

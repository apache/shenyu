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
import java.util.function.Consumer;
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
     * Exchange attribute carrying the breaker key of the initially selected upstream. The
     * HTTP client records the initial attempt's outcome against this key as soon as the
     * attempt terminates, instead of the whole downstream chain (retries included) being
     * attributed to the initial upstream (#8156).
     */
    public static final String INITIAL_BREAKER_KEY = UpstreamCircuitBreaker.class.getName() + ".INITIAL_BREAKER_KEY";

    /**
     * Exchange attribute marked by the HTTP client once it owns per-attempt breaker accounting
     * for retries, so the divide-level fallback recording stays inactive (#8156).
     */
    public static final String CLIENT_ACCOUNTING = UpstreamCircuitBreaker.class.getName() + ".CLIENT_ACCOUNTING";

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
     * @param error the attempt failure
     * @return true for explicitly marked gateway rejections
     */
    public static boolean isLocalReject(final Throwable error) {
        // A 408 from an exhausted upstream timeout still counts as a failure.
        return error instanceof ShenyuLocalRejectException || LocalPoolRejectionException.isLocalRejection(error);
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
        return trackOutcome(source, key, null, null, () -> true);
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
        return trackOutcome(source, key, null, initialLocalRejection, () -> true);
    }

    /**
     * Record a header-phase attempt's outcome, optionally deferring the success credit (#8156).
     *
     * <p>A failure is recorded immediately, even when a failover follows, so a target that
     * answers with a retryable status or refuses the connection keeps counting. A completed
     * attempt (response headers arrived) must not credit the target yet: its response body
     * has not been served. When {@code servingAttemptSink} is given, the completed attempt only
     * publishes its ownership snapshot through the sink, and the success is credited by
     * {@link #recordServingOutcome(Mono, Supplier)} once the serving body terminates — so a
     * 200 followed by an upstream disconnect mid-body counts against the target instead of
     * clearing its consecutive failures. With a null sink the terminal signal is recorded
     * directly, which is the semantics callers whose wrapped mono already spans the body
     * (the divide-side terminal recording) rely on.
     *
     * @param <T> the element type of the source mono
     * @param source the mono executing the upstream call
     * @param key the breaker key
     * @param servingAttemptSink null, or the sink receiving this attempt's ownership snapshot when it wins the headers
     * @return the wrapped mono with outcome recording attached
     */
    public <T> Mono<T> trackOutcome(final Mono<T> source, final String key, final Consumer<ServingAttempt> servingAttemptSink) {
        return trackOutcome(source, key, servingAttemptSink, null, () -> true);
    }

    private <T> Mono<T> trackOutcome(final Mono<T> source, final String key,
                                     final Consumer<ServingAttempt> servingAttemptSink,
                                     final Supplier<Boolean> initialLocalRejection,
                                     final BooleanSupplier condition) {
        return Mono.defer(() -> {
            CircuitBreakerState initial = breakers.get(key);
            long generation = Objects.isNull(initial) ? 0 : initial.getGeneration();
            final AtomicBoolean localReject = new AtomicBoolean(false);
            return source
                    .doOnError(error -> localReject.set(isLocalReject(error)))
                    .doOnNext(ignored -> {
                        // the serving attempt must be published during onNext, NOT at this mono's
                        // completion: a downstream flatMap subscribes its inner chain (the body
                        // write-back) before this mono's onComplete/doFinally runs, so a
                        // synchronously failing chain would read the sink before it is set (#8156)
                        if (Objects.nonNull(servingAttemptSink)) {
                            servingAttemptSink.accept(new ServingAttempt(key, initial, generation));
                        }
                    })
                    .doOnError(error -> {
                        // The failure is charged here and not in doFinally: a retry strategy
                        // cancels the failed attempt's subscription before the sequence
                        // terminates, so doFinally observes that cancellation instead of the
                        // error and the attempt's failure would never reach the breaker
                        // (#8156). The error is delivered before the cancellation, so
                        // charging it here keeps every attempt accounted for.
                        final Boolean primaryRejected = Objects.isNull(initialLocalRejection)
                                ? null : initialLocalRejection.get();
                        // once the primary has failed over, the standby's terminal signal is
                        // classified by the primary's local-rejection status: a primary local
                        // reject charges nothing (the gateway caused it), and a non-local
                        // primary failure keeps counting even when the standby rejects locally
                        final boolean suppressed = !condition.getAsBoolean()
                                || (Objects.nonNull(primaryRejected) ? primaryRejected : localReject.get());
                        if (suppressed) {
                            return;
                        }
                        recordAttemptOutcome(key, initial, generation, SignalType.ON_ERROR);
                    })
                    .doFinally(signal -> {
                        if (signal != SignalType.ON_COMPLETE) {
                            return;
                        }
                        final Boolean primaryRejected = Objects.isNull(initialLocalRejection) ? null : initialLocalRejection.get();
                        // The standby may end differently from the primary attempt.
                        if (!condition.getAsBoolean()
                                || (Objects.nonNull(primaryRejected) ? primaryRejected : localReject.get())) {
                            return;
                        }
                        if (Objects.nonNull(servingAttemptSink)) {
                            // the success credit is deferred to the body-terminal recording
                            return;
                        }
                        recordAttemptOutcome(key, initial, generation, SignalType.ON_COMPLETE);
                    });
        });
    }

    /**
     * Record the ordinary request outcome only when {@code condition} is true at termination.
     *
     * <p>Used by callers that defer accounting to a downstream client plugin when it
     * participates in the chain, while keeping the ordinary recording as a fallback when
     * no such client handles the request (#8156).
     *
     * @param <T> source element type
     * @param source the upstream call
     * @param key the breaker key
     * @param condition evaluated on terminal completion or error to decide whether to record
     * @return the wrapped call
     */
    public <T> Mono<T> trackOutcomeIf(final Mono<T> source, final String key, final BooleanSupplier condition) {
        return trackOutcome(source, key, null, null, condition);
    }

    /**
     * Conditional tracking that also classifies the outcome by the primary attempt's
     * local-rejection status: once the primary has failed over, the terminal signal of
     * the chain is charged to the primary only when the primary itself did not fail
     * through a gateway-local rejection (#8156, #8616).
     *
     * @param <T> source element type
     * @param source the upstream call
     * @param key the breaker key
     * @param condition evaluated on terminal completion or error to decide whether to record
     * @param initialLocalRejection whether the primary was rejected locally, or null when it did not fail over
     * @return the wrapped call
     */
    public <T> Mono<T> trackOutcomeIf(final Mono<T> source, final String key, final BooleanSupplier condition,
                                      final Supplier<Boolean> initialLocalRejection) {
        return trackOutcome(source, key, null, initialLocalRejection, condition);
    }

    private void recordAttemptOutcome(final String key, final CircuitBreakerState initial,
                                      final long generation, final SignalType signal) {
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
     * Record the serving attempt's final outcome when the response body terminates (#8156).
     *
     * <p>The gateway's downstream chain (body write-back included) completing means the
     * serving attempt's body was fully drained and credits the serving upstream; a
     * body-phase error, such as an upstream disconnect mid-response, counts as its failure.
     * The terminal signal is applied only while the attempt's captured ownership is still
     * current, matching {@code recordOrdinaryOutcome}: a body that finishes after concurrent
     * attempts opened the breaker cannot close it and bypass the half-open probe or wait
     * interval, and a stale state instance cannot record against a replacement breaker.
     * A cancelled chain records nothing, matching the ordinary outcome semantics. When no
     * attempt ever won the response headers, every attempt's failure was already recorded
     * at the header phase, so nothing is recorded here either.
     *
     * @param servingChain the downstream chain mono spanning the body write-back
     * @param servingAttempt supplier of the serving attempt's ownership snapshot, null while no headers arrived
     * @return the wrapped chain with the body-terminal outcome recording attached
     */
    public Mono<Void> recordServingOutcome(final Mono<Void> servingChain, final Supplier<ServingAttempt> servingAttempt) {
        return Mono.defer(() -> {
            final AtomicBoolean localReject = new AtomicBoolean(false);
            return servingChain
                    .doOnError(error -> localReject.set(isLocalReject(error)))
                    .doFinally(signal -> {
                        if (signal != SignalType.ON_COMPLETE && signal != SignalType.ON_ERROR) {
                            return;
                        }
                        if (localReject.get()) {
                            return;
                        }
                        final ServingAttempt attempt = servingAttempt.get();
                        if (Objects.isNull(attempt)) {
                            return;
                        }
                        attempt.recordOutcome(signal);
                    });
        });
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
     * Ownership snapshot of the attempt that won the response headers, carried through the
     * body phase so its terminal outcome is recorded only while that ownership is current (#8156).
     */
    public final class ServingAttempt {

        private final String key;

        private final CircuitBreakerState state;

        private final long generation;

        private ServingAttempt(final String key, final CircuitBreakerState state, final long generation) {
            this.key = key;
            this.state = state;
            this.generation = generation;
        }

        private void recordOutcome(final SignalType signal) {
            recordAttemptOutcome(key, state, generation, signal);
        }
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

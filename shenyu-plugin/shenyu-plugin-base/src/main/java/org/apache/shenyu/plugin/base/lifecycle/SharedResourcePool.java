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

package org.apache.shenyu.plugin.base.lifecycle;

import org.reactivestreams.Publisher;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import reactor.core.publisher.Flux;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.core.scheduler.Scheduler;
import reactor.core.scheduler.Schedulers;

import java.time.Duration;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.TimeoutException;
import java.util.function.Consumer;
import java.util.function.Function;
import java.util.function.Supplier;

/**
 * Optional owner-scoped SDK resource lifetime for existing plugin data handlers.
 * A configuration thread prepares a client outside the admission lock. Requests acquire on subscription.
 * Identity and ownership are local to this pool; it neither loads plugins nor issues credentials.
 * @param <R> resource created by the installed provider
 */
public final class SharedResourcePool<R> {

    private static final Logger LOG = LoggerFactory.getLogger(SharedResourcePool.class);

    private final int capacity;

    private final Duration closeTimeout;

    private final Function<R, Mono<Void>> closer;

    private final Scheduler cleanupWorker;

    private final Map<ResourceIdentity, Generation<R>> resources = new HashMap<>();

    private final Map<String, Generation<R>> active = new HashMap<>();

    private final Map<String, Generation<R>> preparing = new HashMap<>();

    private final Mono<Void> shutdown;

    private boolean stopped;

    public SharedResourcePool(final int capacity, final Duration closeTimeout, final Function<R, Mono<Void>> closer) {
        this(capacity, closeTimeout, closer, Schedulers.boundedElastic());
    }

    SharedResourcePool(final int capacity, final Duration closeTimeout, final Function<R, Mono<Void>> closer, final Scheduler cleanupWorker) {
        if (capacity < 1 || closeTimeout.isNegative() || closeTimeout.isZero()) {
            throw new IllegalArgumentException("Resource capacity and close timeout must be positive");
        }
        this.capacity = capacity;
        this.closeTimeout = closeTimeout;
        this.closer = Objects.requireNonNull(closer);
        this.cleanupWorker = Objects.requireNonNull(cleanupWorker);
        this.shutdown = Mono.defer(this::stop).cache();
    }

    /**
     * Prepare and validate a new generation on the configuration caller before atomically changing the binding.
     * A producer owns its partial construction until it returns a non-null resource. After handoff the pool owns cleanup.
     * An existing compatible generation can be shared without rebuilding it. Capacity rejection has no pending replay.
     * @param owner namespace-scoped configuration instance
     * @param identity complete SDK compatibility key
     * @param prepare construct the candidate
     * @param validate check the candidate before publication
     */
    public void replace(final String owner, final ResourceIdentity identity, final Supplier<R> prepare, final Consumer<R> validate) {
        replace(owner, identity, prepare, validate, false);
    }

    /**
     * Optionally revoke the owner's former identity before admitting the replacement. Other owners of that same
     * identity are also withdrawn. Explicit revocation survives a capacity rejection or failed candidate.
     * @param owner configuration binding
     * @param identity replacement compatibility key
     * @param prepare create a new SDK resource
     * @param validate validate the prepared candidate
     * @param revokePrevious whether to revoke a different former identity
     */
    public void replace(final String owner, final ResourceIdentity identity, final Supplier<R> prepare,
                        final Consumer<R> validate, final boolean revokePrevious) {
        Objects.requireNonNull(owner);
        Objects.requireNonNull(identity);
        Objects.requireNonNull(prepare);
        Objects.requireNonNull(validate);
        Generation<R> candidate = begin(owner, identity, revokePrevious);
        if (Objects.isNull(candidate)) {
            return;
        }
        R resource = null;
        boolean valid = false;
        try {
            resource = Objects.requireNonNull(prepare.get());
            validate.accept(resource);
            valid = true;
        } catch (RuntimeException ex) {
            // SDK exceptions may contain addresses or credentials; keep the control-plane outcome bounded.
            throw new LifecycleException(Reason.PREPARATION_FAILED);
        } finally {
            finish(owner, candidate, resource, valid);
        }
    }

    private Generation<R> begin(final String owner, final ResourceIdentity identity, final boolean revokePrevious) {
        Generation<R> withdrawn = null;
        try {
            synchronized (this) {
                Generation<R> previous = active.get(owner);
                if (revokePrevious && Objects.nonNull(previous) && !previous.identity.equals(identity)) {
                    withdrawn = previous;
                    withdraw(previous);
                }
                if (revokePrevious) {
                    preparing.computeIfPresent(owner, (ignored, candidate) -> candidate.identity.equals(identity) ? candidate : null);
                }
                return reserve(owner, identity);
            }
        } finally {
            if (Objects.nonNull(withdrawn)) {
                interrupt(withdrawn);
            }
        }
    }

    /**
     * Look up the owner's current compatibility identity without acquiring the SDK resource.
     * @param owner configuration binding
     * @return active identity, or null if this owner has no active binding
     */
    public synchronized ResourceIdentity activeIdentity(final String owner) {
        Generation<R> current = active.get(owner);
        return Objects.isNull(current) ? null : current.identity;
    }

    private Generation<R> reserve(final String owner, final ResourceIdentity identity) {
        if (stopped) {
            throw new LifecycleException(Reason.SHUTDOWN);
        }
        Generation<R> known = resources.get(identity);
        if (Objects.nonNull(known)) {
            if (known.phase != Phase.READY || known.revoked) {
                throw new LifecycleException(Reason.BUSY);
            }
            preparing.remove(owner);
            bind(owner, known);
            return null;
        }
        if (resources.size() >= capacity) {
            throw new LifecycleException(Reason.CAPACITY);
        }
        Generation<R> candidate = new Generation<>(identity);
        resources.put(identity, candidate);
        preparing.put(owner, candidate);
        return candidate;
    }

    private void finish(final String owner, final Generation<R> entry, final R resource, final boolean valid) {
        synchronized (this) {
            boolean current = preparing.remove(owner, entry);
            entry.resource = resource;
            entry.phase = Phase.READY;
            if (valid && current && !stopped && !entry.revoked) {
                bind(owner, entry);
                return;
            }
            if (Objects.nonNull(resource)) {
                closeIfIdle(entry);
            } else {
                resources.remove(entry.identity, entry);
            }
        }
        if (Objects.isNull(resource)) {
            entry.closed.tryEmitEmpty();
        }
        if (valid) {
            throw new LifecycleException(Reason.SUPERSEDED);
        }
    }

    private void bind(final String owner, final Generation<R> entry) {
        Generation<R> previous = active.put(owner, entry);
        if (previous != entry) {
            entry.owners++;
            detach(previous);
        }
    }

    /**
     * Stop new acquisitions for this configuration. Already admitted operations may finish and admit a child.
     * @param owner configuration that was removed or disabled
     */
    public synchronized void retire(final String owner) {
        preparing.remove(owner);
        detach(active.remove(owner));
    }

    private void detach(final Generation<R> entry) {
        if (Objects.nonNull(entry)) {
            entry.owners--;
            closeIfIdle(entry);
        }
    }

    /**
     * Withdraw an identity and supersede pending replacements of its owners. Active publishers receive cancellation.
     * @param identity revoked SDK identity
     */
    public void revoke(final ResourceIdentity identity) {
        Generation<R> entry;
        synchronized (this) {
            entry = resources.get(identity);
            if (Objects.isNull(entry) || entry.revoked) {
                return;
            }
            withdraw(entry);
        }
        interrupt(entry);
    }

    private void withdraw(final Generation<R> entry) {
        entry.revoked = true;
        active.entrySet().removeIf(binding -> {
            if (binding.getValue() != entry) {
                return false;
            }
            preparing.remove(binding.getKey());
            return true;
        });
        preparing.values().removeIf(pending -> pending == entry);
        entry.owners = 0;
    }

    /**
     * Lease the owner's current generation for each subscription to the operation.
     * @param owner configuration selecting the resource
     * @param operation reactive work using the resource
     * @param <T> emitted value
     * @return operation protected until completion, error, cancellation or revocation
     */
    public <T> Flux<T> use(final String owner, final Function<Lease<R>, ? extends Publisher<T>> operation) {
        return leased(() -> acquire(owner), operation);
    }

    private synchronized Borrowed acquire(final String owner) {
        if (stopped) {
            throw new LifecycleException(Reason.SHUTDOWN);
        }
        Generation<R> entry = active.get(owner);
        if (Objects.isNull(entry)) {
            throw new LifecycleException(Reason.NO_ACTIVE);
        }
        return new Borrowed(entry);
    }

    private <T> Flux<T> leased(final Supplier<Borrowed> acquire, final Function<Lease<R>, ? extends Publisher<T>> operation) {
        return Flux.using(acquire::get, lease -> Flux.defer(() -> {
            lease.resource();
            return Flux.from(operation.apply(lease));
        }).takeUntilOther(lease.entry.withdrawn.asMono()).concatWith(Mono.defer(() -> {
            // The stop publisher completes to cancel the original subscription before reporting revocation.
            lease.resource();
            return Mono.empty();
        })), Borrowed::release);
    }

    private void interrupt(final Generation<R> entry) {
        // Cancellation may synchronously run arbitrary user cleanup; do not hold the pool lock.
        entry.withdrawn.tryEmitEmpty();
        synchronized (this) {
            closeIfIdle(entry);
        }
    }

    private void closeIfIdle(final Generation<R> entry) {
        if (entry.phase != Phase.READY || entry.owners != 0 || entry.leases != 0) {
            return;
        }
        entry.phase = Phase.CLOSING;
        Mono.defer(() -> closer.apply(entry.resource))
                .subscribeOn(cleanupWorker)
                // Once scheduled, physical disposal must still run if waiting for it times out.
                .cache()
                .timeout(closeTimeout)
                .subscribe(ignored -> { }, error -> closed(entry, error), () -> closed(entry, null));
    }

    private void closed(final Generation<R> entry, final Throwable error) {
        synchronized (this) {
            if (Objects.nonNull(error)) {
                entry.phase = Phase.FAILED;
            } else {
                resources.remove(entry.identity, entry);
                entry.resource = null;
            }
        }
        if (Objects.nonNull(error)) {
            Reason reason = error instanceof TimeoutException ? Reason.CLOSE_TIMEOUT : Reason.CLOSE_FAILED;
            LOG.warn("SDK resource cleanup outcome: {}", reason);
            entry.closed.tryEmitError(new LifecycleException(reason));
        } else {
            entry.closed.tryEmitEmpty();
        }
    }

    /**
     * Stop admission, revoke all active work and await disposal, including any late preparation result.
     * The first subscription starts shutdown. Repeated calls observe the same bounded outcome.
     * @return completion, or an error when timely physical cleanup cannot be established
     */
    public Mono<Void> shutdown() {
        return shutdown;
    }

    private Mono<Void> stop() {
        List<Generation<R>> entries;
        synchronized (this) {
            stopped = true;
            active.clear();
            preparing.clear();
            entries = new ArrayList<>(resources.values());
            entries.forEach(entry -> {
                entry.owners = 0;
                entry.revoked = true;
            });
        }
        return Flux.fromIterable(entries).flatMapDelayError(entry -> Mono.fromRunnable(() -> interrupt(entry))
                .subscribeOn(cleanupWorker).then(entry.closed.asMono()), capacity, 1).then()
                .onErrorMap(error -> !(error instanceof LifecycleException), error -> new LifecycleException(Reason.CLOSE_FAILED))
                // A bounded shutdown result does not cancel the queued revocations.
                .cache()
                .timeout(closeTimeout, Mono.error(new LifecycleException(Reason.CLOSE_TIMEOUT)));
    }

    /**
     * Inspect bounded aggregate counts without exposing resource identities or configuration values.
     * @return local pool state
     */
    public synchronized Snapshot snapshot() {
        int leases = 0;
        int failed = 0;
        for (Generation<R> entry : resources.values()) {
            leases += entry.leases;
            if (entry.phase == Phase.FAILED) {
                failed++;
            }
        }
        return new Snapshot(resources.size(), active.size(), leases, failed);
    }

    /**
     * Local resource counts, including occupied slots whose cleanup could not be verified.
     * @param resources capacity consumed by all generations
     * @param owners currently published configuration owners
     * @param leases in-flight parent and child operations
     * @param cleanupFailures quarantined resources
     */
    public record Snapshot(int resources, int owners, int leases, int cleanupFailures) {
    }

    /** Stable failure reasons that contain no endpoint or credential material. */
    public enum Reason {
        NO_ACTIVE, CAPACITY, BUSY, PREPARATION_FAILED, SUPERSEDED, REVOKED, SHUTDOWN, CLOSE_FAILED, CLOSE_TIMEOUT
    }

    /** A control-plane or acquisition failure with a fixed diagnostic reason. */
    public static final class LifecycleException extends IllegalStateException {

        private static final long serialVersionUID = 1L;

        private final Reason reason;

        private LifecycleException(final Reason reason) {
            super(reason.name());
            this.reason = reason;
        }

        /**
         * Get the bounded failure reason.
         * @return reason
         */
        public Reason reason() {
            return reason;
        }
    }

    /**
     * The exact resource selected for one subscribed operation.
     * @param <R> SDK resource
     */
    public interface Lease<R> {

        /**
         * Access the resource during this admitted operation.
         * @return the selected resource
         */
        R resource();

        /**
         * Independently lease the same resource for a child publisher. Subscribe before the parent terminates.
         * @param operation child SDK work
         * @param <T> emitted value
         * @return independently cancelled and released child
         */
        <T> Flux<T> useChild(Function<R, ? extends Publisher<T>> operation);
    }

    private enum Phase {
        PREPARING, READY, CLOSING, FAILED
    }

    private static final class Generation<R> {

        private final ResourceIdentity identity;

        private final Sinks.Empty<Void> withdrawn = Sinks.empty();

        private final Sinks.Empty<Void> closed = Sinks.empty();

        private Phase phase = Phase.PREPARING;

        private R resource;

        private int owners;

        private int leases;

        private boolean revoked;

        private Generation(final ResourceIdentity identity) {
            this.identity = identity;
        }
    }

    private final class Borrowed implements Lease<R> {

        private final Generation<R> entry;

        private boolean released;

        private Borrowed(final Generation<R> entry) {
            this.entry = entry;
            entry.leases++;
        }

        @Override
        public R resource() {
            synchronized (SharedResourcePool.this) {
                if (released || entry.revoked) {
                    throw new LifecycleException(Reason.REVOKED);
                }
                return entry.resource;
            }
        }

        @Override
        public <T> Flux<T> useChild(final Function<R, ? extends Publisher<T>> operation) {
            return leased(this::child, lease -> operation.apply(lease.resource()));
        }

        private Borrowed child() {
            synchronized (SharedResourcePool.this) {
                resource();
                return new Borrowed(entry);
            }
        }

        private void release() {
            synchronized (SharedResourcePool.this) {
                if (!released) {
                    released = true;
                    entry.leases--;
                    closeIfIdle(entry);
                }
            }
        }
    }
}

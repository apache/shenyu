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

package org.apache.shenyu.plugin.ai.proxy.enhanced.handler;

import org.apache.shenyu.common.dto.ProxyApiKeyData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.metrics.AiStreamRetirementMetrics;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiProxyApiKeyCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.core.scheduler.Schedulers;

import java.time.Duration;
import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import java.util.function.BooleanSupplier;
import java.util.function.Function;
import java.util.function.Predicate;

/** Tracks the subscriptions that can still own an old AI Proxy stream. */
public final class AiStreamRetirement implements AutoCloseable {

    private final Set<Session> sessions = new HashSet<>();

    private final long graceNanos;

    private final int maxSessions;

    private final AiStreamRetirementMetrics metrics;

    private boolean closed;

    /**
     * Create the bounded registry for one gateway.
     * @param grace time allowed after the first replacement, zero for immediate expiry
     * @param maxSessions maximum pending and streaming subscriptions combined
     */
    public AiStreamRetirement(final Duration grace, final int maxSessions) {
        if (grace.isNegative() || maxSessions <= 0) {
            throw new IllegalArgumentException("AI stream retirement requires non-negative grace and positive max-sessions");
        }
        this.graceNanos = grace.toNanos();
        this.maxSessions = maxSessions;
        metrics = AiStreamRetirementMetrics.register(this::snapshot);
    }

    /**
     * Reserve before resolving configuration, including the wait for the first SSE event.
     * @param selector matched selector
     * @param rule matched rule
     * @param request complete request and response write, including any permitted retries
     * @return request lifetime with forced cancellation outside the retry boundary
     */
    public Mono<Void> track(final SelectorData selector, final RuleData rule, final Function<Session, Mono<Void>> request) {
        return Mono.defer(() -> {
            Session session = new Session(selector, rule.getId());
            synchronized (this) {
                if (closed || sessions.size() >= maxSessions) {
                    return Mono.error(unavailable());
                }
                sessions.add(session);
            }
            return Mono.firstWithSignal(session.stop.asMono(), Mono.defer(() -> request.apply(session)))
                    .doFinally(signal -> session.close());
        });
    }

    void updateDefaults(final String namespace, final boolean withdrawn, final BooleanSupplier publish) {
        final List<Session> previous;
        synchronized (this) {
            // No admission can see the new defaults and then be included in the old set.
            if (!publish.getAsBoolean() && !withdrawn) {
                return;
            }
            previous = sessions.stream().filter(session -> Objects.equals(namespace, session.namespace)).toList();
        }
        retire(previous, withdrawn);
    }

    void selectorChanged(final SelectorData selector, final boolean force) {
        retire(session -> session.matches(selector) && !Objects.equals(selector.getHandle(), session.source), force);
    }

    void selectorRemoved(final SelectorData selector) {
        retire(session -> session.matches(selector), true);
    }

    void ruleRemoved(final RuleData rule) {
        retire(session -> Objects.equals(rule.getNamespaceId(), session.namespace)
                && Objects.equals(rule.getSelectorId(), session.selectorId) && Objects.equals(rule.getId(), session.ruleId), true);
    }

    /**
     * Withdraw a proxy-key admission, including streams already in grace.
     * @param key deleted or disabled mapping, or null on full cache clear
     */
    public void revoke(final ProxyApiKeyData key) {
        retire(session -> session.proxyAuthorized && (Objects.isNull(key) || session.matchesKey(key)), true);
    }

    private void retire(final Predicate<Session> matches, final boolean force) {
        final List<Session> affected;
        synchronized (this) {
            affected = sessions.stream().filter(matches).toList();
        }
        retire(affected, force);
    }

    private void retire(final List<Session> affected, final boolean force) {
        // Cancellation can invoke arbitrary downstream callbacks. Signal outside the registry lock.
        for (Session session : affected) {
            if (force || graceNanos == 0) {
                session.abort();
            } else {
                session.startGrace();
            }
        }
    }

    private static AiProxyException unavailable() {
        return new AiProxyException(AiProxyException.Kind.ROUTE_UNAVAILABLE, "AI stream admission unavailable", null);
    }

    /**
     * Count pending and streaming subscriptions.
     * @return occupied slots
     */
    public synchronized int size() {
        return sessions.size();
    }

    /**
     * Sample the closest deadline without exposing route or key identifiers.
     * @return current retirement gauges
     */
    public synchronized AiStreamRetirementMetrics.Snapshot snapshot() {
        long now = System.nanoTime();
        long remaining = graceNanos;
        int retiring = 0;
        for (Session session : sessions) {
            if (Objects.nonNull(session.timer)) {
                retiring++;
                remaining = Math.min(remaining, session.deadline - now);
            }
        }
        return new AiStreamRetirementMetrics.Snapshot(retiring, retiring == 0 ? 0 : TimeUnit.NANOSECONDS.toMillis(Math.max(0, remaining)));
    }

    @Override
    public void close() {
        synchronized (this) {
            closed = true;
        }
        retire(session -> true, true);
        metrics.close();
    }

    /** One subscription, with at most one expiry task across any number of replacements. */
    public final class Session implements AutoCloseable {

        private final Sinks.Empty<Void> stop = Sinks.empty();

        private final String namespace;

        private final String selectorId;

        private final String source;

        private final String ruleId;

        private boolean proxyAuthorized;

        private String mappingId;

        private Disposable timer;

        private long deadline;

        private boolean stopping;

        private Session(final SelectorData selector, final String ruleId) {
            this.namespace = selector.getNamespaceId();
            this.selectorId = selector.getId();
            this.source = selector.getHandle();
            this.ruleId = ruleId;
        }

        /**
         * Bind only the mapping ID. Recheck the grant under the lock shared with withdrawal.
         * @param mapping enabled mapping used for admission
         */
        public void authorize(final ProxyApiKeyData mapping) {
            synchronized (AiStreamRetirement.this) {
                if (AiProxyApiKeyCache.getInstance().getValidatedMapping(selectorId, mapping.getProxyApiKey()) != mapping) {
                    throw unavailable();
                }
                proxyAuthorized = true;
                mappingId = mapping.getId();
            }
        }

        private boolean matches(final SelectorData selector) {
            return Objects.equals(selector.getNamespaceId(), namespace) && Objects.equals(selector.getId(), selectorId);
        }

        private boolean matchesKey(final ProxyApiKeyData key) {
            // Legacy rows without an identity require conservative selector-wide withdrawal.
            if (Objects.nonNull(key.getNamespaceId()) && !Objects.equals(namespace, key.getNamespaceId())) {
                return false;
            }
            return Objects.equals(selectorId, key.getSelectorId())
                    && (Objects.isNull(mappingId) || Objects.isNull(key.getId()) || mappingId.equals(key.getId()));
        }

        private void startGrace() {
            synchronized (AiStreamRetirement.this) {
                if (sessions.contains(this) && !stopping && Objects.isNull(timer)) {
                    deadline = System.nanoTime() + graceNanos;
                    timer = Schedulers.parallel().schedule(this::abort, graceNanos, TimeUnit.NANOSECONDS);
                }
            }
        }

        private void abort() {
            synchronized (AiStreamRetirement.this) {
                if (stopping || !sessions.contains(this)) {
                    return;
                }
                stopping = true;
            }
            stop.tryEmitError(unavailable());
        }

        @Override
        public void close() {
            synchronized (AiStreamRetirement.this) {
                if (sessions.remove(this) && Objects.nonNull(timer)) {
                    timer.dispose();
                }
            }
        }
    }
}

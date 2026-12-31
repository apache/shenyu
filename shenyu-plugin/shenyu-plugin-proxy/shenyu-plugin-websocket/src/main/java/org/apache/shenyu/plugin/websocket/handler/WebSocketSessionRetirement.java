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

package org.apache.shenyu.plugin.websocket.handler;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.BaseData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.metrics.StreamRetirementMetrics;
import org.apache.shenyu.common.metrics.StreamRetirementMetrics.Snapshot;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.loadbalancer.entity.UpstreamIdentity;
import org.springframework.web.reactive.socket.CloseStatus;
import org.springframework.web.reactive.socket.WebSocketSession;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.core.scheduler.Schedulers;

import java.time.Duration;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.TimeUnit;
import java.util.function.Function;
import java.util.stream.Collectors;

/** Per-gateway reservations spanning upstream connection establishment and the live relay. */
public final class WebSocketSessionRetirement implements AutoCloseable {

    private static final Duration CLOSE_TIMEOUT = Duration.ofSeconds(1);

    private final long graceNanos;

    private final int maxSessions;

    private final Runnable unregister;

    private final Set<Session> sessions = new HashSet<>();

    // Keep only current rows. A request can arrive with an old match while the sync callback invalidates caches.
    private final Map<Route, BaseData> routes = new HashMap<>();

    private boolean closed;

    /**
     * Create a gateway-local retirement policy.
     * @param grace time to finish after the first replacement
     * @param maxSessions maximum combined pending and established sessions
     */
    public WebSocketSessionRetirement(final Duration grace, final int maxSessions) {
        if (grace.isNegative() || maxSessions <= 0) {
            throw new IllegalArgumentException("WebSocket retirement requires non-negative grace and positive max-sessions");
        }
        this.graceNanos = grace.toNanos();
        this.maxSessions = maxSessions;
        this.unregister = StreamRetirementMetrics.WEB_SOCKET.register(this::snapshot);
    }

    /**
     * Reserve on subscription, before selecting or connecting to an upstream.
     * @param selector matched selector
     * @param rule matched rule or synthetic default
     * @param dispatch original handshake and relay
     * @param reject deferred response for unavailable admissions
     * @return the session lifetime
     */
    public Mono<Void> track(final SelectorData selector, final RuleData rule, final Function<Session, Mono<Void>> dispatch, final Mono<Void> reject) {
        return Mono.defer(() -> {
            Session session = admit(selector, rule);
            if (Objects.isNull(session)) {
                return reject;
            }
            Mono<Void> stop = session.stop.asMono().then(session.closing).then(reject);
            return Mono.firstWithSignal(stop, Mono.defer(() -> dispatch.apply(session)))
                    .doFinally(signal -> session.release());
        });
    }

    private synchronized Session admit(final SelectorData selector, final RuleData rule) {
        String namespace = namespace(selector.getNamespaceId());
        Route route = new Route(namespace, selector.getId(), rule.getId());
        if (closed || sessions.size() >= maxSessions || !routes.containsKey(new Route(namespace, null, null))) {
            return null;
        }
        if (!selector.equals(routes.get(new Route(namespace, selector.getId(), null)))) {
            return null;
        }
        if (selector.getContinued() && !rule.equals(routes.get(route))) {
            return null;
        }
        Session session = new Session(route);
        sessions.add(session);
        return session;
    }

    void pluginChanged(final String namespace, final PluginData data) {
        update(new Route(namespace(namespace), null, null), data);
    }

    void selectorChanged(final SelectorData selector, final boolean removed) {
        update(new Route(namespace(selector.getNamespaceId()), selector.getId(), null), removed ? null : selector);
    }

    void selectorsCleared() {
        List<Session> active;
        synchronized (this) {
            // The plugin row survives a legacy selector clear. Its selectors and child rules must be replayed.
            routes.keySet().removeIf(route -> Objects.nonNull(route.selectorId));
            active = List.copyOf(sessions);
        }
        active.forEach(Session::expire);
    }

    void ruleChanged(final RuleData rule, final boolean removed) {
        update(new Route(namespace(rule.getNamespaceId()), rule.getSelectorId(), rule.getId()), removed ? null : rule);
    }

    private static String namespace(final String value) {
        return StringUtils.defaultIfBlank(value, Constants.SYS_DEFAULT_NAMESPACE_ID);
    }

    private void update(final Route key, final BaseData data) {
        boolean withdraw = Objects.isNull(data) || Boolean.FALSE.equals(data.getEnabled());
        List<Session> affected;
        synchronized (this) {
            if (closed) {
                return;
            }
            if (withdraw) {
                routes.remove(key);
            } else if (data.equals(routes.put(key, data))) {
                return;
            }
            affected = sessions.stream().filter(session -> key.includes(session.route)).toList();
        }
        affected.forEach(session -> session.retire(withdraw));
    }

    void upstreamsChanged(final String selectorId, final List<Upstream> upstreams) {
        Set<UpstreamIdentity> available = upstreams.stream().filter(upstream -> upstream.isStatus() && upstream.isReady() && !upstream.isDraining())
                .map(Upstream::identity).collect(Collectors.toSet());
        List<Session> affected;
        synchronized (this) {
            affected = sessions.stream().filter(session -> selectorId.equals(session.route.selectorId))
                    .filter(session -> session.removedFrom(available)).toList();
        }
        affected.forEach(session -> session.retire(false));
    }

    synchronized int size() {
        return sessions.size();
    }

    synchronized Snapshot snapshot() {
        long now = System.nanoTime();
        long remaining = Long.MAX_VALUE;
        int retiring = 0;
        for (Session session : sessions) {
            if (Objects.nonNull(session.timer)) {
                retiring++;
                remaining = Math.min(remaining, session.deadline - now);
            }
        }
        return new Snapshot(retiring, retiring == 0 ? 0 : TimeUnit.NANOSECONDS.toMillis(Math.max(0, remaining)));
    }

    @Override
    public void close() {
        List<Session> active;
        synchronized (this) {
            closed = true;
            routes.clear();
            active = List.copyOf(sessions);
        }
        unregister.run();
        active.forEach(Session::expire);
    }

    private record Route(String namespace, String selectorId, String ruleId) {

        private boolean includes(final Route route) {
            boolean matchesSelector = Objects.isNull(selectorId) || selectorId.equals(route.selectorId);
            boolean matchesRule = Objects.isNull(ruleId) || ruleId.equals(route.ruleId);
            return namespace.equals(route.namespace) && matchesSelector && matchesRule;
        }
    }

    /** One reservation and a single non-renewable deadline. */
    public final class Session {

        private final Route route;

        private final Sinks.Empty<Void> stop = Sinks.empty();

        // Sending a Close may itself complete the relay. Both handlers must await the same bounded writes.
        private final Mono<Void> closeClient = Mono.defer(() -> closePeer(this.client)).timeout(CLOSE_TIMEOUT, Mono.empty()).cache();

        private final Mono<Void> closeProxy = Mono.defer(() -> closePeer(this.proxy)).timeout(CLOSE_TIMEOUT, Mono.empty()).cache();

        private final Mono<Void> closing = Mono.when(closeClient, closeProxy);

        private UpstreamIdentity upstream;

        private Set<UpstreamIdentity> pendingUpdate;

        private volatile WebSocketSession proxy;

        private volatile WebSocketSession client;

        private Disposable timer;

        private long deadline;

        private volatile boolean stopping;

        private Session(final Route route) {
            this.route = route;
        }

        /**
         * Pin the address before discovery can mutate the cached upstream in place.
         * @param selected selected upstream
         */
        public void selected(final Upstream selected) {
            boolean removed;
            synchronized (WebSocketSessionRetirement.this) {
                upstream = selected.identity();
                removed = Objects.nonNull(pendingUpdate) && !pendingUpdate.contains(upstream);
                pendingUpdate = null;
            }
            if (removed) {
                retire(false);
            }
        }

        // Discovery may publish between admission and selection. Compare the selected endpoint once known.
        private boolean removedFrom(final Set<UpstreamIdentity> available) {
            if (Objects.isNull(upstream)) {
                pendingUpdate = available;
                return false;
            }
            return !available.contains(upstream);
        }

        /**
         * Record each upgrade so expiry can close the available peers.
         * @param upstreamSession upstream connection
         * @param downstreamSession client connection, if upgraded
         */
        public void connected(final WebSocketSession upstreamSession, final WebSocketSession downstreamSession) {
            proxy = upstreamSession;
            client = downstreamSession;
        }

        /**
         * Await any outstanding close frames before the transport sends its default close.
         * @return completion of both writes when forced retirement wins
         */
        public Mono<Void> finish() {
            return stopping ? closing : Mono.empty();
        }

        /**
         * Reuse the forced close if a peer signals its own close during retirement.
         * @param target peer to notify
         * @param status ordinary close status
         * @return the single close write for this peer
         */
        public Mono<Void> propagateClose(final WebSocketSession target, final CloseStatus status) {
            if (stopping) {
                return target == client ? closeClient : closeProxy;
            }
            return target.close(status);
        }

        private void retire(final boolean force) {
            if (force || graceNanos == 0) {
                expire();
                return;
            }
            synchronized (WebSocketSessionRetirement.this) {
                if (!stopping && Objects.isNull(timer)) {
                    deadline = System.nanoTime() + graceNanos;
                    timer = Schedulers.parallel().schedule(this::expire, graceNanos, TimeUnit.NANOSECONDS);
                }
            }
        }

        private void expire() {
            synchronized (WebSocketSessionRetirement.this) {
                if (stopping) {
                    return;
                }
                stopping = true;
            }
            stop.tryEmitEmpty();
        }

        private Mono<Void> closePeer(final WebSocketSession peer) {
            return Mono.defer(() -> Objects.nonNull(peer) && peer.isOpen() ? peer.close(CloseStatus.GOING_AWAY) : Mono.<Void>empty())
                    .onErrorComplete();
        }

        private void release() {
            synchronized (WebSocketSessionRetirement.this) {
                stopping = true;
                sessions.remove(this);
                if (Objects.nonNull(timer)) {
                    timer.dispose();
                }
            }
        }
    }
}

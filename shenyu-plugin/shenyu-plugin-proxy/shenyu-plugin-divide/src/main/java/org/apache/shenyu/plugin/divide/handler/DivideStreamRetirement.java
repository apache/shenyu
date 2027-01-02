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

package org.apache.shenyu.plugin.divide.handler;

import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.exception.StreamRetirementException;
import org.apache.shenyu.common.metrics.DivideStreamRetirementMetrics;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.api.result.ShenyuResultWrap;
import org.apache.shenyu.plugin.api.utils.WebFluxResultUtils;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.core.scheduler.Schedulers;

import java.time.Duration;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.TreeMap;
import java.util.concurrent.TimeUnit;
import java.util.function.Predicate;
import java.util.function.Supplier;

/**
 * Tracks in-flight Divide HTTP and SSE requests across configuration reloads and withdrawals.
 */
public final class DivideStreamRetirement implements AutoCloseable {

    private static final String ADMISSION_UNAVAILABLE = "Divide stream admission unavailable";

    private static final String STREAM_RETIRED = "Divide stream retired";

    private static final String FIELD_SEPARATOR = "|";

    private final Set<Session> sessions = new HashSet<>();

    // Legacy plugin rows can carry a null namespace.
    private final Map<String, String> pluginConfigs = new HashMap<>();

    private final Map<String, String> upstreamFingerprints = new HashMap<>();

    private final long graceNanos;

    private final int maxSessions;

    private final DivideStreamRetirementMetrics metrics;

    private boolean closed;

    /**
     * Create a bounded stream retirement registry for one gateway instance.
     *
     * @param grace time allowed for existing streams after the first ordinary replacement, zero for immediate expiry
     * @param maxSessions maximum concurrent tracked requests per gateway
     */
    public DivideStreamRetirement(final Duration grace, final int maxSessions) {
        Objects.requireNonNull(grace, "grace");
        if (grace.isNegative() || maxSessions <= 0) {
            throw new IllegalArgumentException("Divide stream retirement requires non-negative grace and positive max-sessions");
        }
        try {
            this.graceNanos = grace.toNanos();
        } catch (ArithmeticException ex) {
            throw new IllegalArgumentException("Divide stream retirement grace exceeds supported duration range", ex);
        }
        this.maxSessions = maxSessions;
        this.metrics = DivideStreamRetirementMetrics.register(this::snapshot);
    }

    /**
     * Admit and track a matched Divide request from before upstream selection through response completion.
     *
     * @param exchange current server exchange
     * @param selector matched selector
     * @param rule matched rule
     * @param request request execution pipeline including any permitted pre-commit retries
     * @return tracked request lifetime bounded by configuration retirement
     */
    public Mono<Void> track(final ServerWebExchange exchange, final SelectorData selector,
                            final RuleData rule, final Supplier<Mono<Void>> request) {
        return Mono.defer(() -> {
            final Session session = tryAdmit(selector, rule);
            if (Objects.isNull(session)) {
                return rejectUnavailable(exchange, ADMISSION_UNAVAILABLE);
            }
            return Mono.firstWithSignal(session.stop.asMono(), Mono.defer(request))
                    .onErrorResume(StreamRetirementException.class, error -> handleRetired(exchange, error))
                    .doFinally(signal -> session.close());
        });
    }

    private Session tryAdmit(final SelectorData selector, final RuleData rule) {
        String selectorFp = selectorFingerprint(selector);
        String ruleFp = ruleFingerprint(rule);
        synchronized (this) {
            if (closed || sessions.size() >= maxSessions) {
                return null;
            }
            String namespace = selector.getNamespaceId();
            Session session = new Session(namespace, selector.getId(), rule.getId(),
                    new RevisionSnapshot(pluginConfigs.getOrDefault(namespace, ""), selectorFp,
                            upstreamFingerprints.getOrDefault(selector.getId(), ""), ruleFp));
            sessions.add(session);
            return session;
        }
    }

    private Mono<Void> handleRetired(final ServerWebExchange exchange, final StreamRetirementException error) {
        if (exchange.getResponse().isCommitted()) {
            return Mono.error(error);
        }
        HttpHeaders headers = exchange.getResponse().getHeaders();
        headers.remove(HttpHeaders.CONTENT_ENCODING);
        headers.remove(HttpHeaders.CONTENT_TYPE);
        headers.remove(HttpHeaders.CONTENT_LENGTH);
        return rejectUnavailable(exchange, error.getMessage());
    }

    private Mono<Void> rejectUnavailable(final ServerWebExchange exchange, final String reason) {
        exchange.getResponse().setStatusCode(HttpStatus.SERVICE_UNAVAILABLE);
        Object error = ShenyuResultWrap.error(exchange, HttpStatus.SERVICE_UNAVAILABLE.value(), reason, null);
        return WebFluxResultUtils.result(exchange, error);
    }

    /**
     * Handle a Divide plugin update. Disabling forces immediate withdrawal; changed config starts grace.
     *
     * @param pluginData synchronized plugin row
     */
    public void pluginUpdated(final PluginData pluginData) {
        pluginUpdated(pluginData, () -> {
        });
    }

    /**
     * Publish a Divide plugin update atomically with retirement admission tracking.
     *
     * @param pluginData synchronized plugin row
     * @param publish state publication callback invoked before retiring older sessions
     */
    public void pluginUpdated(final PluginData pluginData, final Runnable publish) {
        if (Objects.isNull(pluginData)) {
            return;
        }
        if (Boolean.FALSE.equals(pluginData.getEnabled())) {
            pluginWithdrawn(pluginData.getNamespaceId(), publish);
            return;
        }
        String namespace = pluginData.getNamespaceId();
        String nextConfig = canonicalJson(pluginData.getConfig());
        final List<Session> affected;
        synchronized (this) {
            publish.run();
            pluginConfigs.put(namespace, nextConfig);
            affected = sessions.stream()
                    .filter(session -> Objects.equals(namespace, session.namespace))
                    .filter(session -> !Objects.equals(nextConfig, session.revision.pluginConfig()))
                    .toList();
        }
        retire(affected, false);
    }

    /**
     * Immediately withdraw all tracked requests belonging to a removed or disabled plugin namespace.
     *
     * @param namespaceId withdrawn namespace
     */
    public void pluginWithdrawn(final String namespaceId) {
        pluginWithdrawn(namespaceId, () -> {
        });
    }

    /**
     * Withdraw a plugin namespace atomically with state cleanup.
     *
     * @param namespaceId withdrawn namespace
     * @param cleanup state removal callback invoked before aborting sessions
     */
    public void pluginWithdrawn(final String namespaceId, final Runnable cleanup) {
        final List<Session> affected;
        synchronized (this) {
            cleanup.run();
            pluginConfigs.remove(namespaceId);
            affected = sessions.stream()
                    .filter(session -> Objects.equals(namespaceId, session.namespace))
                    .toList();
        }
        retire(affected, true);
    }

    /**
     * Handle a selector update. Disabled selectors withdraw immediately; changed selectors start grace.
     *
     * @param selector synchronized selector row
     */
    public void selectorUpdated(final SelectorData selector) {
        if (Objects.isNull(selector) || Objects.isNull(selector.getId())) {
            return;
        }
        if (Boolean.FALSE.equals(selector.getEnabled())) {
            selectorRemoved(selector);
            return;
        }
        String nextFp = selectorFingerprint(selector);
        retireMatching(session -> session.matchesSelector(selector)
                && !Objects.equals(nextFp, session.revision.selector()), false);
    }

    /**
     * Immediately withdraw all tracked requests matched by a deleted or disabled selector.
     *
     * @param selector removed selector
     */
    public void selectorRemoved(final SelectorData selector) {
        if (Objects.isNull(selector) || Objects.isNull(selector.getId())) {
            return;
        }
        final List<Session> affected;
        synchronized (this) {
            upstreamFingerprints.remove(selector.getId());
            affected = sessions.stream().filter(session -> session.matchesSelector(selector)).toList();
        }
        retire(affected, true);
    }

    /**
     * Handle a rule update. Disabled rules withdraw immediately; changed rules start grace.
     *
     * @param rule synchronized rule row
     */
    public void ruleUpdated(final RuleData rule) {
        if (Objects.isNull(rule) || Objects.isNull(rule.getSelectorId()) || Objects.isNull(rule.getId())) {
            return;
        }
        if (Boolean.FALSE.equals(rule.getEnabled())) {
            ruleRemoved(rule);
            return;
        }
        String nextFp = ruleFingerprint(rule);
        retireMatching(session -> session.matchesRule(rule)
                && !Objects.equals(nextFp, session.revision.rule()), false);
    }

    /**
     * Immediately withdraw all tracked requests matched by a deleted or disabled rule.
     *
     * @param rule removed rule
     */
    public void ruleRemoved(final RuleData rule) {
        if (Objects.isNull(rule) || Objects.isNull(rule.getSelectorId()) || Objects.isNull(rule.getId())) {
            return;
        }
        retireMatching(session -> session.matchesRule(rule), true);
    }

    /**
     * Handle discovery upstream membership changes for a selector. Identical replays do not retire streams.
     *
     * @param namespaceId source namespace, or null when unscoped
     * @param selectorId owning selector identifier
     * @param upstreams resolved upstream membership
     */
    public void upstreamsUpdated(final String namespaceId, final String selectorId, final List<Upstream> upstreams) {
        upstreamsUpdated(namespaceId, selectorId, upstreams, () -> {
        });
    }

    /**
     * Publish discovery upstream membership changes atomically with retirement tracking.
     *
     * @param namespaceId source namespace, or null when unscoped
     * @param selectorId owning selector identifier
     * @param upstreams resolved upstream membership
     * @param publish state publication callback invoked before retiring older sessions
     */
    public void upstreamsUpdated(final String namespaceId, final String selectorId,
                                 final List<Upstream> upstreams, final Runnable publish) {
        if (Objects.isNull(selectorId)) {
            return;
        }
        String nextFp = upstreamsFingerprint(upstreams);
        final List<Session> affected;
        synchronized (this) {
            publish.run();
            upstreamFingerprints.put(selectorId, nextFp);
            affected = sessions.stream()
                    .filter(session -> session.matchesUpstreamScope(namespaceId, selectorId))
                    .filter(session -> !Objects.equals(nextFp, session.revision.upstreams()))
                    .toList();
        }
        retire(affected, false);
    }

    /**
     * Immediately withdraw all tracked requests whose selector upstreams were explicitly removed.
     *
     * @param selectorId selector identifier
     */
    public void upstreamsRemoved(final String selectorId) {
        upstreamsRemoved(selectorId, () -> {
        });
    }

    /**
     * Remove selector upstream membership atomically with session withdrawal.
     *
     * @param selectorId selector identifier
     * @param cleanup state removal callback invoked before aborting sessions
     */
    public void upstreamsRemoved(final String selectorId, final Runnable cleanup) {
        if (Objects.isNull(selectorId)) {
            return;
        }
        final List<Session> affected;
        synchronized (this) {
            cleanup.run();
            upstreamFingerprints.remove(selectorId);
            affected = sessions.stream()
                    .filter(session -> selectorId.equals(session.selectorId))
                    .toList();
        }
        retire(affected, true);
    }

    private void retireMatching(final Predicate<Session> predicate, final boolean force) {
        final List<Session> affected;
        synchronized (this) {
            affected = sessions.stream().filter(predicate).toList();
        }
        retire(affected, force);
    }

    private void retire(final List<Session> affected, final boolean force) {
        // Cancellation can invoke downstream hooks; never signal while holding the registry lock.
        for (Session session : affected) {
            if (force || graceNanos == 0) {
                session.abort();
            } else {
                session.startGrace();
            }
        }
    }

    /**
     * Count active and retiring tracked requests.
     *
     * @return occupied slots
     */
    public synchronized int size() {
        return sessions.size();
    }

    /**
     * Sample retiring session count and nearest remaining grace without exposing route identifiers.
     *
     * @return current retirement gauges
     */
    public synchronized DivideStreamRetirementMetrics.Snapshot snapshot() {
        long now = System.nanoTime();
        long remaining = graceNanos;
        int retiring = 0;
        for (Session session : sessions) {
            if (Objects.nonNull(session.timer)) {
                retiring++;
                remaining = Math.min(remaining, session.deadline - now);
            }
        }
        long millis = retiring == 0 ? 0L : TimeUnit.NANOSECONDS.toMillis(Math.max(0L, remaining));
        return new DivideStreamRetirementMetrics.Snapshot(retiring, millis);
    }

    @Override
    public void close() {
        synchronized (this) {
            closed = true;
        }
        retireMatching(session -> true, true);
        metrics.close();
    }

    private static String canonicalJson(final String raw) {
        if (Objects.isNull(raw) || raw.isBlank()) {
            return "";
        }
        try {
            return canonicalize(JsonParser.parseString(raw)).toString();
        } catch (RuntimeException ignored) {
            return raw.trim();
        }
    }

    private static JsonElement canonicalize(final JsonElement element) {
        if (element.isJsonObject()) {
            JsonObject sorted = new JsonObject();
            Map<String, JsonElement> entries = new TreeMap<>();
            for (Map.Entry<String, JsonElement> entry : element.getAsJsonObject().entrySet()) {
                entries.put(entry.getKey(), canonicalize(entry.getValue()));
            }
            entries.forEach(sorted::add);
            return sorted;
        }
        if (element.isJsonArray()) {
            JsonArray array = new JsonArray();
            for (JsonElement item : element.getAsJsonArray()) {
                array.add(canonicalize(item));
            }
            return array;
        }
        return element;
    }

    private static String selectorFingerprint(final SelectorData selector) {
        StringBuilder builder = new StringBuilder();
        builder.append(selector.getType()).append(FIELD_SEPARATOR)
                .append(selector.getMatchMode()).append(FIELD_SEPARATOR)
                .append(selector.getContinued()).append(FIELD_SEPARATOR)
                .append(selector.getSort()).append(FIELD_SEPARATOR)
                .append(canonicalJson(selector.getHandle())).append(FIELD_SEPARATOR);
        appendConditions(builder, selector.getConditionList());
        return builder.toString();
    }

    private static String ruleFingerprint(final RuleData rule) {
        StringBuilder builder = new StringBuilder();
        builder.append(rule.getMatchMode()).append(FIELD_SEPARATOR)
                .append(rule.getSort()).append(FIELD_SEPARATOR)
                .append(canonicalJson(rule.getHandle())).append(FIELD_SEPARATOR);
        appendConditions(builder, rule.getConditionDataList());
        return builder.toString();
    }

    private static void appendConditions(final StringBuilder builder, final List<ConditionData> conditions) {
        if (Objects.isNull(conditions) || conditions.isEmpty()) {
            return;
        }
        for (ConditionData condition : conditions) {
            if (Objects.isNull(condition)) {
                continue;
            }
            builder.append(condition.getParamType()).append('=')
                    .append(condition.getOperator()).append(':')
                    .append(condition.getParamName()).append(':')
                    .append(condition.getParamValue()).append(';');
        }
    }

    private static String upstreamsFingerprint(final List<Upstream> upstreams) {
        if (Objects.isNull(upstreams) || upstreams.isEmpty()) {
            return "";
        }
        return upstreams.stream()
                .filter(Objects::nonNull)
                .map(DivideStreamRetirement::upstreamEntry)
                .sorted(Comparator.naturalOrder())
                .reduce((left, right) -> left + ";" + right)
                .orElse("");
    }

    private static String upstreamEntry(final Upstream upstream) {
        Map<String, String> labels = Objects.isNull(upstream.getLabels()) ? Map.of() : new TreeMap<>(upstream.getLabels());
        return upstream.getProtocol() + FIELD_SEPARATOR
                + upstream.getUrl() + FIELD_SEPARATOR
                + upstream.getWeight() + FIELD_SEPARATOR
                + upstream.isStatus() + FIELD_SEPARATOR
                + upstream.isGray() + FIELD_SEPARATOR
                + upstream.isDraining() + FIELD_SEPARATOR
                + upstream.isReady() + FIELD_SEPARATOR
                + labels;
    }

    private record RevisionSnapshot(String pluginConfig, String selector, String upstreams, String rule) {
    }

    private final class Session implements AutoCloseable {

        private final Sinks.Empty<Void> stop = Sinks.empty();

        private final String namespace;

        private final String selectorId;

        private final String ruleId;

        private final RevisionSnapshot revision;

        private Disposable timer;

        private long deadline;

        private boolean stopping;

        private Session(final String namespace, final String selectorId, final String ruleId, final RevisionSnapshot revision) {
            this.namespace = namespace;
            this.selectorId = selectorId;
            this.ruleId = ruleId;
            this.revision = revision;
        }

        private boolean matchesSelector(final SelectorData selector) {
            return Objects.equals(namespace, selector.getNamespaceId()) && Objects.equals(selectorId, selector.getId());
        }

        private boolean matchesRule(final RuleData rule) {
            boolean sameNamespace = Objects.equals(namespace, rule.getNamespaceId());
            boolean sameOwner = Objects.equals(selectorId, rule.getSelectorId()) && Objects.equals(ruleId, rule.getId());
            return sameNamespace && sameOwner;
        }

        private boolean matchesUpstreamScope(final String discoveryNamespace, final String targetSelectorId) {
            if (!Objects.equals(selectorId, targetSelectorId)) {
                return false;
            }
            return Objects.isNull(discoveryNamespace) || Objects.isNull(namespace) || discoveryNamespace.equals(namespace);
        }

        private void startGrace() {
            synchronized (DivideStreamRetirement.this) {
                if (sessions.contains(this) && !stopping && Objects.isNull(timer)) {
                    deadline = System.nanoTime() + graceNanos;
                    timer = Schedulers.parallel().schedule(this::abort, graceNanos, TimeUnit.NANOSECONDS);
                }
            }
        }

        private void abort() {
            synchronized (DivideStreamRetirement.this) {
                if (stopping || !sessions.contains(this)) {
                    return;
                }
                stopping = true;
            }
            stop.tryEmitError(new StreamRetirementException(STREAM_RETIRED));
        }

        @Override
        public void close() {
            synchronized (DivideStreamRetirement.this) {
                if (sessions.remove(this) && Objects.nonNull(timer)) {
                    timer.dispose();
                }
            }
        }
    }
}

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

package org.apache.shenyu.plugin.mcp.server.handler;

import com.google.gson.JsonArray;
import com.google.gson.JsonElement;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.metrics.McpSessionRetirementMetrics;
import org.apache.shenyu.plugin.mcp.server.manager.ShenyuMcpServerManager.RetiredMcpServer;
import org.springframework.http.HttpHeaders;
import org.springframework.http.HttpStatus;
import org.springframework.http.MediaType;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.Disposable;
import reactor.core.publisher.Mono;
import reactor.core.publisher.Sinks;
import reactor.core.scheduler.Schedulers;

import java.nio.charset.StandardCharsets;
import java.time.Duration;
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
 * Tracks live MCP Server SSE streams, in-flight Streamable HTTP requests, and detached server generations
 * across configuration reloads and explicit withdrawals.
 */
public final class McpSessionRetirement implements AutoCloseable {

    private static final String ADMISSION_UNAVAILABLE_BODY = "{\"error\":{\"code\":-32000,\"message\":\"MCP session admission unavailable\"}}";

    private static final String SESSION_RETIRED_BODY = "{\"error\":{\"code\":-32000,\"message\":\"MCP session retired\"}}";

    private static final String FIELD_SEPARATOR = "|";

    private final Set<Session> sessions = new HashSet<>();

    private final Set<RetiredServer> retiredServers = new HashSet<>();

    // Legacy plugin/selector rows can carry a null namespace.
    private final Map<String, String> pluginConfigs = new HashMap<>();

    private final Map<SelectorKey, Map<String, String>> activeRulesBySelector = new HashMap<>();

    private final long graceNanos;

    private final int maxSessions;

    private final McpSessionRetirementMetrics metrics;

    private boolean closed;

    /**
     * Create a bounded MCP session retirement registry for one gateway instance.
     *
     * @param grace time allowed for existing sessions after the first ordinary replacement, zero for immediate expiry
     * @param maxSessions maximum concurrent tracked MCP streams and Streamable HTTP calls per gateway
     */
    public McpSessionRetirement(final Duration grace, final int maxSessions) {
        Objects.requireNonNull(grace, "grace");
        if (grace.isNegative() || maxSessions <= 0) {
            throw new IllegalArgumentException("MCP session retirement requires non-negative grace and positive max-sessions");
        }
        try {
            this.graceNanos = grace.toNanos();
        } catch (ArithmeticException ex) {
            throw new IllegalArgumentException("MCP session retirement grace exceeds supported duration range", ex);
        }
        this.maxSessions = maxSessions;
        this.metrics = McpSessionRetirementMetrics.register(this::snapshot);
    }

    /**
     * Admit and track an MCP SSE stream or Streamable HTTP request under bounded capacity and reload grace.
     *
     * @param exchange current server exchange
     * @param selector matched MCP selector
     * @param rule matched MCP rule, or null
     * @param request MCP request or stream execution pipeline
     * @return tracked execution lifetime bounded by configuration retirement
     */
    public Mono<Void> track(final ServerWebExchange exchange, final SelectorData selector,
                            final RuleData rule, final Supplier<Mono<Void>> request) {
        return Mono.defer(() -> {
            final Session session = tryAdmit(selector, rule);
            if (Objects.isNull(session)) {
                return rejectUnavailable(exchange, ADMISSION_UNAVAILABLE_BODY);
            }
            return Mono.firstWithSignal(session.stop.asMono(), Mono.defer(request))
                    .onErrorResume(RetiredSignal.class, ignored -> handleRetired(exchange))
                    .doFinally(signal -> session.close());
        });
    }

    private Session tryAdmit(final SelectorData selector, final RuleData rule) {
        String selectorFp = selectorFingerprint(selector);
        String ruleId = Objects.isNull(rule) ? null : rule.getId();
        synchronized (this) {
            if (closed || sessions.size() >= maxSessions) {
                return null;
            }
            String namespace = selector.getNamespaceId();
            SelectorKey key = new SelectorKey(namespace, selector.getId());
            Map<String, String> rulesSnapshot = activeRulesBySelector.getOrDefault(key, Map.of());
            RevisionSnapshot revision = new RevisionSnapshot(
                    pluginConfigs.getOrDefault(namespace, ""),
                    selectorFp,
                    rulesFingerprint(rulesSnapshot),
                    Set.copyOf(rulesSnapshot.keySet()));
            Session session = new Session(namespace, selector.getId(), ruleId, revision);
            sessions.add(session);
            return session;
        }
    }

    private Mono<Void> handleRetired(final ServerWebExchange exchange) {
        if (exchange.getResponse().isCommitted()) {
            return Mono.empty();
        }
        HttpHeaders headers = exchange.getResponse().getHeaders();
        headers.remove(HttpHeaders.CONTENT_ENCODING);
        headers.remove(HttpHeaders.CONTENT_TYPE);
        headers.remove(HttpHeaders.CONTENT_LENGTH);
        return rejectUnavailable(exchange, SESSION_RETIRED_BODY);
    }

    private Mono<Void> rejectUnavailable(final ServerWebExchange exchange, final String bodyJson) {
        exchange.getResponse().setStatusCode(HttpStatus.SERVICE_UNAVAILABLE);
        exchange.getResponse().getHeaders().setContentType(MediaType.APPLICATION_JSON);
        byte[] bytes = bodyJson.getBytes(StandardCharsets.UTF_8);
        return exchange.getResponse().writeWith(Mono.just(exchange.getResponse().bufferFactory().wrap(bytes)));
    }

    /**
     * Handle an MCP Server plugin update. Disabling forces immediate withdrawal; changed config starts grace.
     *
     * @param pluginData synchronized plugin row
     */
    public void pluginUpdated(final PluginData pluginData) {
        if (Objects.isNull(pluginData)) {
            return;
        }
        if (Boolean.FALSE.equals(pluginData.getEnabled())) {
            pluginWithdrawn(pluginData.getNamespaceId());
            return;
        }
        String namespace = pluginData.getNamespaceId();
        String nextConfig = canonicalJson(pluginData.getConfig());
        final List<Session> affected;
        synchronized (this) {
            pluginConfigs.put(namespace, nextConfig);
            affected = sessions.stream()
                    .filter(session -> Objects.equals(namespace, session.namespace))
                    .filter(session -> !Objects.equals(nextConfig, session.revision.pluginConfig()))
                    .toList();
        }
        retire(affected, false);
    }

    /**
     * Immediately withdraw all tracked sessions and retiring transports in a removed or disabled namespace.
     *
     * @param namespaceId withdrawn namespace
     */
    public void pluginWithdrawn(final String namespaceId) {
        final List<Session> affectedSessions;
        final List<RetiredServer> affectedServers;
        synchronized (this) {
            pluginConfigs.remove(namespaceId);
            activeRulesBySelector.keySet().removeIf(key -> Objects.equals(namespaceId, key.namespace()));
            affectedSessions = sessions.stream()
                    .filter(session -> Objects.equals(namespaceId, session.namespace))
                    .toList();
            affectedServers = retiredServers.stream()
                    .filter(server -> Objects.equals(namespaceId, server.namespace))
                    .toList();
        }
        forceCloseServers(affectedServers);
        retire(affectedSessions, true);
    }

    /**
     * Handle an MCP selector update. Disabled selectors withdraw immediately; changed selectors start grace.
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
     * Immediately withdraw all tracked sessions and retiring transports belonging to a removed or disabled selector.
     *
     * @param selector removed or disabled selector
     */
    public void selectorRemoved(final SelectorData selector) {
        if (Objects.isNull(selector) || Objects.isNull(selector.getId())) {
            return;
        }
        final List<Session> affectedSessions;
        final List<RetiredServer> affectedServers;
        synchronized (this) {
            activeRulesBySelector.remove(new SelectorKey(selector.getNamespaceId(), selector.getId()));
            affectedSessions = sessions.stream().filter(session -> session.matchesSelector(selector)).toList();
            affectedServers = retiredServers.stream()
                    .filter(server -> server.matches(selector.getNamespaceId(), selector.getId()))
                    .toList();
        }
        forceCloseServers(affectedServers);
        retire(affectedSessions, true);
    }

    /**
     * Handle an MCP tool rule update. Disabled rules withdraw immediately; changed or added rules start grace.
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
        SelectorKey key = new SelectorKey(rule.getNamespaceId(), rule.getSelectorId());
        String ruleFp = ruleFingerprint(rule);
        final List<Session> affected;
        synchronized (this) {
            Map<String, String> rules = activeRulesBySelector.computeIfAbsent(key, ignored -> new HashMap<>());
            rules.put(rule.getId(), ruleFp);
            String nextRulesFp = rulesFingerprint(rules);
            affected = sessions.stream()
                    .filter(session -> session.matchesScope(rule.getNamespaceId(), rule.getSelectorId()))
                    .filter(session -> !Objects.equals(nextRulesFp, session.revision.rules()))
                    .toList();
        }
        retire(affected, false);
    }

    /**
     * Immediately withdraw tracked sessions admitted while a deleted or disabled rule was active.
     *
     * @param rule removed or disabled rule
     */
    public void ruleRemoved(final RuleData rule) {
        if (Objects.isNull(rule) || Objects.isNull(rule.getSelectorId()) || Objects.isNull(rule.getId())) {
            return;
        }
        SelectorKey key = new SelectorKey(rule.getNamespaceId(), rule.getSelectorId());
        final List<Session> affected;
        synchronized (this) {
            Map<String, String> rules = activeRulesBySelector.get(key);
            if (Objects.nonNull(rules)) {
                rules.remove(rule.getId());
                if (rules.isEmpty()) {
                    activeRulesBySelector.remove(key);
                }
            }
            affected = sessions.stream()
                    .filter(session -> session.matchesScope(rule.getNamespaceId(), rule.getSelectorId()))
                    .filter(session -> session.dependsOnRule(rule.getId()))
                    .toList();
        }
        retire(affected, true);
    }

    /**
     * Retire a detached MCP server generation after a path or messageEndpoint replacement.
     * With positive grace, begins graceful drain bounded by one finite deadline; with zero grace or withdrawal,
     * force-closes the server immediately.
     *
     * @param namespaceId selector namespace
     * @param selectorId selector identifier
     * @param detached detached server handle, or null when no server existed
     * @param force true for immediate withdrawal
     */
    public void retireServer(final String namespaceId, final String selectorId,
                             final RetiredMcpServer detached, final boolean force) {
        if (Objects.isNull(detached)) {
            return;
        }
        if (force || graceNanos == 0) {
            detached.forceClose();
            return;
        }
        final RetiredServer entry;
        synchronized (this) {
            if (closed) {
                entry = null;
            } else {
                entry = new RetiredServer(namespaceId, selectorId, detached, System.nanoTime() + graceNanos);
                retiredServers.add(entry);
            }
        }
        if (Objects.isNull(entry)) {
            detached.forceClose();
            return;
        }
        entry.start();
    }

    private void retireMatching(final Predicate<Session> predicate, final boolean force) {
        final List<Session> affected;
        synchronized (this) {
            affected = sessions.stream().filter(predicate).toList();
        }
        retire(affected, force);
    }

    private void retire(final List<Session> affected, final boolean force) {
        // Cancellation can invoke transport close hooks; never signal while holding the registry lock.
        for (Session session : affected) {
            if (force || graceNanos == 0) {
                session.abort();
            } else {
                session.startGrace();
            }
        }
    }

    private void forceCloseServers(final List<RetiredServer> servers) {
        for (RetiredServer server : servers) {
            server.forceClose();
        }
    }

    /**
     * Count active and retiring tracked MCP sessions/requests.
     *
     * @return occupied slots
     */
    public synchronized int size() {
        return sessions.size();
    }

    /**
     * Count detached server generations currently draining within grace.
     *
     * @return draining detached servers
     */
    public synchronized int retiringServerCount() {
        return retiredServers.size();
    }

    /**
     * Sample retiring session count and nearest remaining grace without exposing route or tool identifiers.
     *
     * @return current retirement gauges
     */
    public synchronized McpSessionRetirementMetrics.Snapshot snapshot() {
        long now = System.nanoTime();
        long remaining = graceNanos;
        int retiring = 0;
        Set<SelectorKey> retiringSelectors = new HashSet<>();
        for (Session session : sessions) {
            if (Objects.nonNull(session.timer)) {
                retiring++;
                remaining = Math.min(remaining, session.deadline - now);
                retiringSelectors.add(new SelectorKey(session.namespace, session.selectorId));
            }
        }
        for (RetiredServer server : retiredServers) {
            remaining = Math.min(remaining, server.deadline - now);
            if (!retiringSelectors.contains(new SelectorKey(server.namespace, server.selectorId))) {
                retiring++;
            }
        }
        long millis = retiring == 0 ? 0L : TimeUnit.NANOSECONDS.toMillis(Math.max(0L, remaining));
        return new McpSessionRetirementMetrics.Snapshot(retiring, millis);
    }

    @Override
    public void close() {
        final List<RetiredServer> servers;
        synchronized (this) {
            closed = true;
            servers = List.copyOf(retiredServers);
        }
        forceCloseServers(servers);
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
        builder.append(rule.getName()).append(FIELD_SEPARATOR)
                .append(rule.getMatchMode()).append(FIELD_SEPARATOR)
                .append(rule.getSort()).append(FIELD_SEPARATOR)
                .append(canonicalJson(rule.getHandle())).append(FIELD_SEPARATOR);
        appendConditions(builder, rule.getConditionDataList());
        return builder.toString();
    }

    private static String rulesFingerprint(final Map<String, String> rules) {
        if (rules.isEmpty()) {
            return "";
        }
        Map<String, String> sorted = new TreeMap<>(rules);
        StringBuilder builder = new StringBuilder();
        sorted.forEach((id, fp) -> builder.append(id).append('=').append(fp).append('\n'));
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

    private record SelectorKey(String namespace, String selectorId) {
    }

    private record RevisionSnapshot(String pluginConfig, String selector, String rules, Set<String> activeRuleIds) {
    }

    private static final class RetiredSignal extends RuntimeException {

        private static final long serialVersionUID = 1L;

        private static final RetiredSignal INSTANCE = new RetiredSignal();

        private RetiredSignal() {
            super("MCP session retired", null, false, false);
        }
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
            return matchesScope(selector.getNamespaceId(), selector.getId());
        }

        private boolean matchesScope(final String targetNamespace, final String targetSelectorId) {
            return Objects.equals(namespace, targetNamespace) && Objects.equals(selectorId, targetSelectorId);
        }

        private boolean dependsOnRule(final String targetRuleId) {
            return Objects.equals(ruleId, targetRuleId) || revision.activeRuleIds().contains(targetRuleId);
        }

        private void startGrace() {
            synchronized (McpSessionRetirement.this) {
                if (sessions.contains(this) && !stopping && Objects.isNull(timer)) {
                    deadline = System.nanoTime() + graceNanos;
                    timer = Schedulers.parallel().schedule(this::abort, graceNanos, TimeUnit.NANOSECONDS);
                }
            }
        }

        private void abort() {
            synchronized (McpSessionRetirement.this) {
                if (stopping || !sessions.contains(this)) {
                    return;
                }
                stopping = true;
            }
            stop.tryEmitError(RetiredSignal.INSTANCE);
        }

        @Override
        public void close() {
            synchronized (McpSessionRetirement.this) {
                if (sessions.remove(this) && Objects.nonNull(timer)) {
                    timer.dispose();
                }
            }
        }
    }

    private final class RetiredServer {

        private final String namespace;

        private final String selectorId;

        private final RetiredMcpServer delegate;

        private final long deadline;

        private Disposable timer;

        private Disposable gracefulSubscription;

        private boolean finished;

        private RetiredServer(final String namespace, final String selectorId,
                              final RetiredMcpServer delegate, final long deadline) {
            this.namespace = namespace;
            this.selectorId = selectorId;
            this.delegate = delegate;
            this.deadline = deadline;
        }

        private boolean matches(final String targetNamespace, final String targetSelectorId) {
            return Objects.equals(namespace, targetNamespace) && Objects.equals(selectorId, targetSelectorId);
        }

        private void start() {
            synchronized (McpSessionRetirement.this) {
                if (finished) {
                    return;
                }
                timer = Schedulers.parallel().schedule(this::forceClose, graceNanos, TimeUnit.NANOSECONDS);
            }
            Disposable subscription = delegate.closeGracefully()
                    .doFinally(signal -> finish())
                    .subscribe(ignored -> {
                    }, error -> forceClose());
            synchronized (McpSessionRetirement.this) {
                if (finished) {
                    subscription.dispose();
                } else {
                    gracefulSubscription = subscription;
                }
            }
        }

        private void finish() {
            Disposable timerToDispose;
            synchronized (McpSessionRetirement.this) {
                if (finished) {
                    return;
                }
                finished = true;
                retiredServers.remove(this);
                timerToDispose = timer;
            }
            if (Objects.nonNull(timerToDispose)) {
                timerToDispose.dispose();
            }
        }

        private void forceClose() {
            Disposable timerToDispose;
            Disposable subscriptionToDispose;
            synchronized (McpSessionRetirement.this) {
                if (finished) {
                    return;
                }
                finished = true;
                retiredServers.remove(this);
                timerToDispose = timer;
                subscriptionToDispose = gracefulSubscription;
            }
            if (Objects.nonNull(timerToDispose)) {
                timerToDispose.dispose();
            }
            if (Objects.nonNull(subscriptionToDispose)) {
                subscriptionToDispose.dispose();
            }
            delegate.forceClose();
        }
    }
}

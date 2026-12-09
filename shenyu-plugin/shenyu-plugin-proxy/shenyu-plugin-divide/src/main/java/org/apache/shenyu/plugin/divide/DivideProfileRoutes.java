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

package org.apache.shenyu.plugin.divide;

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.plugin.DivideDeveloperProfiles;
import org.apache.shenyu.common.dto.convert.plugin.DivideDeveloperProfiles.SelectorPolicy;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.apache.shenyu.plugin.base.utils.UpstreamRoutingContext;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.security.authentication.AuthenticationTrustResolver;
import org.springframework.security.authentication.AuthenticationTrustResolverImpl;
import org.springframework.security.core.Authentication;
import org.springframework.util.ClassUtils;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.security.Principal;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

/**
 * The developer routing policy and discovery scope applied by one gateway.
 */
public final class DivideProfileRoutes {

    /** Default namespace for plugins constructed outside the starter. */
    public static final DivideProfileRoutes DEFAULT = new DivideProfileRoutes(Constants.SYS_DEFAULT_NAMESPACE_ID);

    private static final Logger LOG = LoggerFactory.getLogger(DivideProfileRoutes.class);

    private static final String SUBSET_OWNER = DivideProfileRoutes.class.getName();

    private static final boolean SPRING_SECURITY = ClassUtils.isPresent("org.springframework.security.core.Authentication", DivideProfileRoutes.class.getClassLoader());

    private final String namespace;

    private final Set<String> scopedDiscovery = ConcurrentHashMap.newKeySet();

    private final Map<String, Set<String>> conflictingRules = new ConcurrentHashMap<>();

    // Only conflicting rules need to remember their former selector for incremental moves.
    private final Map<String, String> ruleOwners = new HashMap<>();

    // A malformed update may not identify its selectors. Fail closed until a valid replacement.
    private volatile Map<String, SelectorPolicy> policies = Map.of();

    public DivideProfileRoutes(final String namespace) {
        this.namespace = Objects.requireNonNull(namespace);
    }

    /**
     * Replace the configured label predicates and publish the new policy.
     * @param plugin synchronized Divide configuration
     */
    public synchronized void update(final PluginData plugin) {
        if (Objects.nonNull(plugin.getNamespaceId()) && !namespace.equals(plugin.getNamespaceId())) {
            return;
        }
        Map<String, SelectorPolicy> replacement;
        try {
            DivideDeveloperProfiles parsed = DivideDeveloperProfiles.parse(plugin.getConfig());
            if (Objects.nonNull(parsed) && !namespace.equals(plugin.getNamespaceId())) {
                throw new IllegalArgumentException("Divide developer profiles have no matching gateway namespace");
            }
            replacement = Objects.isNull(parsed) ? Map.of() : parsed.getSelectors();
        } catch (IllegalArgumentException ex) {
            replace(null);
            LOG.warn("Suspended Divide routing after invalid developer profile configuration");
            throw ex;
        }
        // An unscoped legacy event cannot roll back this namespace's policy.
        if (replacement.isEmpty() && !namespace.equals(plugin.getNamespaceId())) {
            return;
        }
        replace(replacement);
    }

    /**
     * Remove a scoped policy and release its registrations.
     * @param plugin deleted Divide configuration
     */
    public synchronized void remove(final PluginData plugin) {
        if (namespace.equals(plugin.getNamespaceId())) {
            replace(Map.of());
        }
    }

    private void replace(final Map<String, SelectorPolicy> replacement) {
        Map<String, SelectorPolicy> previous = policies;
        policies = replacement;
        if (Objects.nonNull(previous)) {
            previous.keySet().stream().filter(id -> Objects.isNull(replacement) || !replacement.containsKey(id))
                    .forEach(id -> UpstreamCacheManager.getInstance().unregisterLabelSubsets(id, SUBSET_OWNER));
        }
        if (Objects.nonNull(replacement)) {
            replacement.forEach(this::register);
        }
    }

    private void register(final String id, final SelectorPolicy policy) {
        List<Map<String, String>> labels = new ArrayList<>();
        labels.add(Map.of(policy.getLabelKey(), policy.getSharedValue()));
        policy.getPersonalLabels().values().forEach(value -> labels.add(Map.of(policy.getLabelKey(), value)));
        UpstreamCacheManager.getInstance().registerLabelSubsets(id, SUBSET_OWNER, labels);
    }

    /**
     * Keep the discovery snapshot unavailable to scoped requests during application.
     * @param selectorId selector owning the discovery data
     * @param discoveryNamespace source namespace, absent on removal or invalid scope
     * @param apply application to the existing membership cache
     */
    public synchronized void applyDiscovery(final String selectorId, final String discoveryNamespace, final Runnable apply) {
        scopedDiscovery.remove(selectorId);
        apply.run();
        if (namespace.equals(discoveryNamespace)) {
            scopedDiscovery.add(selectorId);
        }
    }

    /**
     * Resolve the old membership of a conflicting rule whose UPDATE carries only its new selector.
     * @param rule incoming rule
     * @return former selector, or null for an unchanged or unknown owner
     */
    public synchronized String movedFrom(final RuleData rule) {
        if (!namespace.equals(rule.getNamespaceId())) {
            return null;
        }
        String previous = ruleOwners.get(rule.getId());
        return Objects.equals(previous, rule.getSelectorId()) ? null : previous;
    }

    /**
     * Remember enabled canary rules even when policy and rules arrive in a different order.
     * @param rule synchronized rule
     * @param conflict enabled canary or invalid rule update
     */
    public synchronized void ruleChanged(final RuleData rule, final boolean conflict) {
        String selectorId = rule.getSelectorId();
        if (Objects.isNull(selectorId) || Objects.isNull(rule.getId())) {
            return;
        }
        if (conflict) {
            ruleOwners.put(rule.getId(), selectorId);
            conflictingRules.computeIfAbsent(selectorId, ignored -> new HashSet<>()).add(rule.getId());
        } else {
            ruleOwners.remove(rule.getId(), selectorId);
            conflictingRules.computeIfPresent(selectorId, (id, rules) -> {
                rules.remove(rule.getId());
                return rules.isEmpty() ? null : rules;
            });
        }
    }

    /**
     * Remove the selector's local source records.
     * @param selectorId deleted selector
     */
    public synchronized void removeSelector(final String selectorId) {
        scopedDiscovery.remove(selectorId);
        Set<String> removed = conflictingRules.remove(selectorId);
        if (Objects.nonNull(removed)) {
            removed.forEach(ruleId -> ruleOwners.remove(ruleId, selectorId));
        }
    }

    /**
     * Restore the subset index when a selector is re-created after deletion.
     * @param selectorId restored selector
     */
    public synchronized void registerSelector(final String selectorId) {
        Map<String, SelectorPolicy> current = policies;
        if (Objects.nonNull(current) && current.containsKey(selectorId)) {
            register(selectorId, current.get(selectorId));
        }
    }

    boolean participates(final String selectorId) {
        Map<String, SelectorPolicy> current = policies;
        return Objects.isNull(current) || current.containsKey(selectorId);
    }

    Mono<CircuitBreakerCandidates> select(final ServerWebExchange exchange, final SelectorData selector, final RuleData rule,
                                           final boolean canary, final UpstreamCircuitBreaker circuitBreaker) {
        String id = selector.getId();
        Map<String, SelectorPolicy> current = policies;
        SelectorPolicy policy = Objects.isNull(current) ? null : current.get(id);
        boolean scopedRule = namespace.equals(rule.getNamespaceId()) || Constants.DEFAULT_RULE.equals(rule.getId());
        if (!scopedRule || !namespace.equals(selector.getNamespaceId()) || !id.equals(rule.getSelectorId()) || canary) {
            return Mono.just(reject(exchange, id, "invalid_configuration"));
        }
        if (Objects.isNull(policy) || !available(id, policy)) {
            return Mono.just(reject(exchange, id, "invalid_configuration"));
        }
        return exchange.<Principal>getPrincipal()
                .filter(principal -> !SPRING_SECURITY || SpringSecurityIdentity.isAuthenticated(principal))
                .mapNotNull(Principal::getName).defaultIfEmpty("")
                .map(name -> selectForPrincipal(exchange, id, policy, name, circuitBreaker));
    }

    private synchronized boolean available(final String id, final SelectorPolicy policy) {
        Map<String, SelectorPolicy> current = policies;
        return Objects.nonNull(current) && policy.equals(current.get(id)) && scopedDiscovery.contains(id) && !conflictingRules.containsKey(id);
    }

    private CircuitBreakerCandidates selectForPrincipal(final ServerWebExchange exchange, final String id,
                                                        final SelectorPolicy policy, final String principal, final UpstreamCircuitBreaker circuitBreaker) {
        String value = policy.getPersonalLabels().get(principal);
        if (Objects.nonNull(value)) {
            CircuitBreakerCandidates personal = candidates(exchange, id, policy, value, circuitBreaker);
            if (!personal.getUpstreams().isEmpty()) {
                report(exchange, id, "personal_match");
                return personal;
            }
            if (!policy.isSharedFallback()) {
                return reject(exchange, id, "strict_miss");
            }
        }
        CircuitBreakerCandidates shared = candidates(exchange, id, policy, policy.getSharedValue(), circuitBreaker);
        if (shared.getUpstreams().isEmpty()) {
            return reject(exchange, id, "shared_miss");
        }
        report(exchange, id, Objects.isNull(value) ? "shared_selection" : "shared_fallback");
        return shared;
    }

    private CircuitBreakerCandidates candidates(final ServerWebExchange exchange, final String id, final SelectorPolicy policy,
                                                 final String value, final UpstreamCircuitBreaker circuitBreaker) {
        UpstreamRoutingContext route = new UpstreamRoutingContext(id, Map.of(policy.getLabelKey(), value), labels -> currentCandidates(id, policy, labels));
        exchange.getAttributes().put(UpstreamRoutingContext.ATTRIBUTE, route);
        return CircuitBreakerCandidates.filter(id, route.currentCandidates(id), exchange.getRequest().getHeaders().getFirst(Constants.SPECIFY_DOMAIN), circuitBreaker);
    }

    // Membership and its namespace must come from the same discovery application.
    private synchronized List<Upstream> currentCandidates(final String id, final SelectorPolicy policy, final Map<String, String> labels) {
        return available(id, policy) ? UpstreamCacheManager.getInstance().findUpstreamListByLabels(id, labels) : List.of();
    }

    private CircuitBreakerCandidates reject(final ServerWebExchange exchange, final String id, final String reason) {
        report(exchange, id, reason);
        return CircuitBreakerCandidates.filter(id, List.of());
    }

    private void report(final ServerWebExchange exchange, final String id, final String reason) {
        exchange.getAttributes().put(DividePlugin.PROFILE_REASON, reason);
        LOG.debug("Divide developer routing selector={} reason={}", id, reason);
    }

    // The gateway can also supply a Principal through an authentication filter without Spring Security.
    private static final class SpringSecurityIdentity {

        private static final AuthenticationTrustResolver TRUST = new AuthenticationTrustResolverImpl();

        private static boolean isAuthenticated(final Principal principal) {
            return !(principal instanceof Authentication authentication) || TRUST.isAuthenticated(authentication);
        }
    }
}

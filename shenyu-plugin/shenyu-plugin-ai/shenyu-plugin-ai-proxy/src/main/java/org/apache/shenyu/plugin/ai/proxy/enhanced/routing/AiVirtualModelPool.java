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

package org.apache.shenyu.plugin.ai.proxy.enhanced.routing;

import org.apache.shenyu.common.dto.convert.rule.AiModelRoutingPolicy;
import org.apache.shenyu.common.dto.convert.rule.AiModelRoutingPolicy.Target;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;

import java.time.Duration;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.LongSupplier;
import java.util.function.Predicate;

/**
 * A published selector's model memberships. Only configured tenants and targets own routing state.
 */
public final class AiVirtualModelPool {

    private final Map<String, Map<String, Membership>> tenants = new HashMap<>();

    private final Map<String, Map<String, Cooldown>> tenantHealth = new HashMap<>();

    private final Map<String, Target> targets;

    private final LongSupplier nanoTime;

    public AiVirtualModelPool(final AiModelRoutingPolicy policy) {
        this(policy, null, System::nanoTime);
    }

    public AiVirtualModelPool(final AiModelRoutingPolicy policy, final AiVirtualModelPool previous) {
        this(policy, previous, Objects.isNull(previous) ? System::nanoTime : previous.nanoTime);
    }

    AiVirtualModelPool(final AiModelRoutingPolicy policy, final LongSupplier nanoTime) {
        this(policy, null, nanoTime);
    }

    private AiVirtualModelPool(final AiModelRoutingPolicy policy, final AiVirtualModelPool previous, final LongSupplier nanoTime) {
        this.nanoTime = nanoTime;
        this.targets = policy.targets();
        policy.tenants().forEach((tenant, aliases) -> {
            final Map<String, Cooldown> health = new HashMap<>();
            tenantHealth.put(tenant, health);
            final Map<String, Membership> memberships = new HashMap<>();
            aliases.forEach((alias, weights) -> {
                final List<Member> members = weights.entrySet().stream().sorted(Map.Entry.comparingByKey())
                        .map(entry -> new Member(entry.getKey(), entry.getValue(), targets.get(entry.getKey()),
                                health.computeIfAbsent(entry.getKey(), id -> inheritedHealth(tenant, id, previous)))).toList();
                memberships.put(alias, new Membership(members));
            });
            tenants.put(tenant, memberships);
        });
    }

    private Cooldown inheritedHealth(final String tenant, final String id, final AiVirtualModelPool previous) {
        if (Objects.nonNull(previous) && sameBinding(targets.get(id), previous.targets.get(id))) {
            final Cooldown health = previous.tenantHealth.getOrDefault(tenant, Map.of()).get(id);
            if (Objects.nonNull(health)) {
                return health;
            }
        }
        return new Cooldown();
    }

    private static boolean sameBinding(final Target next, final Target old) {
        if (Objects.isNull(old) || !next.enabled() || !old.enabled()) {
            return false;
        }
        return next.provider().equals(old.provider()) && next.model().equals(old.model()) && next.baseUrl().equals(old.baseUrl())
                && sameCredential(next, old);
    }

    private static boolean sameCredential(final Target next, final Target old) {
        return next.credentialRef().equals(old.credentialRef()) && next.credentialVersion().equals(old.credentialVersion());
    }

    /**
     * Resolve the alias in the authenticated tenant's grants.
     *
     * @param tenant authenticated tenant
     * @param alias requested logical model
     * @param requirements request features that must survive target selection
     * @return subscription-scoped route sharing health and weights within its configured membership
     */
    public Route route(final String tenant, final String alias, final AiModelRequirements requirements) {
        final Map<String, Membership> aliases = tenants.get(tenant);
        final Membership membership = Objects.isNull(aliases) ? null : aliases.get(alias);
        if (Objects.isNull(membership)) {
            throw new AiProxyException(AiProxyException.Kind.ACCESS_DENIED, "Model route is unavailable to this caller", null);
        }
        return new Route(membership, requirements, nanoTime);
    }

    private record Member(String id, int weight, Target target, Cooldown cooldown) {
    }

    private record Membership(List<Member> members, AtomicLong primary, AtomicLong fallback) {

        private Membership(final List<Member> members) {
            this(members, new AtomicLong(), new AtomicLong());
        }
    }

    private static final class Cooldown {

        private final AtomicReference<Long> resumeAt = new AtomicReference<>();

        private boolean available(final long now) {
            final Long deadline = resumeAt.get();
            return Objects.isNull(deadline) || now - deadline >= 0;
        }

        private void throttle(final long deadline) {
            resumeAt.updateAndGet(old -> Objects.isNull(old) || deadline - old > 0 ? deadline : old);
        }
    }

    /**
     * One subscription's fixed eligibility requirements.
     */
    public static final class Route {

        private final Membership membership;

        private final AiModelRequirements requirements;

        private final LongSupplier nanoTime;

        private Route(final Membership membership, final AiModelRequirements requirements, final LongSupplier nanoTime) {
            this.membership = membership;
            this.requirements = requirements;
            this.nanoTime = nanoTime;
        }

        /**
         * Select a primary using only currently available and authorized targets.
         *
         * @param eligible additional credential and dispatch constraints
         * @return target ID
         */
        public String select(final Predicate<String> eligible) {
            return choose(eligible, membership.primary());
        }

        /**
         * Select an alternative without advancing the primary admission sequence.
         *
         * @param eligible constraints for this fallback
         * @return target ID
         */
        public String selectFallback(final Predicate<String> eligible) {
            return choose(eligible, membership.fallback());
        }

        /**
         * Recheck an earlier choice without consuming another admission.
         *
         * @param targetId selected target
         * @return whether this target is still usable in this route
         */
        public boolean eligible(final String targetId) {
            final long now = nanoTime.getAsLong();
            return membership.members().stream().anyMatch(member -> member.id().equals(targetId)
                    && matches(member) && member.cooldown().available(now));
        }

        /**
         * Record a provider throttle for this tenant's target.
         *
         * @param targetId target which actually returned a throttle
         */
        public void throttled(final String targetId) {
            throttled(targetId, Duration.ZERO);
        }

        /**
         * Honor a positive vendor retry delay within the maximum supported cooldown.
         *
         * @param targetId target which actually returned the throttle
         * @param retryAfter decoded provider delay, if present
         */
        public void throttled(final String targetId, final Duration retryAfter) {
            final Duration maximum = Duration.ofMillis(AiModelRoutingPolicy.MAX_COOLDOWN_MILLIS);
            final Duration requested = Objects.isNull(retryAfter) || retryAfter.isNegative() ? Duration.ZERO : retryAfter;
            final long delay = requested.compareTo(maximum) >= 0 ? maximum.toNanos() : requested.toNanos();
            membership.members().stream().filter(member -> member.id().equals(targetId)).findFirst()
                    .ifPresent(member -> member.cooldown().throttle(nanoTime.getAsLong()
                            + Math.max(delay, TimeUnit.MILLISECONDS.toNanos(member.target().cooldownMillis()))));
        }

        private boolean matches(final Member member) {
            return member.target().enabled() && requirements.supportedBy(member.target());
        }

        private String choose(final Predicate<String> eligible, final AtomicLong cursor) {
            final List<Member> compatible = membership.members().stream().filter(this::matches).toList();
            if (compatible.isEmpty() && membership.members().stream().anyMatch(member -> member.target().enabled())) {
                throw new AiProxyException(AiProxyException.Kind.REQUEST, "No granted target supports the requested features", null);
            }
            final long now = nanoTime.getAsLong();
            final List<Member> available = new ArrayList<>();
            long total = 0;
            for (Member member : compatible) {
                if (member.cooldown().available(now) && eligible.test(member.id())) {
                    available.add(member);
                    total += member.weight();
                }
            }
            if (available.isEmpty()) {
                throw new AiProxyException(AiProxyException.Kind.ROUTE_UNAVAILABLE, "No model target is available", null);
            }
            long ticket = Math.floorMod(cursor.getAndIncrement(), total);
            for (Member member : available) {
                ticket -= member.weight();
                if (ticket < 0) {
                    return member.id();
                }
            }
            throw new IllegalStateException("Invalid model pool weight");
        }
    }
}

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

import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.dto.convert.rule.AiModelRoutingPolicy;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiModelTargetCredentials;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.ShenyuAiRequest;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiAttemptPlan;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiExchangePlanner;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiPreparedExchange;
import org.apache.shenyu.plugin.api.credential.PreparedOutboundCredential;

import java.time.Duration;
import java.util.HashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;

/** The policy revision, authorized route and credential leases for one logical invocation. */
public final class AiRoutedCall implements AutoCloseable {

    private final AiModelTargetCredentials snapshot;

    private final AiVirtualModelPool.Route route;

    private final AiCommonConfig defaults;

    private final AiExchangePlanner planner;

    private final String tenant;

    private final String alias;

    private final String primary;

    private final Map<String, PreparedOutboundCredential.Lease> leases = new HashMap<>();

    private String alternate;

    private String current;

    private boolean closed;

    /**
     * Select the first healthy, authorized target without changing the caller's protocol.
     * @param snapshot selector revision and prepared target credentials
     * @param route tenant and capability-filtered pool
     * @param defaults request-local generation settings and client protocol
     * @param planner existing planner and provider registry
     * @param identity authorized tenant and alias
     */
    public AiRoutedCall(final AiModelTargetCredentials snapshot, final AiVirtualModelPool.Route route, final AiCommonConfig defaults,
                        final AiExchangePlanner planner, final Identity identity) {
        this.snapshot = snapshot;
        this.route = route;
        this.defaults = defaults;
        this.planner = planner;
        this.tenant = identity.tenant();
        this.alias = identity.alias();
        primary = route.select(this::authorized);
        current = primary;
    }

    /**
     * Get the selected primary configuration with its own credential.
     * @return the selected primary configuration with its own credential
     */
    public AiCommonConfig primary() {
        return bind(primary);
    }

    /**
     * Resolve replay capability for an alternative before consuming a retryable response body.
     * @param operation decoded operation
     * @return fallback metadata when another authorized target remains eligible
     */
    public Optional<AiAttemptPlan.FallbackPlan> fallback(final ShenyuAiRequest.Operation operation) {
        if (Objects.isNull(alternate) || !targetEligible(alternate)) {
            try {
                alternate = route.selectFallback(id -> !id.equals(primary) && authorized(id));
            } catch (AiProxyException error) {
                if (error.getKind() != AiProxyException.Kind.ROUTE_UNAVAILABLE) {
                    throw error;
                }
                return Optional.empty();
            }
        }
        AiCommonConfig config = settings(alternate);
        return Optional.of(new AiAttemptPlan.FallbackPlan(config, planner.providerDeclaredReplaySafe(config, operation)));
    }

    /**
     * Get the credential-bound fallback selected for the pending transition.
     * @param operation admitted operation
     * @return the credential-bound fallback selected for the pending transition
     */
    public AiCommonConfig beginFallback(final ShenyuAiRequest.Operation operation) {
        if (Objects.nonNull(alternate) && !targetEligible(alternate)) {
            boolean approvedReplaySafe = planner.providerDeclaredReplaySafe(settings(alternate), operation);
            alternate = route.selectFallback(id -> !id.equals(primary) && authorized(id)
                    && (!approvedReplaySafe || planner.providerDeclaredReplaySafe(settings(id), operation)));
        }
        requireEligible(alternate);
        current = alternate;
        return bind(current);
    }

    /**
     * Get whether a fresh attempt can use the currently selected target.
     * @return whether a fresh attempt can use the currently selected target
     */
    public boolean eligible() {
        return targetEligible(current);
    }

    /**
     * Record upstream throttling at headers, even when the replay policy forbids another attempt.
     * @param retryAfter parsed vendor delay, or null when unavailable
     */
    public void throttled(final Duration retryAfter) {
        route.throttled(current, retryAfter);
    }

    /**
     * Check the effective wire model after provider preparation and recheck current grants at dispatch.
     * @param prepared final provider request
     */
    public void verifyDispatch(final AiPreparedExchange prepared) {
        requireEligible(current);
        AiModelRoutingPolicy.Target target = snapshot.policy().targets().get(current);
        boolean identityMatches = target.model().equals(prepared.selectedModel()) && target.provider().equalsIgnoreCase(prepared.providerName());
        if (!identityMatches || !prepared.clientProtocol().equals(prepared.targetProtocol())) {
            throw new AiProxyException(AiProxyException.Kind.ROUTE_UNAVAILABLE, "AI provider request does not match its model grant", null);
        }
    }

    /**
     * Attach route identifiers to the existing actual-attempt context.
     * @param context trusted request and actual upstream model
     * @return enriched observation
     */
    public AgentRequestContext describe(final AgentRequestContext context) {
        return context.withModelRoute(alias, current, snapshot.policy().revision());
    }

    private boolean targetEligible(final String id) {
        return Objects.nonNull(id) && authorized(id) && route.eligible(id);
    }

    private boolean authorized(final String id) {
        return snapshot.permits(tenant, alias, id) && snapshot.available(id);
    }

    private void requireEligible(final String id) {
        if (!targetEligible(id)) {
            throw new AiProxyException(AiProxyException.Kind.ROUTE_UNAVAILABLE, "AI model target is unavailable", null);
        }
    }

    private AiCommonConfig settings(final String id) {
        AiModelRoutingPolicy.Target target = snapshot.policy().targets().get(id);
        AiCommonConfig config = new AiCommonConfig(defaults);
        config.setProvider(target.provider());
        config.setBaseUrl(target.baseUrl());
        config.setModel(target.model());
        config.setApiKey(null);
        return config;
    }

    private synchronized AiCommonConfig bind(final String id) {
        if (closed) {
            throw new AiProxyException(AiProxyException.Kind.ROUTE_UNAVAILABLE, "AI model invocation is closed", null);
        }
        requireEligible(id);
        AiCommonConfig config = settings(id);
        PreparedOutboundCredential.Lease lease = leases.computeIfAbsent(id, snapshot::acquire);
        return lease.apply(key -> {
            config.setApiKey(key);
            return config;
        });
    }

    @Override
    public synchronized void close() {
        closed = true;
        leases.values().forEach(PreparedOutboundCredential.Lease::close);
        leases.clear();
    }

    /**
     * Admission key from the validated request.
     * @param tenant authenticated tenant
     * @param alias logical model
     */
    public record Identity(String tenant, String alias) { }
}

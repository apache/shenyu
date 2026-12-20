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

package org.apache.shenyu.plugin.agent.gateway.governance;

import org.apache.shenyu.common.governance.AgentGovernanceDecision;
import org.apache.shenyu.common.governance.AgentGovernanceShadowLedger;
import org.apache.shenyu.common.governance.AgentGovernanceDecisionRouter;
import org.apache.shenyu.common.governance.AgentGovernanceText;
import org.apache.shenyu.common.audit.AgentGovernanceAuditAdapter;
import org.apache.shenyu.common.audit.AgentInvocationAuditObserver;
import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AgentRuntimeMetrics;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import reactor.core.publisher.Mono;
import reactor.util.context.ContextView;

import java.time.Instant;
import java.util.Objects;
import java.util.UUID;

/** Applies one immutable MCP quota policy at the actual tool execution boundary. */
public final class AgentMcpQuotaGovernor {

    private static final Logger LOG = LoggerFactory.getLogger(AgentMcpQuotaGovernor.class);

    private static final int MAX_IDENTITY_CHARACTERS = 256;

    private final AgentMcpQuotaConfig config;

    private final AgentMcpQuotaStore store;

    private final AgentRuntimeMetrics metrics;

    private final AgentInvocationAuditObserver audit;

    private final String policyVersion;

    private final String ledgerGeneration;

    private final AgentGovernanceShadowLedger shadowLedger;

    public AgentMcpQuotaGovernor(final AgentMcpQuotaConfig config, final AgentMcpQuotaStore store,
                                 final AgentRuntimeMetrics metrics, final String policyVersion) {
        this(config, store, metrics, policyVersion, null);
    }

    /** Create a governor with an optional metadata-only decision audit sink.
     *
     * @param config immutable policy snapshot
     * @param store distributed atomic admission backend
     * @param metrics fallback closed-label metrics port
     * @param policyVersion deployment-owned policy version
     * @param audit optional application-owned decision audit sink
     */
    public AgentMcpQuotaGovernor(final AgentMcpQuotaConfig config, final AgentMcpQuotaStore store,
                                 final AgentRuntimeMetrics metrics, final String policyVersion,
                                 final AgentInvocationAuditObserver audit) {
        this.config = Objects.requireNonNull(config, "config");
        this.store = Objects.requireNonNull(store, "store");
        this.metrics = Objects.isNull(metrics) ? AgentRuntimeMetrics.NOOP : metrics;
        this.audit = audit;
        this.policyVersion = bounded(policyVersion, "policyVersion");
        this.ledgerGeneration = UUID.randomUUID().toString();
        this.shadowLedger = new AgentGovernanceShadowLedger(ledgerGeneration, config.getConcurrencyLimit());
    }

    /** Wrap an execution with atomic admission and idempotent lease release.
     *
     * @param <T> execution result
     * @param tenant trusted tenant
     * @param subject trusted subject
     * @param correlationId request correlation id
     * @param configurationVersion immutable rule generation
     * @param execution actual tool execution
     * @return governed result
     */
    public <T> Mono<T> withQuota(final String tenant, final String subject, final String correlationId,
                                 final long configurationVersion, final Mono<T> execution) {
        return withQuota(new QuotaRequest(tenant, subject, correlationId, configurationVersion, null), execution);
    }

    /**
     * Admit only identities and deadlines that can be represented by this policy.
     * @param <T> execution result
     * @param request trusted identity and request facts
     * @param execution actual deferred execution
     * @return governed result
     */
    public <T> Mono<T> withQuota(final QuotaRequest request, final Mono<T> execution) {
        Objects.requireNonNull(request, "request");
        Objects.requireNonNull(execution, "execution");
        String normalizedCorrelation = bounded(request.correlationId(), "correlationId");
        String configuration = Long.toString(request.configurationVersion());
        return Mono.deferContextual(context -> Mono.just(new GovernorContext(context)))
                .flatMap(governorContext -> {
                    Instant effectiveTime = Instant.now();
                    AgentRuntimeMetrics selectedMetrics = governorContext.metrics == AgentRuntimeMetrics.NOOP
                            ? metrics : governorContext.metrics;
                    AgentRequestContext requestContext = governorContext.requestContext;
                    if (!validIdentities(request.tenant(), request.subject())) {
                        AgentGovernanceDecision rejected = router(configuration).mandatoryDeny(normalizedCorrelation, effectiveTime,
                                AgentGovernanceDecision.Reason.AUTHENTICATION_REJECTED);
                        report(rejected, selectedMetrics, requestContext);
                        return Mono.error(new AgentMcpQuotaException(rejected));
                    }
                    boolean shortLease = Objects.nonNull(request.deadline())
                            && request.deadline().isAfter(effectiveTime.plus(config.getLeaseTtl()));
                    Mono<AgentMcpQuotaStore.Admission> admission = shortLease ? Mono.empty()
                            : Mono.defer(() -> store.admit(config, request.tenant(), request.subject(), normalizedCorrelation, effectiveTime));
                    // Only admission failures belong to the policy. A tool error must never replay execution.
                    return admission.materialize().flatMap(signal -> {
                        AgentGovernanceDecision decision = signal.hasValue()
                                ? decision(signal.get(), normalizedCorrelation, configuration, effectiveTime)
                                : policyError(!shortLease && config.isFailOpen(), normalizedCorrelation, configuration, effectiveTime);
                        report(decision, selectedMetrics, requestContext);
                        if (decision.getResult() == AgentGovernanceDecision.Result.WOULD_DENY) {
                            shadowLedger.observe(decision);
                        }
                        if (decision.deniesTraffic()) {
                            return Mono.error(new AgentMcpQuotaException(decision, signal.getThrowable()));
                        }
                        if (!signal.hasValue()) {
                            return execution;
                        }
                        return executeWithLease(request.tenant(), request.subject(), normalizedCorrelation, signal.get(), execution);
                    });
                });
    }

    /**
     * Observe isolated shadow decisions without identity or unbounded labels.
     * @return immutable bounded shadow snapshot
     */
    public AgentGovernanceShadowLedger.AgentGovernanceShadowSnapshot shadowSnapshot() {
        return shadowLedger.snapshot();
    }

    private void report(final AgentGovernanceDecision decision, final AgentRuntimeMetrics selectedMetrics, final AgentRequestContext requestContext) {
        AgentRuntimeMetrics.safely(() -> selectedMetrics.governanceDecision(decision));
        if (Objects.nonNull(requestContext) && Objects.nonNull(audit)
                && decision.getReason() != AgentGovernanceDecision.Reason.ALLOWED) {
            AgentRuntimeMetrics.safely(() -> audit.record(AgentGovernanceAuditAdapter.toEvent(requestContext, decision)));
        }
    }

    private static boolean validIdentities(final String tenant, final String subject) {
        return AgentGovernanceText.valid(tenant, MAX_IDENTITY_CHARACTERS)
                && AgentGovernanceText.valid(subject, MAX_IDENTITY_CHARACTERS);
    }

    private <T> Mono<T> executeWithLease(final String tenant, final String subject, final String correlationId,
                                        final AgentMcpQuotaStore.Admission admission, final Mono<T> execution) {
        return Mono.usingWhen(Mono.just(admission),
                ignored -> config.getMode() == AgentMcpQuotaConfig.Mode.ENFORCE ? execution.timeout(config.getLeaseTtl()) : execution,
                grant -> releaseOnce(tenant, subject, correlationId, grant.lease()),
                (grant, error) -> releaseOnce(tenant, subject, correlationId, grant.lease()),
                grant -> releaseOnce(tenant, subject, correlationId, grant.lease()));
    }

    private Mono<Boolean> releaseOnce(final String tenant, final String subject, final String correlationId, final String lease) {
        return store.release(config, tenant, subject, correlationId, lease)
                .onErrorResume(error -> store.release(config, tenant, subject, correlationId, lease)
                        .doOnError(nextError -> LOG.warn("MCP quota lease release failed twice; lease will expire by TTL, correlationId={}",
                                correlationId, nextError))
                        .onErrorComplete());
    }

    private AgentGovernanceDecision decision(final AgentMcpQuotaStore.Admission admission,
                                             final String correlationId, final String configurationVersion,
                                             final Instant effectiveTime) {
        AgentGovernanceDecision.Reason reason = admission.invocationLimited()
                ? AgentGovernanceDecision.Reason.MCP_INVOCATION_LIMIT
                : admission.concurrencyLimited() ? AgentGovernanceDecision.Reason.MCP_CONCURRENCY_LIMIT
                : AgentGovernanceDecision.Reason.ALLOWED;
        return admission.allowed() ? router(configurationVersion).allow(correlationId, effectiveTime)
                : router(configurationVersion).deny(correlationId, effectiveTime, reason);
    }

    private AgentGovernanceDecision policyError(final boolean failOpen, final String correlationId,
                                                final String configurationVersion, final Instant effectiveTime) {
        if (!failOpen) {
            return router(configurationVersion).deny(correlationId, effectiveTime, AgentGovernanceDecision.Reason.POLICY_ERROR);
        }
        return AgentGovernanceDecision.builder(AgentGovernanceDecision.Consumer.MCP_QUOTA,
                        config.getMode() == AgentMcpQuotaConfig.Mode.SHADOW
                                ? AgentGovernanceDecision.Mode.SHADOW : AgentGovernanceDecision.Mode.ENFORCE)
                .policyVersion(policyVersion).configurationVersion(configurationVersion)
                .result(AgentGovernanceDecision.Result.ALLOW).reason(AgentGovernanceDecision.Reason.POLICY_ERROR).correlationId(correlationId)
                .ledgerGeneration(ledgerGeneration).effectiveTime(effectiveTime).build();
    }

    private AgentGovernanceDecisionRouter router(final String configurationVersion) {
        return new AgentGovernanceDecisionRouter(AgentGovernanceDecision.Consumer.MCP_QUOTA,
                config.getMode() == AgentMcpQuotaConfig.Mode.SHADOW ? AgentGovernanceDecision.Mode.SHADOW : AgentGovernanceDecision.Mode.ENFORCE,
                policyVersion, configurationVersion, ledgerGeneration);
    }

    private static String bounded(final String value, final String name) {
        return AgentGovernanceText.require(value, name, AgentGovernanceText.MAX_METADATA_CHARACTERS);
    }

    private static final class GovernorContext {

        private final AgentRuntimeMetrics metrics;

        private final AgentRequestContext requestContext;

        private GovernorContext(final ContextView context) {
            AgentRuntimeMetrics requestMetrics = context.getOrDefault(AgentRuntimeMetrics.KEY, AgentRuntimeMetrics.NOOP);
            metrics = requestMetrics == AgentRuntimeMetrics.NOOP ? AgentRuntimeMetrics.NOOP : requestMetrics;
            requestContext = context.getOrDefault(AgentRequestContext.REACTOR_KEY, null);
        }
    }

    /** Trusted identity and request facts used for one quota-governed execution. */
    public record QuotaRequest(String tenant, String subject, String correlationId, long configurationVersion, Instant deadline) {
    }
}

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

package org.apache.shenyu.common.audit;

import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AgentMcpTerminalEvent;
import org.apache.shenyu.common.metrics.AgentMcpTerminalObserver;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiFallbackFacts;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.common.metrics.AiUsage;
import org.apache.shenyu.common.metrics.AiUsageSummary;

import java.util.Objects;

/** Maps existing terminal owners without another request registry or completion state machine. */
public final class AgentInvocationAuditBridge {

    private AgentInvocationAuditBridge() {
    }

    /**
     * Preserve the application observer and add independent audit delivery.
     * @param existing existing observer
     * @param audit optional audit sink
     * @return combined observer, or the existing observer when disabled
     */
    public static AiCallObserver ai(final AiCallObserver existing, final AgentInvocationAuditObserver audit) {
        if (Objects.isNull(audit)) {
            return existing;
        }
        return new AiCallObserver() {
            @Override
            public void record(final AiTerminalEvent event) {
                safely(() -> emit(audit, event.context(), new AuditPayload(event.outcome().name(), event.httpStatus(),
                        event.elapsedMillis(), null, null, null, null, null, null, event.usage(), event.usageTotals(), null)));
                if (Objects.nonNull(existing)) {
                    safely(() -> existing.record(event));
                }
            }

            @Override
            public void recordAttempt(final AiAttemptEvent event) {
                safely(() -> emit(audit, event.context(), new AuditPayload(event.outcome().name(), event.httpStatus(),
                        event.elapsedMillis(), event.attemptNumber(), event.provider(), event.clientProtocol(),
                        event.targetProtocol(), event.requestedModel(), event.resolvedModel(), event.usage(), null,
                        event.fallbackFacts())));
                if (Objects.nonNull(existing)) {
                    safely(() -> existing.recordAttempt(event));
                }
            }
        };
    }

    /**
     * Adapt MCP logical and actual execution snapshots without copying payloads.
     * @param existing existing observer
     * @param audit optional audit sink
     * @return combined observer
     */
    public static AgentMcpTerminalObserver mcp(final AgentMcpTerminalObserver existing, final AgentInvocationAuditObserver audit) {
        if (Objects.isNull(audit)) {
            return existing;
        }
        return new AgentMcpTerminalObserver() {
            @Override
            public void record(final AgentMcpTerminalEvent event) {
                safely(() -> emit(audit, event.getContext(), new AuditPayload(event.getOutcome().name(), event.getHttpStatus(),
                        event.getElapsedMillis(), null, null, null, null, null, null, null, null, null)));
                if (Objects.nonNull(existing)) {
                    safely(() -> existing.record(event));
                }
            }

            @Override
            public void recordAttempt(final AgentMcpTerminalEvent event) {
                safely(() -> emit(audit, event.getContext(), new AuditPayload(event.getOutcome().name(), event.getHttpStatus(),
                        event.getElapsedMillis(), 1, null, null, null, null, null, null, null, null)));
                if (Objects.nonNull(existing)) {
                    safely(() -> existing.recordAttempt(event));
                }
            }
        };
    }

    private static void emit(final AgentInvocationAuditObserver sink, final AgentRequestContext context, final AuditPayload payload) {
        AgentInvocationAuditEvent.Builder builder = Objects.isNull(payload.attempt())
                ? AgentInvocationAuditEvent.logical() : AgentInvocationAuditEvent.attempt(payload.attempt());
        sink.record(builder.requestId(context.getRequestId()).tenant(context.getTenant()).subject(context.getSubject()).apiKeyId(context.getApiKeyId())
                .selectorId(context.getSelectorId()).ruleId(context.getRuleId()).target(auditTarget(context.getTarget()))
                .configurationVersion(configurationVersion(context)).policyVersion(policyVersion(context))
                .decision(decision(payload.outcome()))
                .outcome(outcome(payload.outcome()))
                .reason(reason(payload.outcome(), payload.status()))
                .httpStatus(payload.status()).elapsedMillis(payload.elapsed()).provider(payload.provider())
                .clientProtocol(payload.clientProtocol()).targetProtocol(payload.targetProtocol())
                .requestedModel(payload.requestedModel()).resolvedModel(payload.resolvedModel())
                .usage(payload.usage()).usageTotals(payload.usageTotals()).fallbackFacts(payload.fallbackFacts()).build());
    }

    private static String configurationVersion(final AgentRequestContext context) {
        return Objects.isNull(context.getConfigurationVersion()) ? "unknown" : context.getConfigurationVersion().toString();
    }

    private static String policyVersion(final AgentRequestContext context) {
        return "mcp".equals(context.getTrafficType()) ? "tool-grant-intersection-v1" : "agent-ai-admission-v1";
    }

    private static AgentInvocationAuditEvent.Decision decision(final String outcome) {
        return "REJECTED".equals(outcome) || "RATE_LIMITED".equals(outcome)
                ? AgentInvocationAuditEvent.Decision.REJECTED : AgentInvocationAuditEvent.Decision.ALLOWED;
    }

    private static String outcome(final String outcome) {
        return "ERROR".equals(outcome) ? "SERVER_ERROR" : outcome;
    }

    private static String reason(final String outcome, final Integer status) {
        if ("CANCELLED".equals(outcome)) {
            return "DOWNSTREAM_CANCELLED";
        }
        if ("TIMEOUT".equals(outcome)) {
            return "DEADLINE_EXCEEDED";
        }
        if ("TOOL_ERROR".equals(outcome)) {
            return "TOOL_REPORTED_ERROR";
        }
        return Objects.isNull(status) ? "NO_RESPONSE" : "HTTP_" + status;
    }

    private static String auditTarget(final String value) {
        // Caller-supplied optional metadata must not suppress a rejection audit.
        try {
            return AgentInvocationAuditEvent.nullableText(value, "target");
        } catch (IllegalArgumentException ignored) {
            return null;
        }
    }

    private static void safely(final Runnable action) {
        try {
            action.run();
        } catch (RuntimeException ignored) {
            // Sink failures must not alter traffic or suppress another observer.
        }
    }

    /**
     * The facts one audit record carries beyond the trusted request snapshot.
     *
     * @param outcome semantic outcome name
     * @param status received status, nullable before headers
     * @param elapsed elapsed milliseconds
     * @param attempt one-based attempt number, null for a logical record
     * @param provider actual provider
     * @param clientProtocol accepted client protocol
     * @param targetProtocol provider-native protocol
     * @param requestedModel model requested by the client
     * @param resolvedModel model the attempt actually resolved
     * @param usage explicit usage snapshot
     * @param usageTotals accumulated usage across attempts
     * @param fallbackFacts facts of the fallback transition, null when the attempt started none
     */
    private record AuditPayload(String outcome, Integer status, long elapsed, Integer attempt, String provider,
                                 String clientProtocol, String targetProtocol, String requestedModel,
                                 String resolvedModel, AiUsage usage, AiUsageSummary usageTotals,
                                 AiFallbackFacts fallbackFacts) {
    }
}

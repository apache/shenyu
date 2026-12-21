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
import org.apache.shenyu.common.metrics.AiTerminalEvent;

import java.util.Objects;
import java.util.concurrent.atomic.LongAdder;

/** Maps existing terminal owners without another request registry or completion state machine. */
public final class AgentInvocationAuditBridge {

    private static final LongAdder OMITTED_METADATA = new LongAdder();

    private static final LongAdder DELIVERY_FAILURES = new LongAdder();

    private AgentInvocationAuditBridge() {
    }

    /**
     * Count omitted invalid optional fields without retaining their values.
     * @return process-wide omitted field count
     */
    public static long omittedMetadataCount() {
        return OMITTED_METADATA.sum();
    }

    /**
     * Count failed observer callbacks without retaining exception data.
     * @return process-wide callback failure count
     */
    public static long deliveryFailureCount() {
        return DELIVERY_FAILURES.sum();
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
                safely(() -> emit(audit, event.context(), event.outcome().name(), event.httpStatus(), AgentInvocationAuditEvent.logical()
                        .httpStatus(event.httpStatus()).elapsedMillis(event.elapsedMillis())
                        .usage(event.usage()).usageTotals(event.usageTotals()).retryCount(event.retryCount())
                        .downstreamFlushMillis(event.downstreamFlushMillis()).budgetFacts(event.budgetFacts())));
                if (Objects.nonNull(existing)) {
                    safely(() -> existing.record(event));
                }
            }

            @Override
            public void recordAttempt(final AiAttemptEvent event) {
                safely(() -> emit(audit, event.context(), event.outcome().name(), event.httpStatus(), AgentInvocationAuditEvent.attempt(event.attemptNumber())
                        .httpStatus(event.httpStatus()).elapsedMillis(event.elapsedMillis())
                        .provider(optionalMetadata(event.provider())).clientProtocol(optionalMetadata(event.clientProtocol()))
                        .targetProtocol(optionalMetadata(event.targetProtocol())).requestedModel(optionalMetadata(event.requestedModel()))
                        .resolvedModel(optionalMetadata(event.resolvedModel())).usage(event.usage())
                        .timing(event.timing()).fallbackFacts(event.fallbackFacts())
                        .budgetFacts(event.budgetFacts())));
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
                safely(() -> emit(audit, event.getContext(), event.getOutcome().name(), event.getHttpStatus(), AgentInvocationAuditEvent.logical()
                        .httpStatus(event.getHttpStatus()).elapsedMillis(event.getElapsedMillis())));
                if (Objects.nonNull(existing)) {
                    safely(() -> existing.record(event));
                }
            }

            @Override
            public void recordAttempt(final AgentMcpTerminalEvent event) {
                safely(() -> emit(audit, event.getContext(), event.getOutcome().name(), event.getHttpStatus(), AgentInvocationAuditEvent.attempt(1)
                        .httpStatus(event.getHttpStatus()).elapsedMillis(event.getElapsedMillis())));
                if (Objects.nonNull(existing)) {
                    safely(() -> existing.recordAttempt(event));
                }
            }
        };
    }

    /**
     * Complete the audit record with the facts every record type shares. The caller supplies the
     * record type and the facts that differ between a logical request and one actual attempt.
     *
     * @param sink audit sink
     * @param context trusted request snapshot
     * @param outcome raw semantic outcome name
     * @param status received status, nullable before headers
     * @param builder record builder prepared by the caller
     */
    private static void emit(final AgentInvocationAuditObserver sink, final AgentRequestContext context,
                             final String outcome, final Integer status, final AgentInvocationAuditEvent.Builder builder) {
        sink.record(builder.requestId(context.getRequestId()).tenant(optionalMetadata(context.getTenant())).subject(optionalMetadata(context.getSubject()))
                .apiKeyId(optionalMetadata(context.getApiKeyId())).selectorId(optionalMetadata(context.getSelectorId()))
                .ruleId(optionalMetadata(context.getRuleId())).target(auditTarget(context.getTarget()))
                .promptRevision(optionalMetadata(context.getPromptId()), optionalMetadata(context.getPromptVersion()))
                .modelRoute(auditRoute(context.getModelRoute()))
                .configurationVersion(configurationVersion(context)).policyVersion(policyVersion(context))
                .decision(decision(outcome))
                .outcome(auditOutcome(outcome))
                .reason(reason(outcome, status))
                .build());
    }

    private static AgentRequestContext.ModelRoute auditRoute(final AgentRequestContext.ModelRoute route) {
        if (Objects.isNull(route) || route.revision() <= 0) {
            return null;
        }
        return Objects.nonNull(auditTarget(route.alias())) && Objects.nonNull(auditTarget(route.targetId())) ? route : null;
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

    private static String auditOutcome(final String outcome) {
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

    private static String optionalMetadata(final String value) {
        // Omit invalid metadata, never truncate it into a different identity.
        try {
            return AgentInvocationAuditEvent.nullableText(value, "optional metadata");
        } catch (IllegalArgumentException ignored) {
            OMITTED_METADATA.increment();
            return null;
        }
    }

    private static String auditTarget(final String value) {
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
            DELIVERY_FAILURES.increment();
            // Sink failures must not alter traffic or suppress another observer.
        }
    }
}

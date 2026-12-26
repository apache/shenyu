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

package org.apache.shenyu.springboot.starter.agent.audit;

import org.apache.shenyu.common.audit.AgentInvocationAuditEvent;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.List;
import java.util.Objects;

/**
 * Default diagnostic sink. A deployment can replace it without changing agent traffic boundaries.
 */
@FunctionalInterface
public interface AgentInvocationAuditConsumer {

    AgentInvocationAuditConsumer LOGGING = AgentInvocationAuditConsumer::log;

    void accept(List<AgentInvocationAuditEvent> events);

    private static void log(final List<AgentInvocationAuditEvent> events) {
        Logger logger = LoggerFactory.getLogger("org.apache.shenyu.agent.invocation.audit");
        events.forEach(event -> logger.info(render(event)));
    }

    /**
     * Render one record as the diagnostic line.
     *
     * @param event the audited record
     * @return the rendered line
     */
    static String render(final AgentInvocationAuditEvent event) {
        final StringBuilder line = new StringBuilder(base(event));
        final String optional = optionalPrefix(event);
        if (!optional.isEmpty()) {
            line.append(' ').append(optional);
        }
        line.append(fallback(event)).append(" timestamp=").append(event.getTimestamp());
        return line.toString();
    }

    /**
     * The fields every record carries.
     *
     * @param event the audited record
     * @return the leading part of the line
     */
    private static String base(final AgentInvocationAuditEvent event) {
        return String.format("schema=%s type=%s request=%s tenant=%s subject=%s apiKeyId=%s selector=%s rule=%s "
                        + "configuration=%s policy=%s target=%s decision=%s outcome=%s reason=%s status=%s attempt=%s elapsedMs=%s "
                        + "provider=%s clientProtocol=%s targetProtocol=%s requestedModel=%s resolvedModel=%s usage=%s usageTotals=%s",
                event.getSchemaVersion(), event.getRecordType(), event.getRequestId(), event.getTenant().orElse(null),
                event.getSubject().orElse(null), event.getApiKeyId().orElse(null), event.getSelectorId().orElse(null),
                event.getRuleId().orElse(null), event.getConfigurationVersion(), event.getPolicyVersion(), event.getTarget().orElse(null),
                event.getDecision(), event.getOutcome(), event.getReason(), event.getHttpStatus().orElse(null), event.getAttempt().orElse(null),
                event.getElapsedMillis(), event.getProvider().orElse(null), event.getClientProtocol().orElse(null),
                event.getTargetProtocol().orElse(null), event.getRequestedModel().orElse(null), event.getResolvedModel().orElse(null),
                event.getUsage().orElse(null), event.getUsageTotals().orElse(null));
    }

    /**
     * Render the optional facts only when the record actually carries them. A fact that was not
     * observed stays absent and is left out entirely, so an absent fact is never read as a zero.
     *
     * <p>The facts are printed before the timestamp, so that the fields a record always carries
     * keep their fixed trailing position and a record without an optional fact still ends with
     * the timestamp.</p>
     *
     * @param event the audited record
     * @return the leading optional fragment, or an empty string
     */
    private static String optionalPrefix(final AgentInvocationAuditEvent event) {
        final StringBuilder prefix = new StringBuilder();
        event.getModelRoute().ifPresent(route -> prefix.append("logicalModel=").append(route.alias())
                .append(" modelTarget=").append(route.targetId()).append(" modelRoutingRevision=").append(route.revision()).append(' '));
        event.getPromptId().ifPresent(id -> prefix.append("promptId=").append(id).append(' '));
        event.getPromptVersion().ifPresent(version -> prefix.append("promptVersion=").append(version).append(' '));
        event.getRetryCount().ifPresent(count -> prefix.append("retryCount=").append(count).append(' '));
        event.getTiming().ifPresent(timing -> {
            if (Objects.nonNull(timing.headersMillis())) {
                prefix.append("headersMs=").append(timing.headersMillis()).append(' ');
            }
            if (Objects.nonNull(timing.firstByteMillis())) {
                prefix.append("firstByteMs=").append(timing.firstByteMillis()).append(' ');
            }
        });
        event.getDownstreamFlushMillis().ifPresent(value -> prefix.append("downstreamFlushMs=").append(value).append(' '));
        event.getBudgetFacts().ifPresent(facts -> {
            if (Objects.nonNull(facts.timeoutBudgetMillis())) {
                prefix.append("timeoutBudgetMs=").append(facts.timeoutBudgetMillis()).append(' ');
            }
            // The remaining budget is observed at a different moment than the initial one, so
            // it is appended on its own. A remaining budget of zero is printed, because a zero
            // remaining budget is a real fact that means the deadline had passed.
            if (Objects.nonNull(facts.remainingBudgetMillis())) {
                prefix.append("remainingBudgetMs=").append(facts.remainingBudgetMillis()).append(' ');
            }
        });
        return prefix.toString().stripTrailing();
    }

    /**
     * The fallback facts of the record, or an empty part when the record carries none.
     *
     * <p>The facts are only appended when the record carries them, so a record without a
     * fallback does not report the fallback fields as absent values.</p>
     *
     * @param event the audited record
     * @return the fallback part of the line, or an empty string
     */
    private static String fallback(final AgentInvocationAuditEvent event) {
        return event.getFallbackFacts().map(facts -> String.format(
                " fallbackFromProvider=%s%s fallbackToProvider=%s%s fallbackReason=%s",
                facts.fromProvider(), optionalField("fallbackFromModel", facts.fromModel()),
                facts.toProvider(), optionalField("fallbackToModel", facts.toModel()), facts.reason().name()))
                .orElse("");
    }

    private static String optionalField(final String name, final String value) {
        return Objects.isNull(value) ? "" : " " + name + "=" + value;
    }
}

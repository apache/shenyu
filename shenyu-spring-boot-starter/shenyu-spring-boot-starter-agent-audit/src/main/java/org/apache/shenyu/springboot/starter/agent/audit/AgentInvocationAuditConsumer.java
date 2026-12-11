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
import org.apache.shenyu.common.metrics.AiFallbackFacts;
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
        events.forEach(event -> logger.info("schema={} type={} request={} tenant={} subject={} apiKeyId={} selector={} rule={} "
                        + "configuration={} policy={} target={} decision={} outcome={} reason={} status={} attempt={} elapsedMs={} "
                        + "provider={} clientProtocol={} targetProtocol={} requestedModel={} resolvedModel={} usage={} usageTotals={} "
                        + "{}fallbackFromProvider={} fallbackFromModel={} fallbackToProvider={} fallbackToModel={} fallbackReason={} timestamp={}",
                event.getSchemaVersion(), event.getRecordType(), event.getRequestId(), event.getTenant().orElse(null),
                event.getSubject().orElse(null), event.getApiKeyId().orElse(null), event.getSelectorId().orElse(null),
                event.getRuleId().orElse(null), event.getConfigurationVersion(), event.getPolicyVersion(), event.getTarget().orElse(null),
                event.getDecision(), event.getOutcome(), event.getReason(), event.getHttpStatus().orElse(null), event.getAttempt().orElse(null),
                event.getElapsedMillis(), event.getProvider().orElse(null), event.getClientProtocol().orElse(null),
                event.getTargetProtocol().orElse(null), event.getRequestedModel().orElse(null), event.getResolvedModel().orElse(null),
                event.getUsage().orElse(null), event.getUsageTotals().orElse(null), optionalPrefix(event),
                fallbackFromProvider(event), fallbackFromModel(event), fallbackToProvider(event), fallbackToModel(event),
                fallbackReason(event), event.getTimestamp()));
    }

    /**
     * Render the optional facts only when the record actually carries them. A fact that was not
     * observed stays absent and is left out entirely, so an absent fact is never read as a zero.
     *
     * <p>The facts are printed before the timestamp, so that the fields a record always carries
     * keep their fixed trailing position and a record without an optional fact still ends with
     * the timestamp.</p>
     *
     * @param event audit record
     * @return the leading optional fragment, or an empty string
     */
    private static String optionalPrefix(final AgentInvocationAuditEvent event) {
        final StringBuilder prefix = new StringBuilder();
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
        return prefix.toString();
    }

    private static String fallbackFromProvider(final AgentInvocationAuditEvent event) {
        return event.getFallbackFacts().map(AiFallbackFacts::fromProvider).orElse(null);
    }

    private static String fallbackFromModel(final AgentInvocationAuditEvent event) {
        return event.getFallbackFacts().map(AiFallbackFacts::fromModel).orElse(null);
    }

    private static String fallbackToProvider(final AgentInvocationAuditEvent event) {
        return event.getFallbackFacts().map(AiFallbackFacts::toProvider).orElse(null);
    }

    private static String fallbackToModel(final AgentInvocationAuditEvent event) {
        return event.getFallbackFacts().map(AiFallbackFacts::toModel).orElse(null);
    }

    private static String fallbackReason(final AgentInvocationAuditEvent event) {
        return event.getFallbackFacts().map(facts -> facts.reason().name()).orElse(null);
    }
}

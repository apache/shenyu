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

import com.fasterxml.jackson.annotation.JsonIgnore;
import org.apache.shenyu.common.dto.AgentRequestContext.ModelRoute;
import org.apache.shenyu.common.metrics.AiAttemptTiming;
import org.apache.shenyu.common.metrics.AiBudgetFacts;
import org.apache.shenyu.common.metrics.AiFallbackFacts;
import org.apache.shenyu.common.metrics.AiUsage;
import org.apache.shenyu.common.metrics.AiUsageSummary;

import java.time.Instant;
import java.util.Objects;
import java.util.Optional;

/**
 * Immutable, credential-free invocation audit metadata. Prompts, arguments and response bodies are intentionally absent.
 */
public final class AgentInvocationAuditEvent {

    /**
     * Stable metadata contract version. Bump it only when fields or semantics change.
     *
     * <p>The version stays at 2 for the optional AI retry count: audit records are
     * backward compatible, and a consumer that does not know the field does not read
     * it. The version is shared by AI and MCP terminal records, so a bump here would
     * renumber the MCP records as well.</p>
     */
    public static final int SCHEMA_VERSION = 2;

    /** Governance record version; version 2 is reserved for usage-enriched terminal records. */
    public static final int GOVERNANCE_SCHEMA_VERSION = 3;

    private final RecordType recordType;

    private final String requestId;

    private final String tenant;

    private final String subject;

    private final String apiKeyId;

    private final String promptId;

    private final String promptVersion;

    private final String selectorId;

    private final String ruleId;

    private final String configurationVersion;

    private final String policyVersion;

    private final Decision decision;

    private final String target;

    private final transient ModelRoute modelRoute;

    private final String outcome;

    private final String reason;

    private final Integer httpStatus;

    private final Integer attempt;

    private final long elapsedMillis;

    private final String provider;

    private final String clientProtocol;

    private final String targetProtocol;

    private final String requestedModel;

    private final String resolvedModel;

    private final AiUsage usage;

    private final AiUsageSummary usageTotals;

    private final Integer retryCount;

    /**
     * Timing boundaries observed during the attempt this record describes. Absent on a logical
     * record, because the boundaries belong to one attempt.
     */
    private final AiAttemptTiming timing;

    /**
     * Elapsed milliseconds until the response bytes were handed to the downstream write path.
     * Absent on an attempt record, because the handover belongs to the logical request.
     */
    private final Long downstreamFlushMillis;

    /**
     * The transition a started fallback attempt came from. Absent on a logical record and on an
     * MCP record, because only one attempt can report the transition it started.
     */
    private final AiFallbackFacts fallbackFacts;

    /**
     * The request budget this record was produced under, and what was left of it. Absent when no
     * budget was observed.
     */
    private final AiBudgetFacts budgetFacts;

    private final Instant timestamp;

    private AgentInvocationAuditEvent(final Builder builder) {
        recordType = Objects.requireNonNull(builder.recordType, "recordType");
        requestId = text(builder.requestId, "requestId");
        tenant = nullableText(builder.tenant, "tenant");
        subject = nullableText(builder.subject, "subject");
        apiKeyId = nullableText(builder.apiKeyId, "apiKeyId");
        promptId = nullableText(builder.promptId, "promptId");
        promptVersion = nullableText(builder.promptVersion, "promptVersion");
        selectorId = nullableText(builder.selectorId, "selectorId");
        ruleId = nullableText(builder.ruleId, "ruleId");
        configurationVersion = text(builder.configurationVersion, "configurationVersion");
        policyVersion = text(builder.policyVersion, "policyVersion");
        decision = Objects.requireNonNull(builder.decision, "decision");
        target = nullableText(builder.target, "target");
        modelRoute = builder.modelRoute;
        outcome = text(builder.outcome, "outcome");
        reason = text(builder.reason, "reason");
        httpStatus = Objects.isNull(builder.httpStatus) ? null : builder.httpStatus;
        attempt = Objects.isNull(builder.attempt) ? null : builder.attempt;
        if (Objects.nonNull(attempt) && attempt < 1) {
            throw new IllegalArgumentException("attempt must be positive");
        }
        elapsedMillis = builder.elapsedMillis;
        if (elapsedMillis < 0) {
            throw new IllegalArgumentException("elapsedMillis must not be negative");
        }
        timestamp = Objects.requireNonNullElseGet(builder.timestamp, Instant::now);
        provider = nullableText(builder.provider, "provider");
        clientProtocol = nullableText(builder.clientProtocol, "clientProtocol");
        targetProtocol = nullableText(builder.targetProtocol, "targetProtocol");
        requestedModel = nullableText(builder.requestedModel, "requestedModel");
        resolvedModel = nullableText(builder.resolvedModel, "resolvedModel");
        usage = builder.usage;
        usageTotals = builder.usageTotals;
        retryCount = builder.retryCount;
        budgetFacts = builder.budgetFacts;
        if (Objects.nonNull(budgetFacts)) {
            // The budget belongs to the logical request and is observed at every attempt, so
            // both an attempt record and a logical request carry it. A governance observation
            // is not an execution result and therefore carries no budget.
            if (RecordType.GOVERNANCE == recordType) {
                throw new IllegalArgumentException("budgetFacts is not allowed on governance records");
            }
        }
        if (Objects.nonNull(retryCount)) {
            if (retryCount < 0) {
                throw new IllegalArgumentException("retryCount must not be negative");
            }
            // Only a logical request can carry a retry count: an attempt record describes one
            // attempt, and a governance observation is not an execution result.
            if (RecordType.LOGICAL != recordType) {
                throw new IllegalArgumentException("retryCount is only allowed on logical records");
            }
        }
        timing = builder.timing;
        if (Objects.nonNull(timing) && RecordType.ATTEMPT != recordType) {
            throw new IllegalArgumentException("timing is only allowed on attempt records");
        }
        downstreamFlushMillis = builder.downstreamFlushMillis;
        if (Objects.nonNull(downstreamFlushMillis)) {
            if (downstreamFlushMillis < 0) {
                throw new IllegalArgumentException("downstreamFlushMillis must not be negative");
            }
            if (RecordType.LOGICAL != recordType) {
                throw new IllegalArgumentException("downstreamFlushMillis is only allowed on logical records");
            }
        }
        fallbackFacts = builder.fallbackFacts;
        if (Objects.nonNull(fallbackFacts) && RecordType.ATTEMPT != recordType) {
            throw new IllegalArgumentException("fallbackFacts is only allowed on attempt records");
        }
    }

    public static Builder logical() {
        return new Builder(RecordType.LOGICAL);
    }

    public static Builder attempt(final int attempt) {
        return new Builder(RecordType.ATTEMPT).attempt(attempt);
    }

    /**
     * Create a policy observation, not a logical or attempt terminal result.
     * @return governance metadata builder
     */
    public static Builder governance() {
        return new Builder(RecordType.GOVERNANCE);
    }

    public RecordType getRecordType() {
        return recordType;
    }

    public String getRequestId() {
        return requestId;
    }

    public Optional<String> getTenant() {
        return Optional.ofNullable(tenant);
    }

    public Optional<String> getSubject() {
        return Optional.ofNullable(subject);
    }

    public Optional<String> getApiKeyId() {
        return Optional.ofNullable(apiKeyId);
    }

    public int getSchemaVersion() {
        return recordType == RecordType.GOVERNANCE ? GOVERNANCE_SCHEMA_VERSION : SCHEMA_VERSION;
    }

    public Optional<String> getPromptId() {
        return Optional.ofNullable(promptId);
    }

    public Optional<String> getPromptVersion() {
        return Optional.ofNullable(promptVersion);
    }

    public Optional<String> getSelectorId() {
        return Optional.ofNullable(selectorId);
    }

    public Optional<String> getRuleId() {
        return Optional.ofNullable(ruleId);
    }

    public String getConfigurationVersion() {
        return configurationVersion;
    }

    public String getPolicyVersion() {
        return policyVersion;
    }

    public Decision getDecision() {
        return decision;
    }

    public Optional<String> getTarget() {
        return Optional.ofNullable(target);
    }

    /**
     * Optional structured logging attachment, separate from the versioned serialized audit envelope.
     * @return current virtual model route when supplied by the gateway
     */
    @JsonIgnore
    public Optional<ModelRoute> getModelRoute() {
        return Optional.ofNullable(modelRoute);
    }

    public String getOutcome() {
        return outcome;
    }

    public String getReason() {
        return reason;
    }

    public Optional<Integer> getHttpStatus() {
        return Optional.ofNullable(httpStatus);
    }

    public Optional<Integer> getAttempt() {
        return Optional.ofNullable(attempt);
    }

    public long getElapsedMillis() {
        return elapsedMillis;
    }

    public Optional<String> getProvider() {
        return Optional.ofNullable(provider);
    }

    public Optional<String> getClientProtocol() {
        return Optional.ofNullable(clientProtocol);
    }

    public Optional<String> getTargetProtocol() {
        return Optional.ofNullable(targetProtocol);
    }

    public Optional<String> getRequestedModel() {
        return Optional.ofNullable(requestedModel);
    }

    public Optional<String> getResolvedModel() {
        return Optional.ofNullable(resolvedModel);
    }

    public Optional<AiUsage> getUsage() {
        return Optional.ofNullable(usage);
    }

    public Optional<AiUsageSummary> getUsageTotals() {
        return Optional.ofNullable(usageTotals);
    }

    /**
     * Retries that actually started, excluding the primary and the fallback attempt.
     * Absent when the count was not observed.
     *
     * @return the started retry count, or empty
     */
    public Optional<Integer> getRetryCount() {
        return Optional.ofNullable(retryCount);
    }

    /**
     * Timing boundaries observed during the attempt this record describes.
     * Absent when the record is not an attempt record or when no boundary was observed.
     *
     * @return the attempt timing boundaries, or empty
     */
    public Optional<AiAttemptTiming> getTiming() {
        return Optional.ofNullable(timing);
    }

    /**
     * Elapsed milliseconds until the response bytes were handed to the downstream write path.
     * Absent when the record is not a logical record or when the handover was not observed.
     *
     * @return the downstream handover boundary, or empty
     */
    public Optional<Long> getDownstreamFlushMillis() {
        return Optional.ofNullable(downstreamFlushMillis);
    }

    /**
     * The request budget this record was produced under, and what was left of it. Absent
     * when no budget was observed.
     *
     * @return the budget facts, or empty
     */
    public Optional<AiBudgetFacts> getBudgetFacts() {
        return Optional.ofNullable(budgetFacts);
    }

    /**
     * The transition a started fallback attempt came from. Absent when the attempt started
     * no fallback.
     *
     * @return the fallback facts, or empty
     */
    public Optional<AiFallbackFacts> getFallbackFacts() {
        return Optional.ofNullable(fallbackFacts);
    }

    public Instant getTimestamp() {
        return timestamp;
    }

    private static String text(final String value, final String name) {
        String result = nullableText(value, name);
        return Objects.requireNonNull(result, name);
    }

    static String nullableText(final String value, final String name) {
        if (Objects.isNull(value)) {
            return null;
        }
        if (value.isBlank() || value.length() > 256 || !value.equals(value.strip()) || value.chars().anyMatch(Character::isISOControl)) {
            throw new IllegalArgumentException(name + " must be bounded nonblank text");
        }
        return value;
    }

    public enum RecordType {
        LOGICAL,
        ATTEMPT,
        GOVERNANCE
    }

    public enum Decision {
        ALLOWED,
        REJECTED
    }

    public static final class Builder {

        private final RecordType recordType;

        private String requestId;

        private String tenant;

        private String subject;

        private String apiKeyId;

        private String promptId;

        private String promptVersion;

        private String selectorId;

        private String ruleId;

        private String configurationVersion = "unknown";

        private String policyVersion = "unknown";

        private Decision decision = Decision.ALLOWED;

        private String target;

        private ModelRoute modelRoute;

        private String outcome;

        private String reason = "UNKNOWN";

        private Integer httpStatus;

        private Integer attempt;

        private long elapsedMillis;

        private Instant timestamp;

        private String provider;

        private String clientProtocol;

        private String targetProtocol;

        private String requestedModel;

        private String resolvedModel;

        private AiUsage usage;

        private AiUsageSummary usageTotals;

        private Integer retryCount;

        private AiAttemptTiming timing;

        private Long downstreamFlushMillis;

        private AiFallbackFacts fallbackFacts;

        private AiBudgetFacts budgetFacts;

        private Builder(final RecordType recordType) {
            this.recordType = recordType;
        }

        public Builder requestId(final String value) {
            requestId = value;
            return this;
        }

        public Builder tenant(final String value) {
            tenant = value;
            return this;
        }

        public Builder subject(final String value) {
            subject = value;
            return this;
        }

        public Builder apiKeyId(final String value) {
            apiKeyId = value;
            return this;
        }

        public Builder promptRevision(final String id, final String version) {
            promptId = id;
            promptVersion = version;
            return this;
        }

        public Builder selectorId(final String value) {
            selectorId = value;
            return this;
        }

        public Builder ruleId(final String value) {
            ruleId = value;
            return this;
        }

        public Builder configurationVersion(final long value) {
            configurationVersion = Long.toString(value);
            return this;
        }

        public Builder configurationVersion(final String value) {
            configurationVersion = value;
            return this;
        }

        public Builder policyVersion(final String value) {
            policyVersion = value;
            return this;
        }

        public Builder decision(final Decision value) {
            decision = value;
            return this;
        }

        Builder modelRoute(final ModelRoute value) {
            modelRoute = value;
            return this;
        }

        public Builder target(final String value) {
            target = value;
            return this;
        }

        public Builder outcome(final String value) {
            outcome = value;
            return this;
        }

        public Builder reason(final String value) {
            reason = value;
            return this;
        }

        public Builder httpStatus(final Integer value) {
            httpStatus = value;
            return this;
        }

        private Builder attempt(final Integer value) {
            attempt = value;
            return this;
        }

        public Builder elapsedMillis(final long value) {
            elapsedMillis = value;
            return this;
        }

        public Builder timestamp(final Instant value) {
            timestamp = value;
            return this;
        }

        public Builder provider(final String value) {
            provider = value;
            return this;
        }

        public Builder clientProtocol(final String value) {
            clientProtocol = value;
            return this;
        }

        public Builder targetProtocol(final String value) {
            targetProtocol = value;
            return this;
        }

        public Builder requestedModel(final String value) {
            requestedModel = value;
            return this;
        }

        public Builder resolvedModel(final String value) {
            resolvedModel = value;
            return this;
        }

        public Builder usage(final AiUsage value) {
            usage = value;
            return this;
        }

        public Builder usageTotals(final AiUsageSummary value) {
            usageTotals = value;
            return this;
        }

        /**
         * Record the retries that actually started for this logical request.
         * @param value started retry count, or null when not observed
         * @return this builder
         */
        public Builder retryCount(final Integer value) {
            retryCount = value;
            return this;
        }

        /**
         * Record the timing boundaries observed during one attempt.
         * @param value attempt timing boundaries, or null when not observed
         * @return this builder
         */
        public Builder timing(final AiAttemptTiming value) {
            timing = value;
            return this;
        }

        /**
         * Record the handover of the response bytes to the downstream write path.
         * @param value elapsed milliseconds from the start of the logical request, or null when not observed
         * @return this builder
         */
        public Builder downstreamFlushMillis(final Long value) {
            downstreamFlushMillis = value;
            return this;
        }

        /**
         * Record the request budget this record was produced under.
         * @param value budget facts, or null when no budget was observed
         * @return this builder
         */
        public Builder budgetFacts(final AiBudgetFacts value) {
            budgetFacts = value;
            return this;
        }

        /**
         * Record the transition a started fallback attempt came from.
         * @param value fallback facts, or null when the attempt started no fallback
         * @return this builder
         */
        public Builder fallbackFacts(final AiFallbackFacts value) {
            fallbackFacts = value;
            return this;
        }

        public AgentInvocationAuditEvent build() {
            return new AgentInvocationAuditEvent(this);
        }
    }
}

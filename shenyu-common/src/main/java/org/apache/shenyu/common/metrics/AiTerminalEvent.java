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

package org.apache.shenyu.common.metrics;

import org.apache.shenyu.common.dto.AgentRequestContext;

import java.util.Objects;

/**
 * One logical terminal event after recovery and response writing. Usage belongs
 * only to the last started attempt, while usageTotals exposes bounded sums over
 * every frozen provider-reported attempt snapshot.
 * @param context final actual target and trusted request facts
 * @param outcome terminal classification
 * @param httpStatus assigned downstream status, not proof of delivery
 * @param elapsedMillis monotonic logical duration
 * @param attemptCount actual upstream attempts, zero for early rejections
 * @param usage last attempt's explicit snapshot, or unknown
 * @param usageTotals explicit cross-attempt totals and coverage counts
 * @param completion last attempt's independent completion evidence; SUCCESS alone is not model success
 * @param retryCount retries that actually started, excluding the primary and the fallback attempt; null when not observed
 * @param downstreamFlushMillis elapsed time until the response bytes were handed to the downstream write path;
 *                                null when the response was never handed over
 * @param budgetFacts the budget the request ran under and what was left of it; null when not observed
 */
public record AiTerminalEvent(AgentRequestContext context, AiCallOutcome outcome, Integer httpStatus,
                              long elapsedMillis, int attemptCount, AiUsage usage, AiUsageSummary usageTotals, AiStreamCompletion completion,
                              Integer retryCount, Long downstreamFlushMillis, AiBudgetFacts budgetFacts) {

    /**
     * Reject a negative retry count here as well as in the audit record, so one
     * invariant holds for every carrier of the count.
     */
    public AiTerminalEvent {
        if (Objects.nonNull(retryCount) && retryCount < 0) {
            throw new IllegalArgumentException("retryCount must not be negative");
        }
    }

    /**
     * Preserve the original terminal constructor, keeping unavailable per-attempt totals unknown.
     * @param context trusted request
     * @param outcome terminal classification
     * @param httpStatus assigned status
     * @param elapsedMillis elapsed time
     * @param attemptCount known attempt count
     * @param usage last attempt snapshot
     */
    public AiTerminalEvent(final AgentRequestContext context, final AiCallOutcome outcome, final Integer httpStatus,
                           final long elapsedMillis, final int attemptCount, final AiUsage usage) {
        this(context, outcome, httpStatus, elapsedMillis, attemptCount, usage,
                new AiUsageSummary(attemptCount, 0, attemptCount, null, null, null, null, 0, 0, 0, 0, 0, false), AiStreamCompletion.NOT_INSPECTED, null, null, null);
    }

    /**
     * Preserve the completion-aware constructor without inventing cross-attempt totals.
     * @param context request identity
     * @param outcome transport/HTTP outcome
     * @param httpStatus downstream status
     * @param elapsedMillis duration
     * @param attemptCount actual attempts
     * @param usage last explicit usage
     * @param completion observed stream evidence
     */
    public AiTerminalEvent(final AgentRequestContext context, final AiCallOutcome outcome, final Integer httpStatus, final long elapsedMillis,
                           final int attemptCount, final AiUsage usage, final AiStreamCompletion completion) {
        this(context, outcome, httpStatus, elapsedMillis, attemptCount, usage,
                new AiUsageSummary(attemptCount, 0, attemptCount, null, null, null, null, 0, 0, 0, 0, 0, false), completion, null, null, null);
    }

    /**
     * Preserve usage-aware callers without assuming stream completion evidence.
     * @param context request identity
     * @param outcome transport/HTTP outcome
     * @param httpStatus downstream status
     * @param elapsedMillis duration
     * @param attemptCount actual attempts
     * @param usage last explicit usage
     * @param usageTotals cross-attempt coverage and totals
     */
    public AiTerminalEvent(final AgentRequestContext context, final AiCallOutcome outcome, final Integer httpStatus, final long elapsedMillis,
                           final int attemptCount, final AiUsage usage, final AiUsageSummary usageTotals) {
        this(context, outcome, httpStatus, elapsedMillis, attemptCount, usage, usageTotals, AiStreamCompletion.NOT_INSPECTED, null, null, null);
    }

    /**
     * Preserve completion-aware callers without inventing cross-attempt totals.
     * @param context request identity
     * @param outcome transport/HTTP outcome
     * @param httpStatus downstream status
     * @param elapsedMillis duration
     * @param attemptCount actual attempts
     * @param usage last explicit usage
     * @param usageTotals cross-attempt coverage and totals
     * @param completion observed stream evidence
     */
    public AiTerminalEvent(final AgentRequestContext context, final AiCallOutcome outcome, final Integer httpStatus, final long elapsedMillis,
                           final int attemptCount, final AiUsage usage, final AiUsageSummary usageTotals, final AiStreamCompletion completion) {
        this(context, outcome, httpStatus, elapsedMillis, attemptCount, usage, usageTotals, completion, null, null, null);
    }

    /**
     * Preserve the canonical constructor that reported the retry count.
     *
     * <p>The canonical constructor of this record grew the downstream flush component, so a client
     * that was compiled against the previous signature would fail to link against it. This
     * overload keeps that signature alive and reports no observed flush duration.</p>
     *
     * @param context request identity
     * @param outcome transport/HTTP outcome
     * @param httpStatus downstream status
     * @param elapsedMillis duration
     * @param attemptCount actual attempts
     * @param usage last explicit usage
     * @param usageTotals cross-attempt coverage and totals
     * @param completion observed stream evidence
     * @param retryCount retries that actually started
     */
    public AiTerminalEvent(final AgentRequestContext context, final AiCallOutcome outcome, final Integer httpStatus, final long elapsedMillis,
                           final int attemptCount, final AiUsage usage, final AiUsageSummary usageTotals, final AiStreamCompletion completion,
                           final Integer retryCount) {
        this(context, outcome, httpStatus, elapsedMillis, attemptCount, usage, usageTotals, completion, retryCount, null, null);
    }

    /**
     * Preserve the canonical constructor that reported the downstream flush duration.
     *
     * <p>The canonical constructor of this record grew the budget component, so a client that was
     * compiled against the previous signature would fail to link against it. This overload keeps
     * that signature alive and reports no observed budget.</p>
     *
     * @param context request identity
     * @param outcome transport/HTTP outcome
     * @param httpStatus downstream status
     * @param elapsedMillis duration
     * @param attemptCount actual attempts
     * @param usage last explicit usage
     * @param usageTotals cross-attempt coverage and totals
     * @param completion observed stream evidence
     * @param retryCount retries that actually started
     * @param downstreamFlushMillis elapsed time until the response bytes were handed over
     */
    public AiTerminalEvent(final AgentRequestContext context, final AiCallOutcome outcome, final Integer httpStatus, final long elapsedMillis,
                           final int attemptCount, final AiUsage usage, final AiUsageSummary usageTotals, final AiStreamCompletion completion,
                           final Integer retryCount, final Long downstreamFlushMillis) {
        this(context, outcome, httpStatus, elapsedMillis, attemptCount, usage, usageTotals, completion, retryCount, downstreamFlushMillis, null);
    }
}

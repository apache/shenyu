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
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import reactor.core.publisher.SignalType;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;

class AiRequestObservationTest {

    @Test
    void recordsEachAttemptAndOnlyTheLastUsageWithoutSummation() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", "selector", "rule");
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        final AiRequestObservation.Attempt first = observation.startAttempt(base.withTarget("primary", "chat", null),
                AiAttemptEvent.Kind.PRIMARY, new AiAttemptRoute("openai", "openai-responses", "openai-chat", "client-alias", "upstream-model"), false);
        first.status(503);
        first.usage(new AiUsage(5L, 2L, null, 2L, Map.of("reasoning_tokens", 1L), AiUsage.Status.REPORTED));
        first.finish(SignalType.ON_COMPLETE, null);
        first.finish(SignalType.CANCEL, null);
        final AiRequestObservation.Attempt second = observation.startAttempt(base.withTarget("fallback", "chat", null),
                AiAttemptEvent.Kind.FALLBACK, new AiAttemptRoute("fallback-provider", "openai-responses", "openai-chat", "client-alias", "fallback-model"), false);
        second.status(200);
        second.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        observation.finish(SignalType.CANCEL, null);
        assertEquals(2, sink.attempts.size());
        assertEquals(AiCallOutcome.ERROR, sink.attempts.get(0).outcome());
        assertNull(sink.attempts.get(0).usage().totalTokens());
        assertEquals(1, sink.events.size());
        assertEquals(2, sink.events.get(0).attemptCount());
        assertSame(AiUsage.UNKNOWN, sink.events.get(0).usage());
        final AiUsageSummary totals = sink.events.get(0).usageTotals();
        assertEquals(5L, totals.promptTokens());
        assertEquals(2L, totals.completionTokens());
        assertEquals(2L, totals.cachedPromptTokens());
        assertEquals(1L, totals.providerCountReports());
        assertEquals(1, totals.reportedAttemptCount());
        assertEquals(1, totals.unreportedAttemptCount());
        assertEquals("fallback", sink.events.get(0).context().getTarget());
        assertEquals("openai-responses", sink.attempts.get(0).clientProtocol());
        assertEquals("openai-chat", sink.attempts.get(0).targetProtocol());
        assertEquals("client-alias", sink.attempts.get(0).requestedModel());
        assertEquals("upstream-model", sink.attempts.get(0).resolvedModel());
        assertEquals("fallback-provider", sink.attempts.get(1).provider());
    }

    @Test
    void cancelSealsActiveAttemptBeforeLogicalEventAndIgnoresLateFacts() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        final AiRequestObservation.Attempt attempt = observation.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", true);
        attempt.status(200);
        attempt.streamEvidence(AiStreamCompletion.Evidence.PENDING);
        observation.finish(SignalType.CANCEL, 200);
        attempt.usage(new AiUsage(1L, 1L, 2L, AiUsage.Status.REPORTED));
        attempt.finish(SignalType.ON_COMPLETE, null);
        observation.updateContext(base.withIdentity("late", "late"));
        assertEquals(List.of("attempt", "terminal"), sink.order);
        assertEquals(AiCallOutcome.CANCELLED, sink.attempts.get(0).outcome());
        assertEquals(AiStreamCompletion.Evidence.SOURCE_CANCELLED, sink.attempts.get(0).completion().evidence());
        assertEquals(AiStreamCompletion.Framing.NOT_INSPECTED, sink.attempts.get(0).completion().framing());
        assertEquals(AiCallOutcome.CANCELLED, sink.events.get(0).outcome());
        assertSame(AiUsage.UNKNOWN, sink.events.get(0).usage());
        assertEquals(1, sink.events.get(0).usageTotals().attemptCount());
        assertEquals(1, sink.events.get(0).usageTotals().unreportedAttemptCount());
        assertNull(observation.getContext().getTenant());
    }

    @Test
    void acceptsOnlySameRequestIdentityUpdatesAndRecordsPreExecutionRejection() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        observation.updateContext(base.withIdentity("tenant", "subject"));
        observation.updateContext(new AgentRequestContext("different", "llm", null, null));
        observation.finish(SignalType.ON_COMPLETE, 429);
        assertEquals("tenant", sink.events.get(0).context().getTenant());
        assertEquals(0, sink.events.get(0).attemptCount());
        assertEquals(AiCallOutcome.RATE_LIMITED, sink.events.get(0).outcome());
    }

    @Test
    void observerReentrancyAndFailureCannotDuplicateOrFailTerminalDelivery() {
        final AtomicReference<AiRequestObservation> owner = new AtomicReference<>();
        final List<AiTerminalEvent> events = new ArrayList<>();
        final AiCallObserver observer = new AiCallObserver() {
            @Override
            public void record(final AiTerminalEvent event) {
                events.add(event);
                owner.get().finish(SignalType.CANCEL, null);
                throw new IllegalStateException("private callback text");
            }

            @Override
            public void recordAttempt(final AiAttemptEvent event) {
                owner.get().finish(SignalType.CANCEL, null);
                throw new IllegalStateException("private callback text");
            }
        };
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        owner.set(new AiRequestObservation(observer, base));
        owner.get().startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", false);
        assertDoesNotThrow(() -> owner.get().finish(SignalType.CANCEL, null));
        assertEquals(1, events.size());
    }

    @Test
    void classifiesResponseWriteFailureAndTimeoutWithoutRetainingException() {
        final Sink sink = new Sink();
        final AiRequestObservation observation = new AiRequestObservation(sink, new AgentRequestContext("request", "llm", null, null));
        observation.error(new TimeoutException("sensitive text"));
        observation.finish(SignalType.ON_ERROR, 200);
        assertEquals(AiCallOutcome.TIMEOUT, sink.events.get(0).outcome());
        assertEquals(AiCallOutcome.ERROR, AiRequestObservation.terminalOutcome(200, AiCallOutcome.ERROR));
        assertEquals(AiCallOutcome.TIMEOUT, AiRequestObservation.terminalOutcome(504, null));
    }

    @ParameterizedTest
    @ValueSource(ints = {200, 400, 401, 429, 500, 504})
    void writeFailureAndCancellationOverrideAssignedStatus(final int status) {
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final Sink sink = new Sink();
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        observation.failure(AiCallOutcome.TIMEOUT);
        observation.error(new IllegalStateException("response write failed"));
        observation.finish(SignalType.ON_ERROR, status);
        assertEquals(AiCallOutcome.ERROR, sink.events.get(0).outcome());
        final AiRequestObservation cancelled = new AiRequestObservation(sink, base);
        cancelled.error(new IllegalStateException("response write failed"));
        cancelled.finish(SignalType.CANCEL, status);
        assertEquals(AiCallOutcome.CANCELLED, sink.events.get(1).outcome());
        final AiRequestObservation unhandled = new AiRequestObservation(sink, base);
        unhandled.finish(SignalType.ON_ERROR, status);
        assertEquals(AiCallOutcome.ERROR, sink.events.get(2).outcome());
    }

    @Test
    void downstreamDisconnectOnlyExplainsACommittedSuccessfulResponse() {
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final Sink sink = new Sink();
        final AiRequestObservation delivered = new AiRequestObservation(sink, base);
        delivered.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", true).status(200);
        delivered.downstreamDisconnected();
        delivered.finish(SignalType.ON_COMPLETE, 200);
        assertEquals(AiCallOutcome.CANCELLED, sink.events.get(0).outcome());
        assertEquals(Integer.valueOf(200), sink.events.get(0).httpStatus());
        assertEquals(AiCallOutcome.CANCELLED, sink.attempts.get(0).outcome());

        final AiRequestObservation failed = new AiRequestObservation(sink, base);
        failed.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", true).status(500);
        failed.failure(AiCallOutcome.ERROR);
        failed.downstreamDisconnected();
        failed.finish(SignalType.ON_COMPLETE, 500);
        assertEquals(AiCallOutcome.ERROR, sink.events.get(1).outcome());
        assertEquals(AiCallOutcome.ERROR, sink.attempts.get(1).outcome());

        final AiRequestObservation rejected = new AiRequestObservation(sink, base);
        rejected.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", true).status(400);
        rejected.downstreamDisconnected();
        rejected.finish(SignalType.ON_COMPLETE, 400);
        assertEquals(AiCallOutcome.REJECTED, sink.events.get(2).outcome());
        assertEquals(AiCallOutcome.REJECTED, sink.attempts.get(2).outcome());

        final AiRequestObservation timedOut = new AiRequestObservation(sink, base);
        timedOut.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", true).status(504);
        timedOut.downstreamDisconnected();
        timedOut.finish(SignalType.ON_COMPLETE, 504);
        assertEquals(AiCallOutcome.TIMEOUT, sink.events.get(3).outcome());
        assertEquals(AiStreamCompletion.Evidence.NOT_INSPECTED, sink.attempts.get(0).completion().evidence(),
                "evidence that was never inspected must not be invented");
    }

    @Test
    void writeFailureIsRecordedAndOutranksNormalCompletion() {
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final Sink sink = new Sink();
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        observation.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", true);
        observation.downstreamWriteFailed();
        observation.finish(SignalType.ON_COMPLETE, 200);
        assertEquals(AiCallOutcome.ERROR, sink.events.get(0).outcome());
        assertEquals(Integer.valueOf(200), sink.events.get(0).httpStatus());
    }

    @Test
    void disconnectEvidenceDoesNotOutliveItsAttemptOrASettledObservation() {
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final Sink sink = new Sink();
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        final AiRequestObservation.Attempt first = observation.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", true);
        first.status(200);
        observation.downstreamDisconnected();
        first.finish(SignalType.ON_COMPLETE, null);
        final AiRequestObservation.Attempt second = observation.startAttempt(base, AiAttemptEvent.Kind.FALLBACK, "openai", "openai-chat", true);
        second.status(200);
        second.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        assertEquals(AiCallOutcome.CANCELLED, sink.attempts.get(0).outcome());
        assertEquals(AiCallOutcome.SUCCESS, sink.attempts.get(1).outcome());
        assertEquals(AiCallOutcome.SUCCESS, sink.events.get(0).outcome());
        observation.downstreamDisconnected();
        observation.downstreamWriteFailed();
        assertEquals(1, sink.events.size());
    }

    @Test
    void countsOnlyRetriesThatActuallyStarted() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        final AiRequestObservation.Attempt primary = observation.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", false);
        primary.status(429);
        primary.finish(SignalType.ON_COMPLETE, null);
        final AiRequestObservation.Attempt first = observation.startAttempt(base, AiAttemptEvent.Kind.RETRY, "openai", "openai-chat", false);
        first.status(429);
        first.finish(SignalType.ON_COMPLETE, null);
        final AiRequestObservation.Attempt second = observation.startAttempt(base, AiAttemptEvent.Kind.RETRY, "openai", "openai-chat", false);
        second.status(500);
        second.finish(SignalType.ON_COMPLETE, null);
        final AiRequestObservation.Attempt fallback = observation.startAttempt(base, AiAttemptEvent.Kind.FALLBACK, "anthropic", "anthropic-messages", false);
        fallback.status(200);
        fallback.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        assertEquals(Integer.valueOf(2), sink.events.get(0).retryCount());
        assertEquals(4, sink.events.get(0).attemptCount());
        assertEquals(List.of(AiAttemptEvent.Kind.PRIMARY, AiAttemptEvent.Kind.RETRY, AiAttemptEvent.Kind.RETRY, AiAttemptEvent.Kind.FALLBACK),
                sink.attempts.stream().map(AiAttemptEvent::kind).toList());
    }

    @Test
    void aRetrySuppressedBeforeItStartedIsNotCounted() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        final AiRequestObservation.Attempt primary = observation.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", false);
        primary.status(429);
        primary.finish(SignalType.ON_COMPLETE, null);
        // The retry was decided but never started: the backoff was cancelled first.
        observation.finish(SignalType.CANCEL, null);
        assertEquals(Integer.valueOf(0), sink.events.get(0).retryCount());
        assertEquals(1, sink.events.get(0).attemptCount());
        assertEquals(AiCallOutcome.CANCELLED, sink.events.get(0).outcome());
    }

    @Test
    void aRequestThatNeverReachedAnAttemptReportsNoRetryCount() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        // The request was rejected before any upstream attempt, so the retry count was
        // never observed and must stay absent rather than being reported as zero.
        observation.failure(AiCallOutcome.REJECTED);
        observation.finish(SignalType.ON_COMPLETE, 403);
        assertNull(sink.events.get(0).retryCount());
        assertEquals(0, sink.events.get(0).attemptCount());
    }

    @Test
    void anExecutedRequestWithoutRetriesReportsZero() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        final AiRequestObservation.Attempt primary = observation.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", false);
        primary.status(200);
        primary.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        // The request executed and did not retry: zero is a real fact here.
        assertEquals(Integer.valueOf(0), sink.events.get(0).retryCount());
    }

    @Test
    void oneAttemptCarriesBothItsBoundariesAndTheFallbackTransition() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        final AiRequestObservation.Attempt attempt = observation.startAttempt(base, AiAttemptEvent.Kind.PRIMARY,
                "openai", "openai-chat", false);
        final AiFallbackFacts facts = new AiFallbackFacts("openai", "gpt-4", "anthropic", "claude",
                AiFallbackFacts.Reason.UPSTREAM_STATUS);
        attempt.status(200);
        attempt.firstUpstreamByte();
        attempt.fallbackFacts(facts);
        attempt.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        assertEquals(1, sink.attempts.size());
        final AiAttemptEvent recorded = sink.attempts.get(0);
        // The timing boundaries and the transition are two separate components of the same record.
        assertNotNull(recorded.timing());
        assertNotNull(recorded.timing().headersMillis());
        assertNotNull(recorded.timing().firstByteMillis());
        assertEquals(facts, recorded.fallbackFacts());
    }

    @Test
    void anAttemptWithoutAFallbackCarriesNoTransition() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        final AiRequestObservation.Attempt attempt = observation.startAttempt(base, AiAttemptEvent.Kind.PRIMARY,
                "openai", "openai-chat", false);
        attempt.status(200);
        attempt.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        assertEquals(1, sink.attempts.size());
        assertNull(sink.attempts.get(0).fallbackFacts());
    }

    @Test
    void anUnobservedBudgetStaysAbsent() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        final AiRequestObservation.Attempt primary = observation.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", false);
        primary.status(200);
        primary.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        // No layer published a budget, so neither record carries one: an absent budget is
        // not a zero budget.
        assertNull(sink.attempts.get(0).budgetFacts());
        assertNull(sink.events.get(0).budgetFacts());
    }

    @Test
    void theInitialBudgetIsPublishedOnceAndNeverNarrowed() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        observation.requestBudget(5_000L);
        // A later publication cannot narrow a budget an already running attempt was
        // admitted against, so the first publication wins.
        observation.requestBudget(1_000L);
        final AiRequestObservation.Attempt primary = observation.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", false);
        primary.status(200);
        primary.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        assertEquals(Long.valueOf(5_000L), sink.attempts.get(0).budgetFacts().timeoutBudgetMillis());
        assertEquals(Long.valueOf(5_000L), sink.events.get(0).budgetFacts().timeoutBudgetMillis());
    }

    @Test
    void theAdmissionRemainingBelongsToTheAttemptThatFollowsTheDecision() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        observation.requestBudget(5_000L);
        observation.admissionRemaining(4_000L);
        final AiRequestObservation.Attempt primary = observation.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", false);
        primary.status(200);
        primary.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        assertEquals(Long.valueOf(4_000L), sink.attempts.get(0).budgetFacts().remainingBudgetMillis());
        assertEquals(Long.valueOf(4_000L), sink.events.get(0).budgetFacts().remainingBudgetMillis());
    }

    @Test
    void aLaterAdmissionDecisionDoesNotRewriteTheEarlierAttempt() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        observation.requestBudget(5_000L);
        observation.admissionRemaining(4_000L);
        final AiRequestObservation.Attempt primary = observation.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", false);
        primary.status(200);
        primary.finish(SignalType.ON_COMPLETE, null);
        observation.admissionRemaining(2_000L);
        final AiRequestObservation.Attempt retry = observation.startAttempt(base, AiAttemptEvent.Kind.RETRY, "openai", "openai-chat", false);
        retry.status(200);
        retry.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        assertEquals(Long.valueOf(4_000L), sink.attempts.get(0).budgetFacts().remainingBudgetMillis());
        assertEquals(Long.valueOf(2_000L), sink.attempts.get(1).budgetFacts().remainingBudgetMillis());
        assertEquals(Long.valueOf(2_000L), sink.events.get(0).budgetFacts().remainingBudgetMillis());
    }

    @Test
    void aRemainingBudgetOfZeroIsReportedAsAnObservedFact() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        observation.requestBudget(5_000L);
        // A remaining budget of zero means the deadline had passed. That is a real fact,
        // so it is reported rather than being treated as an unobserved value.
        observation.admissionRemaining(0L);
        final AiRequestObservation.Attempt primary = observation.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", false);
        primary.status(200);
        primary.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        assertEquals(Long.valueOf(0L), sink.attempts.get(0).budgetFacts().remainingBudgetMillis(),
                "a zero remaining budget must be reported as an observed fact");
        assertEquals(Long.valueOf(0L), sink.events.get(0).budgetFacts().remainingBudgetMillis(),
                "the logical record must report the zero of the most recent decision");
    }

    @Test
    void anAttemptThatStartsWithoutANewDecisionInheritsNoRemainingBudget() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        observation.requestBudget(5_000L);
        observation.admissionRemaining(4_000L);
        final AiRequestObservation.Attempt primary = observation.startAttempt(base, AiAttemptEvent.Kind.PRIMARY, "openai", "openai-chat", false);
        primary.status(200);
        primary.finish(SignalType.ON_COMPLETE, null);
        // No new admission decision was published, so the decision that admitted the first
        // attempt was already consumed and must not be carried over to the next attempt.
        final AiRequestObservation.Attempt retry = observation.startAttempt(base, AiAttemptEvent.Kind.RETRY, "openai", "openai-chat", false);
        retry.status(200);
        retry.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        assertNull(sink.attempts.get(1).budgetFacts().remainingBudgetMillis(),
                "the consumed decision must not be inherited by the next attempt");
    }

    private static final class Sink implements AiCallObserver {

        private final List<AiTerminalEvent> events = new ArrayList<>();

        private final List<AiAttemptEvent> attempts = new ArrayList<>();

        private final List<String> order = new ArrayList<>();

        @Override
        public void record(final AiTerminalEvent event) {
            events.add(event);
            order.add("terminal");
        }

        @Override
        public void recordAttempt(final AiAttemptEvent event) {
            attempts.add(event);
            order.add("attempt");
        }
    }
}

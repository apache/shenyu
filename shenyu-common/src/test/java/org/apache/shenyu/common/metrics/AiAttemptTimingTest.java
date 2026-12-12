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
import reactor.core.publisher.SignalType;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

class AiAttemptTimingTest {

    @Test
    void anAttemptThatNeverReachedTheUpstreamReportsNoBoundary() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        final AiRequestObservation.Attempt attempt = observation.startAttempt(base.withTarget("primary", "chat", null),
                AiAttemptEvent.Kind.PRIMARY, new AiAttemptRoute("openai", "openai-responses", "openai-chat", null, "model"), false);
        attempt.finish(SignalType.ON_ERROR, AiCallOutcome.ERROR);
        observation.finish(SignalType.ON_ERROR, null);
        assertEquals(1, sink.attempts.size());
        final AiAttemptTiming timing = sink.attempts.get(0).timing();
        assertNotNull(timing);
        assertNull(timing.headersMillis());
        assertNull(timing.firstByteMillis());
        assertNull(sink.events.get(0).downstreamFlushMillis());
    }

    @Test
    void theHeaderBoundaryIsReportedWhenTheUpstreamStatusArrives() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        final AiRequestObservation.Attempt attempt = observation.startAttempt(base.withTarget("primary", "chat", null),
                AiAttemptEvent.Kind.PRIMARY, new AiAttemptRoute("openai", "openai-responses", "openai-chat", null, "model"), false);
        attempt.status(200);
        attempt.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        final AiAttemptTiming timing = sink.attempts.get(0).timing();
        assertNotNull(timing.headersMillis());
        assertTrue(timing.headersMillis() <= sink.attempts.get(0).elapsedMillis());
        assertNull(timing.firstByteMillis());
    }

    @Test
    void theFirstByteBoundaryKeepsTheFirstByteAndSharesTheAttemptOrigin() throws InterruptedException {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        final AiRequestObservation.Attempt attempt = observation.startAttempt(base.withTarget("primary", "chat", null),
                AiAttemptEvent.Kind.PRIMARY, new AiAttemptRoute("openai", "openai-responses", "openai-chat", null, "model"), false);
        attempt.status(200);
        attempt.firstUpstreamByte();
        Thread.sleep(60L);
        // a later byte is not the first one: the boundary must keep the earlier measurement
        attempt.firstUpstreamByte();
        attempt.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        final AiAttemptTiming timing = sink.attempts.get(0).timing();
        assertNotNull(timing.firstByteMillis());
        assertTrue(timing.firstByteMillis() >= timing.headersMillis());
        assertTrue(timing.firstByteMillis() <= sink.attempts.get(0).elapsedMillis());
        assertTrue(timing.firstByteMillis() + 40L <= sink.attempts.get(0).elapsedMillis(),
                "the first byte boundary must keep the first measurement");
    }

    @Test
    void theDownstreamHandoverIsReportedOnTheLogicalRequestAndOnlyOnce() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        final AiRequestObservation.Attempt attempt = observation.startAttempt(base.withTarget("primary", "chat", null),
                AiAttemptEvent.Kind.PRIMARY, new AiAttemptRoute("openai", "openai-responses", "openai-chat", null, "model"), false);
        attempt.status(200);
        attempt.firstUpstreamByte();
        observation.downstreamFlushed();
        observation.downstreamFlushed();
        attempt.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        assertEquals(1, sink.events.size());
        assertNotNull(sink.events.get(0).downstreamFlushMillis());
        assertTrue(sink.events.get(0).downstreamFlushMillis() <= sink.events.get(0).elapsedMillis());
    }

    @Test
    void aBoundaryRecordedAfterTheAttemptFinishedDoesNotChangeTheEvent() {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        final AiRequestObservation.Attempt attempt = observation.startAttempt(base.withTarget("primary", "chat", null),
                AiAttemptEvent.Kind.PRIMARY, new AiAttemptRoute("openai", "openai-responses", "openai-chat", null, "model"), false);
        attempt.finish(SignalType.ON_COMPLETE, null);
        attempt.firstUpstreamByte();
        observation.finish(SignalType.ON_COMPLETE, 200);
        assertNull(sink.attempts.get(0).timing().firstByteMillis());
        assertNull(sink.events.get(0).downstreamFlushMillis());
    }

    @Test
    void theHeaderBoundaryKeepsTheFirstObservationWhenTheStatusIsReportedAgain() throws InterruptedException {
        final Sink sink = new Sink();
        final AgentRequestContext base = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, base);
        final AiRequestObservation.Attempt attempt = observation.startAttempt(base.withTarget("primary", "chat", null),
                AiAttemptEvent.Kind.PRIMARY, new AiAttemptRoute("openai", "openai-responses", "openai-chat", null, "model"), false);
        attempt.status(200);
        Thread.sleep(80L);
        // the headers arrive once: a later status change must not push the boundary forward
        attempt.status(503);
        attempt.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        final Long headersMillis = sink.attempts.get(0).timing().headersMillis();
        assertNotNull(headersMillis);
        assertTrue(headersMillis + 60L <= sink.attempts.get(0).elapsedMillis(),
                "the header boundary must keep the first measurement, not the later status");
    }

    private static final class Sink implements AiCallObserver {

        private final List<AiAttemptEvent> attempts = new ArrayList<>();

        private final List<AiTerminalEvent> events = new ArrayList<>();

        @Override
        public void record(final AiTerminalEvent event) {
            events.add(event);
        }

        @Override
        public void recordAttempt(final AiAttemptEvent event) {
            attempts.add(event);
        }
    }
}

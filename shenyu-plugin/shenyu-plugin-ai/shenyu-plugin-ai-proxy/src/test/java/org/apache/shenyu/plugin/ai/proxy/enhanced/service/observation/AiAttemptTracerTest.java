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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation;

import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiAttemptRoute;
import org.apache.shenyu.common.metrics.AiCallOutcome;
import org.junit.jupiter.api.Test;
import reactor.util.context.Context;
import reactor.util.context.ContextView;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * The attempt tracer contract of the AI Proxy, without any tracing implementation.
 */
class AiAttemptTracerTest {

    @Test
    void noopTracerCreatesNoTraceAndToleratesAnyOutcome() {
        AiAttemptTracer.Trace trace = AiAttemptTracer.noop().start(identity(1, AiAttemptEvent.Kind.PRIMARY, false),
                Context.empty());
        assertNotNull(trace);
        trace.finish(AiCallOutcome.SUCCESS, 200);
        trace.finish(AiCallOutcome.ERROR, 500);
    }

    @Test
    void nullTracerFallsBackToTheInertOne() {
        assertNotNull(AiAttemptTracer.orNoop(null));
    }

    @Test
    void tracerSeesTheAttemptIdentityAndTheRoute() {
        RecordingTracer tracer = new RecordingTracer();
        tracer.start(identity(2, AiAttemptEvent.Kind.RETRY, true), Context.empty());

        assertEquals(1, tracer.started.size());
        AiAttemptIdentity started = tracer.started.get(0);
        assertEquals(2, started.attemptNumber());
        assertEquals(AiAttemptEvent.Kind.RETRY, started.kind());
        assertEquals("openai", started.route().provider());
        assertEquals("openai-chat", started.route().clientProtocol());
        assertEquals("openai-responses", started.route().targetProtocol());
        assertTrue(started.streaming());
    }

    @Test
    void tracerSeesTheParentContextOfTheRequest() {
        RecordingTracer tracer = new RecordingTracer();
        tracer.start(identity(1, AiAttemptEvent.Kind.PRIMARY, false), Context.of("key", "value"));

        assertEquals("value", tracer.parentContexts.get(0).get("key"));
    }

    @Test
    void traceEndsWithTheOutcomeAndTheUpstreamStatus() {
        RecordingTracer tracer = new RecordingTracer();
        AiAttemptTracer.Trace trace = tracer.start(identity(1, AiAttemptEvent.Kind.PRIMARY, false), Context.empty());

        trace.finish(AiCallOutcome.RATE_LIMITED, 429);

        assertEquals(1, tracer.finished.size());
        assertEquals(AiCallOutcome.RATE_LIMITED, tracer.finished.get(0).outcome);
        assertEquals(429, tracer.finished.get(0).httpStatus);
    }

    @Test
    void anAbsentUpstreamStatusStaysAbsent() {
        RecordingTracer tracer = new RecordingTracer();
        AiAttemptTracer.Trace trace = tracer.start(identity(1, AiAttemptEvent.Kind.PRIMARY, false), Context.empty());

        trace.finish(AiCallOutcome.TIMEOUT, null);

        assertEquals(1, tracer.finished.size());
        assertNull(tracer.finished.get(0).httpStatus);
    }

    @Test
    void aTracerThatThrowsWhileStartingIsReplacedByAnInertTrace() {
        AiAttemptTracer guarded = AiAttemptTracer.safe((identity, parentContext) -> {
            throw new IllegalStateException("tracer is broken");
        });

        AiAttemptTracer.Trace trace = guarded.start(identity(1, AiAttemptEvent.Kind.PRIMARY, false), Context.empty());

        assertNotNull(trace);
        trace.finish(AiCallOutcome.SUCCESS, 200);
    }

    @Test
    void aTracerThatThrowsWhileFinishingDoesNotReplaceTheOutcome() {
        AiAttemptTracer guarded = AiAttemptTracer.safe((identity, parentContext) -> (outcome, httpStatus) -> {
            throw new IllegalStateException("tracer is broken");
        });

        AiAttemptTracer.Trace trace = guarded.start(identity(1, AiAttemptEvent.Kind.PRIMARY, false), Context.empty());

        assertDoesNotThrow(() -> trace.finish(AiCallOutcome.SUCCESS, 200));
    }

    @Test
    void aTraceEndsOnlyOnceAndKeepsTheFirstOutcome() {
        RecordingTracer tracer = new RecordingTracer();
        AiAttemptTracer guarded = AiAttemptTracer.safe(tracer);
        AiAttemptTracer.Trace trace = guarded.start(identity(1, AiAttemptEvent.Kind.PRIMARY, false), Context.empty());

        trace.finish(AiCallOutcome.SUCCESS, 200);
        trace.finish(AiCallOutcome.ERROR, 500);

        assertEquals(1, tracer.finished.size());
        assertEquals(AiCallOutcome.SUCCESS, tracer.finished.get(0).outcome);
    }

    @Test
    void aTracerThatReturnsNoTraceIsTolerated() {
        AiAttemptTracer guarded = AiAttemptTracer.safe((identity, parentContext) -> null);

        AiAttemptTracer.Trace trace = guarded.start(identity(1, AiAttemptEvent.Kind.PRIMARY, false), Context.empty());

        assertNotNull(trace);
        assertDoesNotThrow(() -> trace.finish(AiCallOutcome.SUCCESS, 200));
    }

    private static AiAttemptIdentity identity(final int attemptNumber, final AiAttemptEvent.Kind kind, final boolean streaming) {
        AgentRequestContext context = new AgentRequestContext("request", "llm", "selector", "rule");
        AiAttemptRoute route = new AiAttemptRoute("openai", "openai-chat", "openai-responses", "requested", "resolved");
        return new AiAttemptIdentity(context, attemptNumber, kind, route, streaming);
    }

    static final class RecordingTracer implements AiAttemptTracer {

        private final List<AiAttemptIdentity> started = new ArrayList<>();

        private final List<ContextView> parentContexts = new ArrayList<>();

        private final List<Finished> finished = new ArrayList<>();

        @Override
        public Trace start(final AiAttemptIdentity identity, final ContextView parentContext) {
            started.add(identity);
            parentContexts.add(parentContext);
            return (outcome, httpStatus) -> finished.add(new Finished(outcome, httpStatus));
        }
    }

    static final class Finished {

        private final AiCallOutcome outcome;

        private final Integer httpStatus;

        Finished(final AiCallOutcome outcome, final Integer httpStatus) {
            this.outcome = outcome;
            this.httpStatus = httpStatus;
        }
    }
}

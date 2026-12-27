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
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;
import reactor.core.publisher.SignalType;
import reactor.test.StepVerifier;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * The first upstream byte boundary is a transport fact and is observed on the raw upstream body,
 * independently of whether the response can be inspected for usage.
 */
class AiUpstreamBodyObserverTest {

    @Test
    void anEmptyChunkDoesNotReportTheFirstByte() {
        final Sink sink = observe(List.of(new byte[0], new byte[0]));
        assertEquals(1, sink.attempts.size());
        assertNull(sink.attempts.get(0).timing().firstByteMillis());
        assertNotNull(sink.attempts.get(0).timing().headersMillis());
    }

    @Test
    void theFirstNonEmptyChunkReportsTheFirstByte() {
        final Sink sink = observe(List.of(new byte[0], new byte[]{1}, new byte[]{2}));
        assertEquals(1, sink.attempts.size());
        assertNotNull(sink.attempts.get(0).timing().firstByteMillis());
    }

    @Test
    void aBinaryResponseReportsTheFirstByteWithoutAnyUsageInspection() {
        final Sink sink = observe(List.of(new byte[]{7}));
        assertEquals(1, sink.attempts.size());
        assertNotNull(sink.attempts.get(0).timing().firstByteMillis());
    }

    @Test
    void anUpstreamThatSentNoBodyReportsNoFirstByte() {
        final Sink sink = observe(List.of());
        assertEquals(1, sink.attempts.size());
        assertNull(sink.attempts.get(0).timing().firstByteMillis());
    }

    @Test
    void theBodyIsDecoratedAndNotResubscribed() {
        final Sink sink = new Sink();
        final AgentRequestContext context = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, context);
        final AiRequestObservation.Attempt attempt = observation.startAttempt(context, AiAttemptEvent.Kind.PRIMARY,
                "openai", "openai-chat", true);
        final java.util.concurrent.atomic.AtomicInteger subscriptions = new java.util.concurrent.atomic.AtomicInteger();
        final Flux<byte[]> source = Flux.fromIterable(List.of(new byte[]{1})).doOnSubscribe(ignored -> subscriptions.incrementAndGet());
        final AiUpstreamResponse response = new AiUpstreamResponse(200, Map.of(), source);

        StepVerifier.create(AiUpstreamBodyObserver.observe(response, attempt).getBody().then()).verifyComplete();

        assertEquals(1, subscriptions.get(), "the upstream must be subscribed exactly once");
    }

    private Sink observe(final List<byte[]> chunks) {
        final Sink sink = new Sink();
        final AgentRequestContext context = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, context);
        final AiRequestObservation.Attempt attempt = observation.startAttempt(context, AiAttemptEvent.Kind.PRIMARY,
                "openai", "openai-chat", true);
        final AiUpstreamResponse response = new AiUpstreamResponse(200, Map.of(), Flux.fromIterable(chunks));
        attempt.status(200);
        StepVerifier.create(AiUpstreamBodyObserver.observe(response, attempt).getBody().then()).verifyComplete();
        attempt.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        return sink;
    }

    private static final class Sink implements AiCallObserver {

        private final List<AiAttemptEvent> attempts = new ArrayList<>();

        @Override
        public void record(final AiTerminalEvent event) {
        }

        @Override
        public void recordAttempt(final AiAttemptEvent event) {
            attempts.add(event);
        }
    }
}

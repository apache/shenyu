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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service;

import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiUpstreamBodyObserver;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiUpstreamUsageTap;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;
import reactor.core.publisher.SignalType;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * The first upstream byte boundary is observed on the raw upstream body, independently of the
 * usage inspection, so it is reported for every response and not only for the inspectable ones.
 */
class AiUpstreamUsageTapTimingTest {

    @Test
    void theFirstUpstreamByteIsReportedWhenTheTapSeesIt() {
        final Sink sink = consume(List.of(
                "data: {\"choices\":[{\"delta\":{\"content\":\"a\"}}]}".getBytes(StandardCharsets.UTF_8),
                "\n\n".getBytes(StandardCharsets.UTF_8)));
        assertEquals(1, sink.attempts.size());
        final AiAttemptEvent event = sink.attempts.get(0);
        assertNotNull(event.timing().firstByteMillis());
        assertNotNull(event.timing().headersMillis());
        assertTrue(event.timing().firstByteMillis() >= event.timing().headersMillis());
        assertTrue(event.timing().firstByteMillis() <= event.elapsedMillis());
    }

    @Test
    void theFirstUpstreamByteKeepsTheFirstChunkAndNotALaterOne() {
        final Sink sink = consume(List.of(
                "data: {\"choices\":[{\"delta\":{\"content\":\"a\"}}]}".getBytes(StandardCharsets.UTF_8),
                "\n\n".getBytes(StandardCharsets.UTF_8),
                "data: {\"choices\":[{\"delta\":{\"content\":\"b\"}}]}".getBytes(StandardCharsets.UTF_8),
                "\n\n".getBytes(StandardCharsets.UTF_8)));
        assertEquals(1, sink.attempts.size());
        final AiAttemptEvent event = sink.attempts.get(0);
        assertNotNull(event.timing().firstByteMillis());
        assertTrue(event.timing().firstByteMillis() <= event.elapsedMillis());
    }

    @Test
    void anUpstreamThatSentNoBodyReportsNoFirstByte() {
        final Sink sink = consume(List.of());
        assertEquals(1, sink.attempts.size());
        assertNull(sink.attempts.get(0).timing().firstByteMillis());
        assertNotNull(sink.attempts.get(0).timing().headersMillis());
    }

    private Sink consume(final List<byte[]> chunks) {
        final Sink sink = new Sink();
        final AgentRequestContext context = new AgentRequestContext("request", "llm", null, null);
        final AiRequestObservation observation = new AiRequestObservation(sink, context);
        final AiRequestObservation.Attempt attempt = observation.startAttempt(context, AiAttemptEvent.Kind.PRIMARY,
                "openai", "openai-chat", true);
        final Map<String, List<String>> headers = Map.of("Content-Type", List.of("text/event-stream"));
        final AiUpstreamResponse response = new AiUpstreamResponse(200, headers, Flux.fromIterable(chunks));
        // the executor records the upstream status when the headers arrive, before the body is read
        attempt.status(200);
        final AiUpstreamResponse observed = AiUpstreamBodyObserver.observe(response, attempt);
        StepVerifier.create(new AiUpstreamUsageTap(attempt, headers, true, "openai-chat", true)
                .attach(observed).getBody().then()).verifyComplete();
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

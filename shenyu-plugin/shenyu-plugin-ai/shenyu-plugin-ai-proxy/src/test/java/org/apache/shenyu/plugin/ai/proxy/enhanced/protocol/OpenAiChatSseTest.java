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

package org.apache.shenyu.plugin.ai.proxy.enhanced.protocol;

import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiCallObserver;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.apache.shenyu.common.metrics.AiStreamCompletion;
import org.apache.shenyu.common.metrics.AiTerminalEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;
import reactor.test.StepVerifier;
import reactor.util.context.Context;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link OpenAiChatSse}.
 */
class OpenAiChatSseTest {

    @Test
    void testCompatibilityModeSynthesizesTerminalMarkerForPartialAndUnterminatedStreams() {
        List<String> encoded = encode(Flux.just(bytes("data: {\"id\":\"1\"}\n\ndata: {\"id\":\"2\"}")));

        assertEquals(List.of("data: {\"id\":\"1\"}\n\n", "data: {\"id\":\"2\"}\n\n", "data: [DONE]\n\n"), encoded);
        assertEquals(AiStreamCompletion.Framing.SYNTHESIZED_MARKER, framing(encoded));

        List<String> terminating = encode(Flux.just(bytes("data: {\"id\":\"1\"}\n\ndata: [DONE]\n\ndata: {\"ignored\":true}\n\n")));
        assertEquals(List.of("data: {\"id\":\"1\"}\n\n", "data: [DONE]\n\n"), terminating);
    }

    @Test
    void testStrictModeRejectsUnterminatedStream() {
        StepVerifier.create(OpenAiChatSse.encode(
                        Flux.just(bytes("data: {\"id\":\"1\"}\n\n")),
                        AiStreamCompletionProperties.Mode.STRICT)
                        .map(OpenAiChatSseTest::text))
                .expectNext("data: {\"id\":\"1\"}\n\n")
                .expectErrorSatisfies(error -> {
                    assertTrue(error instanceof AiProxyException);
                    assertEquals(AiProxyException.Kind.PROTOCOL, ((AiProxyException) error).getKind());
                    assertEquals("AI stream ended without a terminal marker", error.getMessage());
                })
                .verify();
    }

    @Test
    void testHandlesDataLineVariantsCarriageReturnsAndMultilinePayloads() {
        List<String> encoded = encode(Flux.just(bytes(
                ": comment\r\ndata: {\r\ndata: \"id\":\"1\"}\r\n\r\ndata:{\"id\":\"2\"}\n\n")));

        assertEquals(List.of("data: {\ndata: \"id\":\"1\"}\n\n", "data: {\"id\":\"2\"}\n\n", "data: [DONE]\n\n"), encoded);
    }

    @Test
    void testRejectsMalformedAndOversizedEvents() {
        AiProxyException malformed = assertThrows(AiProxyException.class,
                () -> encode(Flux.just(bytes("data: not-json\n\n"))));
        assertEquals(AiProxyException.Kind.PROTOCOL, malformed.getKind());
        assertEquals("Malformed AI stream event", malformed.getMessage());

        AiProxyException nonObject = assertThrows(AiProxyException.class,
                () -> encode(Flux.just(bytes("data: [1,2]\n\n"))));
        assertEquals("Malformed AI stream event", nonObject.getMessage());

        String oversized = "x".repeat(5 * 1024 * 1024 + 1);
        AiProxyException tooLarge = assertThrows(AiProxyException.class,
                () -> encode(Flux.just(bytes("data: " + oversized + "\n\n"))));
        assertEquals("AI stream event exceeds the size limit", tooLarge.getMessage());
    }

    @Test
    void testFramingIsRecordedOnAttemptObservationFromReactorContext() {
        List<AiAttemptEvent> attempts = new ArrayList<>();
        AiRequestObservation observation = new AiRequestObservation(observer(attempts),
                new AgentRequestContext("request", "llm", "selector", "rule"));
        AiRequestObservation.Attempt attempt = observation.startAttempt(observation.getContext(),
                AiAttemptEvent.Kind.PRIMARY, null, true);

        StepVerifier.create(OpenAiChatSse.encode(Flux.just(bytes("data: {\"id\":\"1\"}\n\n")))
                        .contextWrite(Context.of(AiRequestObservation.Attempt.REACTOR_KEY, attempt)))
                .expectNextCount(2)
                .verifyComplete();

        attempt.finish(reactor.core.publisher.SignalType.ON_COMPLETE, null);
        assertEquals(1, attempts.size());
        assertEquals(AiStreamCompletion.Framing.SYNTHESIZED_MARKER, attempts.get(0).completion().framing());

        AiRequestObservation.Attempt passthrough = observation.startAttempt(observation.getContext(),
                AiAttemptEvent.Kind.RETRY, null, true);
        StepVerifier.create(OpenAiChatSse.encode(Flux.just(bytes("data: [DONE]\n\n")))
                        .map(OpenAiChatSseTest::text)
                        .contextWrite(Context.of(AiRequestObservation.Attempt.REACTOR_KEY, passthrough)))
                .expectNext("data: [DONE]\n\n")
                .verifyComplete();
        assertEquals(AiStreamCompletion.Framing.PASSTHROUGH_MARKER, passthrough.streamCompletion().framing());
    }

    @Test
    void testEventIteratorRejectsExhaustionAndCancellationKeepsFramingUnknown() {
        AtomicReference<AiStreamCompletion.Framing> framing = new AtomicReference<>();
        StepVerifier.create(OpenAiChatSse.encode(Flux.never())
                        .doOnNext(ignored -> framing.set(AiStreamCompletion.Framing.SYNTHESIZED_MARKER)))
                .thenCancel()
                .verify();
        assertNull(framing.get());
    }

    private static List<String> encode(final Flux<byte[]> source) {
        List<String> events = new ArrayList<>();
        OpenAiChatSse.encode(source).map(OpenAiChatSseTest::text).doOnNext(events::add).blockLast();
        return events;
    }

    private static AiStreamCompletion.Framing framing(final List<String> events) {
        return events.get(events.size() - 1).equals("data: [DONE]\n\n")
                ? AiStreamCompletion.Framing.SYNTHESIZED_MARKER : AiStreamCompletion.Framing.NONE;
    }

    private static AiCallObserver observer(final List<AiAttemptEvent> attempts) {
        return new AiCallObserver() {
            @Override
            public void record(final AiTerminalEvent event) {
            }

            @Override
            public void recordAttempt(final AiAttemptEvent event) {
                attempts.add(event);
            }
        };
    }

    private static byte[] bytes(final String value) {
        return value.getBytes(StandardCharsets.UTF_8);
    }

    private static String text(final byte[] value) {
        return new String(value, StandardCharsets.UTF_8);
    }
}

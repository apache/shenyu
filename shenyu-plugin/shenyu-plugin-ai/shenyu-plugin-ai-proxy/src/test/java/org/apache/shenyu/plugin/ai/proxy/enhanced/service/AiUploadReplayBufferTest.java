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

import org.junit.jupiter.api.Test;
import org.springframework.core.io.buffer.DataBuffer;
import org.springframework.core.io.buffer.DataBufferUtils;
import org.springframework.core.io.buffer.DefaultDataBufferFactory;
import reactor.core.publisher.Flux;
import reactor.test.StepVerifier;

import java.nio.charset.StandardCharsets;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiUploadReplayBuffer}.
 */
class AiUploadReplayBufferTest {

    @Test
    void testCaptureReplaysWholeUploadWithoutMovingReadPosition() {
        AiUploadReplayBuffer buffer = new AiUploadReplayBuffer();
        DataBuffer first = wrap("hello ");
        DataBuffer second = wrap("shenyu");

        StepVerifier.create(buffer.capture(Flux.just(first, second)).then()).verifyComplete();

        assertTrue(buffer.isComplete());
        assertEquals("hello ", new String(first.toByteBuffer().array(), StandardCharsets.UTF_8));
        StepVerifier.create(buffer.replay().map(AiUploadReplayBufferTest::text))
                .expectNext("hello shenyu")
                .verifyComplete();
        DataBufferUtils.release(first);
        DataBufferUtils.release(second);
    }

    @Test
    void testEmptyUploadIsCompleteAndReplaysNothing() {
        AiUploadReplayBuffer buffer = new AiUploadReplayBuffer();

        StepVerifier.create(buffer.capture(Flux.empty()).then()).verifyComplete();

        assertTrue(buffer.isComplete());
        StepVerifier.create(buffer.replay()).verifyComplete();
    }

    @Test
    void testOverflowDiscardsCaptureSoReplayIsNotOffered() {
        AiUploadReplayBuffer buffer = new AiUploadReplayBuffer();
        byte[] exact = new byte[AiProxyBodies.MAX_BODY_BYTES];
        DataBuffer boundary = DefaultDataBufferFactory.sharedInstance.wrap(exact);
        DataBuffer overflow = wrap("x");

        StepVerifier.create(buffer.capture(Flux.just(boundary)).then()).verifyComplete();
        assertTrue(buffer.isComplete());

        AiUploadReplayBuffer overflowing = new AiUploadReplayBuffer();
        DataBuffer oversized = DefaultDataBufferFactory.sharedInstance.wrap(exact);
        StepVerifier.create(overflowing.capture(Flux.just(oversized, overflow)).then()).verifyComplete();

        assertFalse(overflowing.isComplete());
        DataBufferUtils.release(boundary);
        DataBufferUtils.release(oversized);
        DataBufferUtils.release(overflow);
    }

    @Test
    void testDiscardResetsCompletedCaptureAndLaterAppendsAreIgnored() {
        AiUploadReplayBuffer buffer = new AiUploadReplayBuffer();
        DataBuffer chunk = wrap("payload");

        StepVerifier.create(buffer.capture(Flux.just(chunk)).then()).verifyComplete();
        assertTrue(buffer.isComplete());

        buffer.discard();

        assertFalse(buffer.isComplete());

        DataBuffer late = wrap("late");
        StepVerifier.create(buffer.capture(Flux.just(late)).then()).verifyComplete();
        assertFalse(buffer.isComplete());
        DataBufferUtils.release(chunk);
        DataBufferUtils.release(late);
    }

    private static DataBuffer wrap(final String value) {
        return DefaultDataBufferFactory.sharedInstance.wrap(value.getBytes(StandardCharsets.UTF_8));
    }

    private static String text(final DataBuffer buffer) {
        return buffer.toString(StandardCharsets.UTF_8);
    }
}

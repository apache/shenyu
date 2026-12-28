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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration;

import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptListener;
import org.junit.jupiter.api.Test;

import java.time.Duration;
import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiAttemptEventEmitter} and {@link AiProxyAttemptEvent}.
 */
class AiAttemptEventEmitterTest {

    @Test
    void testConstructorRejectsNullListener() {
        assertThrows(NullPointerException.class, () -> new AiAttemptEventEmitter(null));
    }

    @Test
    void testEmitPublishesBoundedAttemptIdentity() {
        List<AiProxyAttemptEvent> events = new ArrayList<>();
        AiAttemptEventEmitter emitter = new AiAttemptEventEmitter(events::add);
        Duration retryAfter = Duration.ofSeconds(3);

        emitter.emit("inv-1", 2, AiProxyAttemptEvent.Phase.FALLBACK,
                AiProxyAttemptEvent.Reason.RETRY_STATUS, retryAfter);

        assertEquals(1, events.size());
        AiProxyAttemptEvent event = events.get(0);
        assertEquals("inv-1", event.invocationId());
        assertEquals(2, event.attemptIndex());
        assertEquals(AiProxyAttemptEvent.Phase.FALLBACK, event.phase());
        assertEquals(AiProxyAttemptEvent.Reason.RETRY_STATUS, event.reason());
        assertEquals(retryAfter, event.boundedRetryAfter().orElseThrow());
        assertTrue(events.get(0).boundedRetryAfter().isPresent());
    }

    @Test
    void testEmitSwallowsListenerFailuresSoRequestOutcomeIsUnchanged() {
        AiAttemptEventEmitter emitter = new AiAttemptEventEmitter(event -> {
            throw new IllegalStateException("observer failure");
        });

        assertDoesNotThrow(() -> emitter.emit("inv-2", 0, AiProxyAttemptEvent.Phase.PRIMARY,
                AiProxyAttemptEvent.Reason.COMPLETED, null));
    }

    @Test
    void testEventValidatesInvocationIdentityAndPhase() {
        assertThrows(NullPointerException.class, () -> new AiProxyAttemptEvent(
                null, 0, AiProxyAttemptEvent.Phase.PRIMARY, AiProxyAttemptEvent.Reason.COMPLETED, null));
        assertThrows(IllegalArgumentException.class, () -> new AiProxyAttemptEvent(
                "   ", 0, AiProxyAttemptEvent.Phase.PRIMARY, AiProxyAttemptEvent.Reason.COMPLETED, null));
        assertThrows(IllegalArgumentException.class, () -> new AiProxyAttemptEvent(
                "inv", -1, AiProxyAttemptEvent.Phase.PRIMARY, AiProxyAttemptEvent.Reason.COMPLETED, null));
        assertThrows(NullPointerException.class, () -> new AiProxyAttemptEvent(
                "inv", 0, null, AiProxyAttemptEvent.Reason.COMPLETED, null));
        assertThrows(NullPointerException.class, () -> new AiProxyAttemptEvent(
                "inv", 0, AiProxyAttemptEvent.Phase.PRIMARY, null, null));

        AiProxyAttemptEvent withoutRetryAfter = new AiProxyAttemptEvent(
                "inv", 0, AiProxyAttemptEvent.Phase.PRIMARY, AiProxyAttemptEvent.Reason.COMPLETED, null);
        assertNull(withoutRetryAfter.retryAfter());
        assertTrue(withoutRetryAfter.boundedRetryAfter().isEmpty());
    }

    @Test
    void testListenerFunctionalContractAcceptsEvents() {
        AiProxyAttemptListener listener = event -> { };
        assertDoesNotThrow(() -> listener.onAttempt(new AiProxyAttemptEvent(
                "inv", 0, AiProxyAttemptEvent.Phase.PRIMARY, AiProxyAttemptEvent.Reason.COMPLETED, null)));
    }
}

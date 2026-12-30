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

package org.apache.shenyu.common.tracing;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AgentTraceContext}.
 */
final class AgentTraceContextTest {

    private static final String VALID_TRACEPARENT = "00-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01";

    @Test
    void testContextKeyConstantsAndNonMapCarriers() {
        assertEquals("org.apache.shenyu.plugin.tracing.context", AgentTraceContext.GATEWAY_REACTOR_CONTEXT_KEY);
        assertEquals("org.apache.shenyu.agent.trace.headers", AgentTraceContext.HEADERS_KEY);

        assertTrue(AgentTraceContext.headers(null).isEmpty());
        assertTrue(AgentTraceContext.headers("not-a-map").isEmpty());
        assertTrue(AgentTraceContext.headers(Map.of()).isEmpty());
        assertTrue(AgentTraceContext.headers(Map.of("traceparent", 12345)).isEmpty());
    }

    @ParameterizedTest
    @ValueSource(strings = {
        "",
        "01-4bf92f3577b34da6a3ce929d0e0e4736-00f067aa0ba902b7-01",
        "00-4BF92F3577B34DA6A3CE929D0E0E4736-00f067aa0ba902b7-01",
        "00-4bf92f3577b34da6-00f067aa0ba902b7-01",
        "00-00000000000000000000000000000000-00f067aa0ba902b7-01",
        "00-4bf92f3577b34da6a3ce929d0e0e4736-0000000000000000-01"
    })
    void testRejectsMalformedOrAllZeroTraceparent(final String invalidParent) {
        assertTrue(AgentTraceContext.headers(Map.of("traceparent", invalidParent)).isEmpty());
    }

    @Test
    void testSnapshotsValidTraceHeadersAndStripsUnrelatedEntries() {
        Map<String, Object> carrier = new HashMap<>();
        carrier.put("traceparent", VALID_TRACEPARENT);
        carrier.put("tracestate", "rojo=00f067aa0ba902b7, tenant_1@vendor-a=opaque/value");
        carrier.put("Authorization", "Bearer secret-token");
        carrier.put("Cookie", "sid=123");

        Map<String, String> snapshot = AgentTraceContext.headers(carrier);
        assertEquals(2, snapshot.size());
        assertEquals(VALID_TRACEPARENT, snapshot.get("traceparent"));
        assertEquals("rojo=00f067aa0ba902b7, tenant_1@vendor-a=opaque/value", snapshot.get("tracestate"));
        assertFalse(snapshot.containsKey("Authorization"));
        assertThrows(UnsupportedOperationException.class, () -> snapshot.put("extra", "1"));
    }

    @Test
    void testOmitsInvalidTracestateWhilePreservingValidTraceparent() {
        String tooManyEntries = IntStream.range(0, 33)
                .mapToObj(index -> "k" + index + "=v")
                .collect(Collectors.joining(","));
        String oversizedState = "k=" + "a".repeat(515);
        String oversizedMemberValue = "k=" + "a".repeat(257);

        List<String> invalidStates = List.of(
                "",
                oversizedState,
                "rojo=bad\nchar",
                "rojo=nonascii" + (char) 127,
                tooManyEntries,
                "missing_equals",
                "=empty_key",
                "empty_val=",
                "two=equals=signs",
                oversizedMemberValue,
                "UpperKey=val",
                "dup=1, dup=2");

        for (String invalidState : invalidStates) {
            Map<String, String> snapshot = AgentTraceContext.headers(
                    Map.of("traceparent", VALID_TRACEPARENT, "tracestate", invalidState));
            assertEquals(Map.of("traceparent", VALID_TRACEPARENT), snapshot, "Expected tracestate to be dropped: " + invalidState);
        }

        Map<String, String> nonStringState = AgentTraceContext.headers(
                Map.of("traceparent", VALID_TRACEPARENT, "tracestate", 99));
        assertEquals(Map.of("traceparent", VALID_TRACEPARENT), nonStringState);
    }
}

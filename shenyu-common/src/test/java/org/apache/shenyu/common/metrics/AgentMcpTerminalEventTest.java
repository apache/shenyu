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

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test cases for {@link AgentMcpTerminalEvent}.
 */
final class AgentMcpTerminalEventTest {

    @Test
    void testConvenienceAndContextConstructorsAndNullChecks() {
        AgentMcpTerminalEvent directEvent = new AgentMcpTerminalEvent(
                "req-1", "sel-1", "rule-1", 7L, "alice", "tools/call", "weather_lookup", "2025-03-26",
                AgentMcpCallObserver.Outcome.SUCCESS, 42L, 200);

        assertEquals("req-1", directEvent.getRequestId());
        assertEquals("mcp", directEvent.getContext().getTrafficType());
        assertEquals("sel-1", directEvent.getSelectorId());
        assertEquals("rule-1", directEvent.getRuleId());
        assertEquals(7L, directEvent.getConfigurationVersion());
        assertNull(directEvent.getTenant());
        assertNull(directEvent.getSessionId());
        assertEquals("alice", directEvent.getSubject());
        assertEquals("tools/call", directEvent.getMethod());
        assertEquals("weather_lookup", directEvent.getRequestedTool());
        assertEquals("2025-03-26", directEvent.getProtocolVersion());
        assertEquals(AgentMcpCallObserver.Outcome.SUCCESS, directEvent.getOutcome());
        assertEquals(42L, directEvent.getElapsedMillis());
        assertEquals(200, directEvent.getHttpStatus());

        AgentRequestContext fullContext = new AgentRequestContext(
                "req-2", "mcp", "sel-2", "rule-2", 12L, "tenant-a", "bob", "sql_query", "tools/call", "2025-03-26", "sess-9");
        AgentMcpTerminalEvent contextEvent = new AgentMcpTerminalEvent(
                fullContext, AgentMcpCallObserver.Outcome.TIMEOUT, 1500L, 504);

        assertSame(fullContext, contextEvent.getContext());
        assertEquals("tenant-a", contextEvent.getTenant());
        assertEquals("sess-9", contextEvent.getSessionId());
        assertEquals("bob", contextEvent.getSubject());
        assertEquals("sql_query", contextEvent.getRequestedTool());
        assertEquals(AgentMcpCallObserver.Outcome.TIMEOUT, contextEvent.getOutcome());
        assertEquals(1500L, contextEvent.getElapsedMillis());
        assertEquals(504, contextEvent.getHttpStatus());

        assertThrows(NullPointerException.class,
                () -> new AgentMcpTerminalEvent(null, AgentMcpCallObserver.Outcome.CANCELLED, 1L, null));

        AgentRequestContext unversioned = new AgentRequestContext("req-3", "mcp", "sel-3", "rule-3");
        assertThrows(NullPointerException.class,
                () -> new AgentMcpTerminalEvent(unversioned, AgentMcpCallObserver.Outcome.SERVER_ERROR, 5L, 500));
    }
}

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

package org.apache.shenyu.plugin.agent.gateway.security;

import com.google.gson.JsonObject;
import org.apache.shenyu.plugin.agent.gateway.resource.AgentResourceInvocation;
import org.apache.shenyu.plugin.agent.gateway.tool.AgentToolInvocation;
import org.junit.jupiter.api.Test;

import java.time.Instant;
import java.util.HashMap;
import java.util.Map;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test cases for {@link AgentMcpPrincipal} and {@link AgentResourceInvocation}.
 */
public final class AgentMcpPrincipalTest {

    @Test
    public void testPrincipalExposesVerifiedIdentityAndRejectsNull() {
        assertThrows(NullPointerException.class, () -> new AgentMcpPrincipal(null));

        AgentMcpIdentity identity = new AgentMcpIdentity("tenant-a", "alice", Set.of("tool-1"), Set.of(), Set.of("res-1"));
        AgentMcpPrincipal principal = new AgentMcpPrincipal(identity);

        assertEquals("alice", principal.getName());
        assertSame(identity, principal.getIdentity());
    }

    @Test
    public void testResourceInvocationDefensivelyCopiesVariablesAndRejectsNulls() {
        AgentToolInvocation toolContext = new AgentToolInvocation("req-1", "alice", new JsonObject(),
                "rule-1", 2L, Instant.MAX, new JsonObject());
        assertThrows(NullPointerException.class, () -> new AgentResourceInvocation(null, "docs://a", Map.of()));
        assertThrows(NullPointerException.class, () -> new AgentResourceInvocation(toolContext, null, Map.of()));

        Map<String, String> mutable = new HashMap<>();
        mutable.put("id", "42");
        AgentResourceInvocation invocation = new AgentResourceInvocation(toolContext, "docs://items/42", mutable);
        mutable.put("id", "99");

        assertSame(toolContext, invocation.getContext());
        assertEquals("docs://items/42", invocation.getUri());
        assertEquals(Map.of("id", "42"), invocation.getVariables());
        assertThrows(UnsupportedOperationException.class, () -> invocation.getVariables().put("k", "v"));
    }
}

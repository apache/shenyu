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

package org.apache.shenyu.plugin.mcp.server.session;

import io.modelcontextprotocol.common.McpTransportContext;
import io.modelcontextprotocol.server.McpAsyncServerExchange;
import io.modelcontextprotocol.server.McpSyncServerExchange;
import io.modelcontextprotocol.spec.McpLoggableSession;
import io.modelcontextprotocol.spec.McpSchema;
import io.modelcontextprotocol.spec.McpServerSession;
import org.junit.jupiter.api.Test;
import org.springframework.ai.chat.model.ToolContext;

import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.mock;

class McpSessionHelperTest {

    @Test
    void resolvesPublicSessionIdWithoutRequiringConcreteServerSession() {
        final McpSyncServerExchange exchange = exchange(mock(McpLoggableSession.class));
        final ToolContext context = new ToolContext(Map.of("exchange", exchange));
        assertEquals("public-id", McpSessionHelper.getSessionId(McpSessionHelper.getMcpSyncServerExchange(context)));
    }

    @Test
    void retainsCompatibilityForExplicitSessionAccess() {
        final McpServerSession session = mock(McpServerSession.class);
        assertSame(session, McpSessionHelper.getSession(exchange(session)));
        assertEquals("0.18.3", McpSessionHelper.getSupportedSdkVersion());
    }

    @Test
    void explicitLegacyAccessRejectsOtherSessionImplementations() {
        final McpSyncServerExchange exchange = exchange(mock(McpLoggableSession.class));
        assertThrows(IllegalArgumentException.class, () -> McpSessionHelper.getSession(exchange));
        assertEquals("public-id", McpSessionHelper.getSessionId(exchange));
    }

    @Test
    void missingExchangeIsRejected() {
        assertThrows(IllegalArgumentException.class, () -> McpSessionHelper.getSessionId(null));
    }

    private McpSyncServerExchange exchange(final McpLoggableSession session) {
        return new McpSyncServerExchange(new McpAsyncServerExchange("public-id", session, McpSchema.ClientCapabilities.builder().build(),
                new McpSchema.Implementation("test-client", "1.0"), McpTransportContext.create(Map.of())));
    }
}

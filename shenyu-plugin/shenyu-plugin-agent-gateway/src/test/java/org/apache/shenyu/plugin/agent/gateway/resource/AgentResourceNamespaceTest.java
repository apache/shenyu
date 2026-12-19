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

package org.apache.shenyu.plugin.agent.gateway.resource;

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AgentResourceNamespace}.
 */
public final class AgentResourceNamespaceTest {

    @Test
    public void testExposeEncodesLiteralAndPreservesTemplateVariables() {
        String staticExposed = AgentResourceNamespace.expose("orders-srv", "docs://item/{id}?a=1", false);
        assertTrue(staticExposed.startsWith("mcp-resource://orders-srv/"));
        assertTrue(staticExposed.contains("%7Bid%7D"));

        String templateExposed = AgentResourceNamespace.expose("orders-srv", "docs://item/{id}/detail/{sub_id}", true);
        assertTrue(templateExposed.startsWith("mcp-resource://orders-srv/"));
        assertTrue(templateExposed.contains("{id}"));
        assertTrue(templateExposed.contains("{sub_id}"));
    }

    @Test
    public void testExposeRejectsInvalidServerNamesOrOversizedUris() {
        assertThrows(IllegalArgumentException.class, () -> AgentResourceNamespace.expose(null, "docs://a", false));
        assertThrows(IllegalArgumentException.class, () -> AgentResourceNamespace.expose("bad/srv", "docs://a", false));
        assertThrows(IllegalArgumentException.class, () -> AgentResourceNamespace.expose("a".repeat(49), "docs://a", false));
        assertThrows(IllegalArgumentException.class, () -> AgentResourceNamespace.expose("srv", null, false));
        assertThrows(IllegalArgumentException.class, () -> AgentResourceNamespace.expose("srv", "x".repeat(4097), false));
    }

    @Test
    public void testOriginalRecoversCanonicalUriAndRejectsMismatchOrNonCanonicalEncoding() {
        String exposed = AgentResourceNamespace.expose("orders-srv", "docs://orders/42?lang=zh", false);
        assertEquals("docs://orders/42?lang=zh", AgentResourceNamespace.original("orders-srv", exposed));

        assertThrows(IllegalArgumentException.class,
                () -> AgentResourceNamespace.original("other-srv", exposed));
        assertThrows(IllegalArgumentException.class,
                () -> AgentResourceNamespace.original("orders-srv", "mcp-resource://orders-srv/docs%3a%2f%2fa"));
    }
}

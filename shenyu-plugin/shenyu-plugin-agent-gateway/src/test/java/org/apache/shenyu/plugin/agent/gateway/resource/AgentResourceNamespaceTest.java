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

import java.util.List;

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

    @Test
    void onlyUniqueVariableBoundariesCanBeReversed() {
        String template = "library://books/{category}/{title}/{edition}.json";
        String exposed = AgentResourceNamespace.expose("library", template, true)
                .replace("{category}", "fiction").replace("{title}", "Dune").replace("{edition}", "1");
        assertEquals("library://books/fiction/Dune/1.json", AgentResourceNamespace.original("library", exposed, template));
        assertThrows(IllegalArgumentException.class, () -> AgentResourceNamespace.original("library", exposed.replace("Dune", "a%2Fb"), template));
        assertThrows(IllegalArgumentException.class, () -> AgentResourceNamespace.original("library", exposed.replace("Dune%2F", ""), template));
        String adjacent = "library://books/{first}{second}";
        String joined = AgentResourceNamespace.expose("library", adjacent, true).replace("{first}{second}", "abc");
        assertThrows(IllegalArgumentException.class, () -> AgentResourceNamespace.original("library", joined, adjacent));
    }

    @Test
    public void testOriginalTemplatePreservesSingleEncodedVariables() {
        String template = "library://books/{title}";
        String exposedTemplate = AgentResourceNamespace.expose("library", template, true);
        assertEquals("mcp-resource://library/library%3A%2F%2Fbooks%2F{title}", exposedTemplate);

        assertEquals("library://books/Dune",
                AgentResourceNamespace.original("library", exposedTemplate.replace("{title}", "Dune"), template));
        assertEquals("library://books/Little%20Prince",
                AgentResourceNamespace.original("library", exposedTemplate.replace("{title}", "Little%20Prince"), template));
        assertEquals("library://books/%E4%B8%89%E4%BD%93",
                AgentResourceNamespace.original("library", exposedTemplate.replace("{title}", "%E4%B8%89%E4%BD%93"), template));
        assertEquals("library://books/100%25",
                AgentResourceNamespace.original("library", exposedTemplate.replace("{title}", "100%25"), template));
        assertEquals("library://books/a%2Fb",
                AgentResourceNamespace.original("library", exposedTemplate.replace("{title}", "a%2Fb"), template));
        assertEquals("library://books/a%2fb",
                AgentResourceNamespace.original("library", exposedTemplate.replace("{title}", "a%2fb"), template));
        assertEquals("library://books/a-b_c.d~e",
                AgentResourceNamespace.original("library", exposedTemplate.replace("{title}", "a-b_c.d~e"), template));

        assertThrows(IllegalArgumentException.class,
                () -> AgentResourceNamespace.original("other", exposedTemplate.replace("{title}", "Dune"), template));
        assertThrows(IllegalArgumentException.class,
                () -> AgentResourceNamespace.original("library", "mcp-resource://library/library%3a%2f%2fbooks%2fDune", template));
        assertThrows(IllegalArgumentException.class,
                () -> AgentResourceNamespace.original("library", exposedTemplate.replace("{title}", "Little Prince"), template));
        assertThrows(IllegalArgumentException.class,
                () -> AgentResourceNamespace.original("library", exposedTemplate.replace("{title}", "100%"), template));
        assertThrows(IllegalArgumentException.class,
                () -> AgentResourceNamespace.original("library", exposedTemplate.replace("{title}", "%GG"), template));
        assertThrows(IllegalArgumentException.class,
                () -> AgentResourceNamespace.original("library", exposedTemplate.replace("{title}", "%FF"), template));
        assertThrows(IllegalArgumentException.class,
                () -> AgentResourceNamespace.original("library", exposedTemplate.replace("{title}", "a/b"), template));
        for (String nonCanonical : List.of("?x", "#frag", "a:b", "user@host", "a=1", "a;b", "三体")) {
            assertThrows(IllegalArgumentException.class,
                    () -> AgentResourceNamespace.original("library", exposedTemplate.replace("{title}", nonCanonical), template));
        }
        assertThrows(IllegalArgumentException.class,
                () -> AgentResourceNamespace.original("library", "mcp-resource://library/pair%3A%2F%2Fa%2Fb", "pair://{id}/{id}"));
    }
}

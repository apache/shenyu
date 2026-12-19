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

package org.apache.shenyu.plugin.mcp.server.definition;

import org.junit.jupiter.api.Test;
import org.springframework.ai.tool.definition.ToolDefinition;
import org.springframework.ai.tool.support.ToolUtils;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test cases for {@link ShenyuToolDefinition}.
 */
public final class ShenyuToolDefinitionTest {

    @Test
    public void testConstructorRejectsBlankRequiredFields() {
        assertThrows(IllegalArgumentException.class, () -> new ShenyuToolDefinition("", "desc", "{}", "{}"));
        assertThrows(IllegalArgumentException.class, () -> new ShenyuToolDefinition("tool", " ", "{}", "{}"));
        assertThrows(IllegalArgumentException.class, () -> new ShenyuToolDefinition("tool", "desc", null, "{}"));
        assertThrows(IllegalArgumentException.class, () -> new ShenyuToolDefinition("tool", "desc", "{}", ""));
    }

    @Test
    public void testBuilderPreservesExplicitDescriptionAndDerivesBlankDescriptionFromName() {
        ToolDefinition explicit = ShenyuToolDefinition.builder()
                .name("getOrderById")
                .description("Query order by ID")
                .requestConfig("{\"method\":\"GET\"}")
                .inputSchema("{\"type\":\"object\"}")
                .build();

        ShenyuToolDefinition explicitDef = assertInstanceOf(ShenyuToolDefinition.class, explicit);
        assertEquals("getOrderById", explicitDef.name());
        assertEquals("Query order by ID", explicitDef.description());
        assertEquals("{\"method\":\"GET\"}", explicitDef.requestConfig());
        assertEquals("{\"type\":\"object\"}", explicitDef.inputSchema());

        ToolDefinition derived = ShenyuToolDefinition.builder()
                .name("getOrderById")
                .description("   ")
                .requestConfig("{\"method\":\"GET\"}")
                .inputSchema("{\"type\":\"object\"}")
                .build();

        assertEquals(ToolUtils.getToolDescriptionFromName("getOrderById"), derived.description());
    }
}

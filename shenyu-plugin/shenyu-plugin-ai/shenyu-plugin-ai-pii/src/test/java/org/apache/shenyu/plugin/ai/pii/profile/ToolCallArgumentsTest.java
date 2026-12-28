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

package org.apache.shenyu.plugin.ai.pii.profile;

import com.google.gson.JsonNull;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import com.google.gson.JsonPrimitive;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link ToolCallArguments} and {@link ArgumentValueSlot}.
 */
class ToolCallArgumentsTest {

    @Test
    void testIsMalformedDistinguishesAbsentBlankAndStructuredJsonFromInvalidShapes() {
        assertFalse(ToolCallArguments.isMalformed(null));
        assertFalse(ToolCallArguments.isMalformed(new JsonPrimitive("")));
        assertFalse(ToolCallArguments.isMalformed(new JsonPrimitive("   \t\n ")));
        assertFalse(ToolCallArguments.isMalformed(new JsonPrimitive("{\"k\":\"v\"}")));
        assertFalse(ToolCallArguments.isMalformed(new JsonPrimitive("[\"a\",1]")));

        assertTrue(ToolCallArguments.isMalformed(JsonNull.INSTANCE));
        assertTrue(ToolCallArguments.isMalformed(new JsonPrimitive(42)));
        assertTrue(ToolCallArguments.isMalformed(new JsonPrimitive(true)));
        assertTrue(ToolCallArguments.isMalformed(new JsonObject()));
        assertTrue(ToolCallArguments.isMalformed(new JsonPrimitive("42")));
        assertTrue(ToolCallArguments.isMalformed(new JsonPrimitive("\"scalar\"")));
        assertTrue(ToolCallArguments.isMalformed(new JsonPrimitive("{unclosed")));
    }

    @Test
    void testCollectSlotsSkipsAbsentNonStringBlankOrMalformedArguments() {
        JsonObject holder = new JsonObject();
        List<PiiTextSlot> slots = new ArrayList<>();

        ToolCallArguments.collectSlots(holder, "arguments", slots);
        holder.addProperty("arguments", 100);
        ToolCallArguments.collectSlots(holder, "arguments", slots);
        holder.addProperty("arguments", "   ");
        ToolCallArguments.collectSlots(holder, "arguments", slots);
        holder.addProperty("arguments", "\"scalar\"");
        ToolCallArguments.collectSlots(holder, "arguments", slots);
        holder.addProperty("arguments", "{broken");
        ToolCallArguments.collectSlots(holder, "arguments", slots);

        assertTrue(slots.isEmpty());
    }

    @Test
    void testCollectSlotsDecodesEscapesAndPreservesRootAcrossMultipleReplacements() {
        JsonObject holder = new JsonObject();
        holder.addProperty("arguments",
                "[{\"email\":\"alice\\u0040example.com\",\"meta\":null},[\"13800138000\",99,false]]");

        List<PiiTextSlot> slots = new ArrayList<>();
        ToolCallArguments.collectSlots(holder, "arguments", slots);

        assertEquals(List.of("alice@example.com", "13800138000", "99", "false"),
                slots.stream().map(PiiTextSlot::text).toList());

        slots.get(0).replace("<EMAIL>");
        slots.get(1).replace("<PHONE_CN>");

        assertEquals("<EMAIL>", slots.get(0).text());
        assertEquals("<PHONE_CN>", slots.get(1).text());
        assertEquals(
                JsonParser.parseString("[{\"email\":\"<EMAIL>\",\"meta\":null},[\"<PHONE_CN>\",99,false]]"),
                JsonParser.parseString(holder.get("arguments").getAsString()));
    }
}

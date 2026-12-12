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

package org.apache.shenyu.plugin.mcp.server.request;

import com.google.gson.JsonElement;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link ParameterFormatter}.
 */
public final class ParameterFormatterTest {

    @Test
    public void testNullEmptyAndBlankStringsReturnJsonPrimitive() {
        JsonElement nullResult = ParameterFormatter.tryParseJsonString(null);
        assertTrue(nullResult.isJsonPrimitive());
        assertEquals("", nullResult.getAsString());

        JsonElement emptyResult = ParameterFormatter.tryParseJsonString("");
        assertTrue(emptyResult.isJsonPrimitive());
        assertEquals("", emptyResult.getAsString());

        JsonElement blankResult = ParameterFormatter.tryParseJsonString("   ");
        assertTrue(blankResult.isJsonPrimitive());
        assertEquals("   ", blankResult.getAsString());
    }

    @Test
    public void testParsesValidJsonObjectAndArrayStrings() {
        JsonElement object = ParameterFormatter.tryParseJsonString("  {\"id\":1,\"name\":\"shenyu\"}  ");
        assertTrue(object.isJsonObject());
        assertEquals(1, object.getAsJsonObject().get("id").getAsInt());
        assertEquals("shenyu", object.getAsJsonObject().get("name").getAsString());

        JsonElement array = ParameterFormatter.tryParseJsonString(" [\"a\", \"b\"] ");
        assertTrue(array.isJsonArray());
        assertEquals(2, array.getAsJsonArray().size());
        assertEquals("a", array.getAsJsonArray().get(0).getAsString());
    }

    @Test
    public void testMalformedJsonAndPlainTextFallbackToOriginalStringPrimitive() {
        JsonElement malformedObject = ParameterFormatter.tryParseJsonString("{\"invalid\"::}");
        assertTrue(malformedObject.isJsonPrimitive());
        assertEquals("{\"invalid\"::}", malformedObject.getAsString());

        JsonElement malformedArray = ParameterFormatter.tryParseJsonString("[1, 2");
        assertTrue(malformedArray.isJsonPrimitive());
        assertEquals("[1, 2", malformedArray.getAsString());

        JsonElement plain = ParameterFormatter.tryParseJsonString("plain-value");
        assertTrue(plain.isJsonPrimitive());
        assertEquals("plain-value", plain.getAsString());
    }
}

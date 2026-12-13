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

package org.apache.shenyu.k8s.common;

import com.google.gson.JsonArray;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;

/**
 * Test cases for {@link JsonFields}.
 */
public final class JsonFieldsTest {

    private static final JsonObject SAMPLE = JsonParser.parseString("{"
            + "\"str\":\"hello\","
            + "\"num\":9195,"
            + "\"numStr\":\"8080\","
            + "\"badNum\":\"not-a-number\","
            + "\"bool\":true,"
            + "\"nil\":null,"
            + "\"obj\":{\"nested\":\"ok\"},"
            + "\"arr\":[1,2]"
            + "}").getAsJsonObject();

    @Test
    public void testGetStringHandlesNullMissingAndMistypedValues() {
        assertNull(JsonFields.getString(null, "str"));
        assertNull(JsonFields.getString(SAMPLE, "missing"));
        assertNull(JsonFields.getString(SAMPLE, "nil"));
        assertNull(JsonFields.getString(SAMPLE, "obj"));
        assertNull(JsonFields.getString(SAMPLE, "arr"));
        assertEquals("hello", JsonFields.getString(SAMPLE, "str"));
        assertEquals("9195", JsonFields.getString(SAMPLE, "num"));
        assertEquals("true", JsonFields.getString(SAMPLE, "bool"));
    }

    @Test
    public void testGetLongHandlesNumericStringInvalidAndNullValues() {
        assertNull(JsonFields.getLong(null, "num"));
        assertNull(JsonFields.getLong(SAMPLE, "missing"));
        assertNull(JsonFields.getLong(SAMPLE, "nil"));
        assertNull(JsonFields.getLong(SAMPLE, "obj"));
        assertNull(JsonFields.getLong(SAMPLE, "arr"));
        assertNull(JsonFields.getLong(SAMPLE, "badNum"));
        assertNull(JsonFields.getLong(SAMPLE, "bool"));
        assertEquals(Long.valueOf(9195L), JsonFields.getLong(SAMPLE, "num"));
        assertEquals(Long.valueOf(8080L), JsonFields.getLong(SAMPLE, "numStr"));
    }

    @Test
    public void testGetJsonObjectAndArrayReturnNullOnWrongTypes() {
        assertNull(JsonFields.getJsonObject(null, "obj"));
        assertNull(JsonFields.getJsonObject(SAMPLE, "missing"));
        assertNull(JsonFields.getJsonObject(SAMPLE, "nil"));
        assertNull(JsonFields.getJsonObject(SAMPLE, "arr"));
        assertNull(JsonFields.getJsonObject(SAMPLE, "str"));
        JsonObject nested = JsonFields.getJsonObject(SAMPLE, "obj");
        assertNotNull(nested);
        assertEquals("ok", JsonFields.getString(nested, "nested"));

        assertNull(JsonFields.getJsonArray(null, "arr"));
        assertNull(JsonFields.getJsonArray(SAMPLE, "missing"));
        assertNull(JsonFields.getJsonArray(SAMPLE, "nil"));
        assertNull(JsonFields.getJsonArray(SAMPLE, "obj"));
        assertNull(JsonFields.getJsonArray(SAMPLE, "str"));
        JsonArray arr = JsonFields.getJsonArray(SAMPLE, "arr");
        assertNotNull(arr);
        assertEquals(2, arr.size());
    }
}

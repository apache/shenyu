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

import com.google.gson.JsonArray;
import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import org.junit.jupiter.api.Test;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.Base64;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link PiiContentParts}.
 */
class PiiContentPartsTest {

    @Test
    void testCollectPartSlotsExtractsTextDocumentAndFileWhileSkippingUnsupportedShapes() {
        String encodedFile = Base64.getEncoder().encodeToString("file-secret".getBytes(StandardCharsets.UTF_8));
        JsonArray parts = JsonParser.parseString("["
                + "\"primitive-part\","
                + "{\"type\":123,\"text\":\"untyped-text\"},"
                + "{\"type\":\"document\",\"text\":\"doc-caption\","
                + "\"source\":{\"type\":\"text\",\"data\":\"doc-body\"}},"
                + "{\"type\":\"document\",\"source\":\"not-an-object\"},"
                + "{\"type\":\"document\",\"source\":{\"type\":\"base64\",\"data\":\"YWJj\"}},"
                + "{\"type\":\"file\",\"file\":{\"file_data\":\"data:text/plain;base64," + encodedFile + "\"}},"
                + "{\"type\":\"file\",\"file\":\"not-an-object\"},"
                + "{\"type\":\"file\",\"file\":{\"file_data\":\"data:image/png;base64,YWJj\"}}"
                + "]").getAsJsonArray();

        List<PiiTextSlot> slots = new ArrayList<>();
        PiiContentParts.collectPartSlots(parts, slots);

        assertEquals(List.of("untyped-text", "doc-caption", "doc-body", "file-secret"),
                slots.stream().map(PiiTextSlot::text).toList());
    }

    @Test
    void testCollectToolCallSlotsExtractsBothToolCallsArrayAndLegacyFunctionCall() {
        JsonObject message = JsonParser.parseString("{"
                + "\"tool_calls\":["
                + "\"not-an-object\","
                + "{\"type\":\"function\"},"
                + "{\"type\":\"function\",\"function\":\"not-an-object\"},"
                + "{\"type\":\"function\",\"function\":{\"name\":\"search\",\"arguments\":\"{\\\"q\\\":\\\"alice@example.com\\\"}\"}}"
                + "],"
                + "\"function_call\":{\"name\":\"legacy\",\"arguments\":\"{\\\"phone\\\":\\\"13800138000\\\"}\"}"
                + "}").getAsJsonObject();

        List<PiiTextSlot> slots = new ArrayList<>();
        PiiContentParts.collectToolCallSlots(message, slots);

        assertEquals(List.of("alice@example.com", "13800138000"),
                slots.stream().map(PiiTextSlot::text).toList());
    }

    @Test
    void testCollectFunctionCallArgumentsGatesOnFunctionCallType() {
        JsonObject matching = JsonParser.parseString(
                "{\"type\":\"function_call\",\"arguments\":\"{\\\"token\\\":\\\"abc\\\"}\"}").getAsJsonObject();

        List<PiiTextSlot> matchingSlots = new ArrayList<>();
        PiiContentParts.collectFunctionCallArguments(matching, matchingSlots);
        assertEquals(1, matchingSlots.size());
        assertEquals("abc", matchingSlots.get(0).text());

        List<PiiTextSlot> ignoredSlots = new ArrayList<>();
        JsonObject wrongType = JsonParser.parseString(
                "{\"type\":\"message\",\"arguments\":\"{\\\"token\\\":\\\"abc\\\"}\"}").getAsJsonObject();
        PiiContentParts.collectFunctionCallArguments(wrongType, ignoredSlots);
        JsonObject numericType = JsonParser.parseString(
                "{\"type\":7,\"arguments\":\"{\\\"token\\\":\\\"abc\\\"}\"}").getAsJsonObject();
        PiiContentParts.collectFunctionCallArguments(numericType, ignoredSlots);
        assertTrue(ignoredSlots.isEmpty());
    }
}

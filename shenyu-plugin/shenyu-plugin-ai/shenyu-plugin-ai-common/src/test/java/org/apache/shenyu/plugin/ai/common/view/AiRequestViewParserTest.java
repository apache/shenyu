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

package org.apache.shenyu.plugin.ai.common.view;

import org.apache.shenyu.common.ai.AiNormalizedRequestView;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.NullAndEmptySource;
import org.junit.jupiter.params.provider.ValueSource;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiRequestViewParser}.
 */
class AiRequestViewParserTest {

    @ParameterizedTest
    @NullAndEmptySource
    @ValueSource(strings = {"   ", "\n\t"})
    void testBlankBodyProducesUnsupportedEmptyReason(final String body) {
        AiNormalizedRequestView view = AiRequestViewParser.parse(
                body, AiNormalizedRequestView.ViewKind.EFFECTIVE, "mutator", 3L);

        assertFalse(view.supported());
        assertEquals("request body is empty", view.unsupportedReason());
        assertEquals(AiNormalizedRequestView.ViewKind.EFFECTIVE, view.viewKind());
        assertEquals("mutator", view.mutator());
        assertEquals(3L, view.generation());
    }

    @Test
    void testInvalidJsonAndTrailingTokensProduceUnsupportedReason() {
        AiNormalizedRequestView malformed = AiRequestViewParser.parse(
                "{\"messages\":", AiNormalizedRequestView.ViewKind.WIRE, null, 1L);
        AiNormalizedRequestView trailing = AiRequestViewParser.parse(
                "{\"messages\":[]} trailing", AiNormalizedRequestView.ViewKind.WIRE, null, 1L);

        assertFalse(malformed.supported());
        assertEquals("request body is not valid JSON", malformed.unsupportedReason());
        assertFalse(trailing.supported());
        assertEquals("request body is not valid JSON", trailing.unsupportedReason());
    }

    @Test
    void testNonObjectAndUnrecognizedObjectProduceSpecificUnsupportedReasons() {
        AiNormalizedRequestView arrayRoot = AiRequestViewParser.parse(
                "[{\"role\":\"user\"}]", AiNormalizedRequestView.ViewKind.WIRE, null, 1L);
        AiNormalizedRequestView nonArrayMessages = AiRequestViewParser.parse(
                "{\"messages\":\"not-an-array\"}", AiNormalizedRequestView.ViewKind.WIRE, null, 2L);

        assertFalse(arrayRoot.supported());
        assertEquals("request body is not a JSON object", arrayRoot.unsupportedReason());
        assertFalse(nonArrayMessages.supported());
        assertEquals("no known AI protocol fields", nonArrayMessages.unsupportedReason());
    }

    @Test
    void testChatShapeHandlesMixedMessageFormsAndNonScalarFields() {
        String exactLimit = "a".repeat(AiNormalizedRequestView.MAX_MESSAGE_CHARS);
        String overLimit = exactLimit + "Z";
        String body = "{\"model\":123,\"stream\":\"yes\",\"tools\":\"invalid\",\"messages\":["
                + "null,"
                + "{\"role\":42,\"content\":null,\"tool_calls\":null},"
                + "{\"role\":\"user\",\"content\":\"" + exactLimit + "\"},"
                + "{\"role\":\"assistant\",\"content\":\"" + overLimit + "\",\"tool_calls\":[]},"
                + "{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"part\"}]}"
                + "]}";

        AiNormalizedRequestView view = AiRequestViewParser.parse(
                body, AiNormalizedRequestView.ViewKind.WIRE, null, 1L);

        assertTrue(view.supported());
        assertEquals("openai-chat", view.protocol());
        assertEquals("CHAT_COMPLETION", view.operation());
        assertNull(view.model());
        assertFalse(view.stream());
        assertFalse(view.toolsPresent());
        assertTrue(view.toolCallsPresent());
        assertEquals(5, view.messages().size());

        AiNormalizedRequestView.BoundedMessage nullEntry = view.messages().get(0);
        assertNull(nullEntry.role());
        assertEquals(AiNormalizedRequestView.ContentKind.OPAQUE, nullEntry.contentKind());

        AiNormalizedRequestView.BoundedMessage nullContent = view.messages().get(1);
        assertNull(nullContent.role());
        assertEquals(AiNormalizedRequestView.ContentKind.OPAQUE, nullContent.contentKind());

        AiNormalizedRequestView.BoundedMessage exact = view.messages().get(2);
        assertEquals(AiNormalizedRequestView.ContentKind.TEXT, exact.contentKind());
        assertFalse(exact.truncated());
        assertEquals(exactLimit, exact.textPrefix());

        AiNormalizedRequestView.BoundedMessage truncated = view.messages().get(3);
        assertTrue(truncated.truncated());
        assertEquals(overLimit.length(), truncated.charCount());
        assertEquals(exactLimit, truncated.textPrefix());

        AiNormalizedRequestView.BoundedMessage structured = view.messages().get(4);
        assertEquals(AiNormalizedRequestView.ContentKind.STRUCTURED, structured.contentKind());
        assertNull(structured.textPrefix());
    }

    @Test
    void testResponsesShapeRecognizesStreamAndToolsMetadata() {
        String body = "{\"model\":\"o3-mini\",\"stream\":true,\"input\":[{\"role\":\"user\"}],"
                + "\"tools\":[{\"type\":\"function\"}]}";

        AiNormalizedRequestView view = AiRequestViewParser.parse(
                body, AiNormalizedRequestView.ViewKind.EFFECTIVE, "aiPrompt", 2L);

        assertTrue(view.supported());
        assertEquals("openai-responses", view.protocol());
        assertEquals("RESPONSE", view.operation());
        assertEquals("o3-mini", view.model());
        assertTrue(view.stream());
        assertTrue(view.toolsPresent());
        assertFalse(view.toolCallsPresent());
        assertTrue(view.messages().isEmpty());
        assertEquals("aiPrompt", view.mutator());
    }
}

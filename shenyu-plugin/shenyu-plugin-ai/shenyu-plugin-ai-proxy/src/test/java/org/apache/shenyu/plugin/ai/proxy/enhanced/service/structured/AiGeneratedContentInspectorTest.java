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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service.structured;

import org.apache.shenyu.common.dto.convert.rule.AiStructuredOutputConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiContentCompliance;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiStructuredOutputPolicy;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiGeneratedContentInspector}.
 */
class AiGeneratedContentInspectorTest {

    private static final AiStructuredOutputPolicy POLICY = policy();

    @Test
    void testBlankAndMalformedEnvelopesAreClassifiedAsMalformedEnvelope() {
        AiGeneratedContentInspector.AiContentInspection blank =
                AiGeneratedContentInspector.classify(POLICY, "   ");
        assertEquals(AiContentCompliance.MALFORMED_ENVELOPE, blank.compliance());
        assertEquals("empty response envelope", blank.summary());
        assertNull(blank.previousOutput());

        AiGeneratedContentInspector.AiContentInspection invalidJson =
                AiGeneratedContentInspector.classify(POLICY, "{not-json");
        assertEquals(AiContentCompliance.MALFORMED_ENVELOPE, invalidJson.compliance());
        assertTrue(invalidJson.summary().startsWith("response envelope is not valid JSON: "));

        AiGeneratedContentInspector.AiContentInspection notObject =
                AiGeneratedContentInspector.classify(POLICY, "[\"choice\"]");
        assertEquals(AiContentCompliance.MALFORMED_ENVELOPE, notObject.compliance());
        assertEquals("response envelope has no chat completion choices", notObject.summary());

        AiGeneratedContentInspector.AiContentInspection missingChoices =
                AiGeneratedContentInspector.classify(POLICY, "{\"choices\":{}}");
        assertEquals(AiContentCompliance.MALFORMED_ENVELOPE, missingChoices.compliance());
        assertEquals("response envelope has no chat completion choices", missingChoices.summary());

        AiGeneratedContentInspector.AiContentInspection emptyChoices =
                AiGeneratedContentInspector.classify(POLICY, "{\"choices\":[]}");
        assertEquals(AiContentCompliance.MALFORMED_ENVELOPE, emptyChoices.compliance());
        assertEquals("response envelope has no chat completion choices", emptyChoices.summary());
    }

    @Test
    void testUpstreamDeclaredOutcomesTakePrecedenceOverGeneratedContent() {
        AiGeneratedContentInspector.AiContentInspection toolCallsByReason =
                AiGeneratedContentInspector.classify(POLICY,
                        "{\"choices\":[{\"message\":{\"content\":\"{}\"},\"finish_reason\":\"tool_calls\"}]}");
        assertEquals(AiContentCompliance.TOOL_CALLS_PRESENT, toolCallsByReason.compliance());

        AiGeneratedContentInspector.AiContentInspection toolCallsByMessage =
                AiGeneratedContentInspector.classify(POLICY,
                        "{\"choices\":[{\"message\":{\"content\":\"{}\",\"tool_calls\":[]}}]}");
        assertEquals(AiContentCompliance.TOOL_CALLS_PRESENT, toolCallsByMessage.compliance());

        AiGeneratedContentInspector.AiContentInspection refusal =
                AiGeneratedContentInspector.classify(POLICY,
                        "{\"choices\":[{\"message\":{\"content\":\"{}\"},\"finish_reason\":\"content_filter\"}]}");
        assertEquals(AiContentCompliance.REFUSAL, refusal.compliance());
        assertEquals("upstream declared content_filter", refusal.summary());

        AiGeneratedContentInspector.AiContentInspection truncated =
                AiGeneratedContentInspector.classify(POLICY,
                        "{\"choices\":[{\"message\":{\"content\":\"{}\"},\"finish_reason\":\"length\"}]}");
        assertEquals(AiContentCompliance.TRUNCATED, truncated.compliance());
        assertEquals("upstream declared finish_reason length", truncated.summary());
        assertNull(truncated.previousOutput());
    }

    @Test
    void testAbsentBlankAndStructuredContentFieldsAreClassified() {
        assertEquals(AiContentCompliance.EMPTY,
                AiGeneratedContentInspector.classify(POLICY, "{\"choices\":[{\"message\":{}}]}").compliance());
        assertEquals(AiContentCompliance.EMPTY,
                AiGeneratedContentInspector.classify(POLICY,
                        "{\"choices\":[{\"message\":{\"content\":null}}]}").compliance());
        assertEquals(AiContentCompliance.EMPTY,
                AiGeneratedContentInspector.classify(POLICY,
                        "{\"choices\":[{\"message\":{\"content\":\"   \"}}]}").compliance());

        AiGeneratedContentInspector.AiContentInspection structured =
                AiGeneratedContentInspector.classify(POLICY,
                        "{\"choices\":[{\"message\":{\"content\":{\"answer\":1}}}]}");
        assertEquals(AiContentCompliance.SCHEMA_MISMATCH, structured.compliance());
        assertEquals("generated content is not a text field, structured-output contracts apply to text", structured.summary());
    }

    @Test
    void testGeneratedContentIsClassifiedAgainstOperatorSchema() {
        AiGeneratedContentInspector.AiContentInspection invalidJson =
                AiGeneratedContentInspector.classify(POLICY,
                        "{\"choices\":[{\"message\":{\"content\":\"{not-json\"}}]}");
        assertEquals(AiContentCompliance.INVALID_JSON, invalidJson.compliance());
        assertTrue(invalidJson.summary().startsWith("generated content is not valid JSON: "));
        assertEquals("{not-json", invalidJson.previousOutput());

        AiGeneratedContentInspector.AiContentInspection mismatch =
                AiGeneratedContentInspector.classify(POLICY,
                        "{\"choices\":[{\"message\":{\"content\":\"{\\\"answer\\\":\\\"text\\\"}\"}}]}");
        assertEquals(AiContentCompliance.SCHEMA_MISMATCH, mismatch.compliance());
        assertTrue(mismatch.summary().startsWith("generated content violates the operator schema: "));
        assertEquals("{\"answer\":\"text\"}", mismatch.previousOutput());

        AiGeneratedContentInspector.AiContentInspection valid =
                AiGeneratedContentInspector.classify(POLICY,
                        "{\"choices\":[{\"message\":{\"content\":\"{\\\"answer\\\":42}\"}}]}");
        assertEquals(AiContentCompliance.VALID, valid.compliance());
        assertNull(valid.summary());
        assertNull(valid.previousOutput());
    }

    @Test
    void testLongGeneratedOutputIsBoundedInEvidenceAndSummary() {
        String longInvalid = "{".repeat(2048) + "invalid";
        AiGeneratedContentInspector.AiContentInspection inspection =
                AiGeneratedContentInspector.classify(POLICY,
                        "{\"choices\":[{\"message\":{\"content\":\"" + longInvalid + "\"}}]}");

        assertEquals(AiContentCompliance.INVALID_JSON, inspection.compliance());
        assertTrue(inspection.previousOutput().length() <= 2048 + "...(truncated)".length());
        assertTrue(inspection.previousOutput().endsWith("...(truncated)"));
        assertTrue(inspection.summary().length() <= 512 + "...(truncated)".length());
    }

    private static AiStructuredOutputPolicy policy() {
        AiStructuredOutputConfig config = new AiStructuredOutputConfig();
        config.setSchema("{\"type\":\"object\",\"properties\":{\"answer\":{\"type\":\"integer\"}},\"required\":[\"answer\"]}");
        return AiStructuredOutputPolicy.of(config);
    }
}

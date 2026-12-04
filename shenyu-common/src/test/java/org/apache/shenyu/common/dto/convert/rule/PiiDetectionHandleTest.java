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

package org.apache.shenyu.common.dto.convert.rule;

import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link PiiDetectionHandle}.
 */
final class PiiDetectionHandleTest {

    @Test
    void testDefaultInstance() {
        PiiDetectionHandle handle = PiiDetectionHandle.newDefaultInstance();
        assertEquals("", handle.getDetectors());
        assertEquals("", handle.getCustomPatterns());
        assertEquals("", handle.getActions());
        assertEquals(PiiDetectionHandle.DEFAULT_ACTION, handle.getDefaultAction());
        assertEquals(PiiDetectionHandle.DEFAULT_SCOPE, handle.getScope());
        assertEquals(PiiDetectionHandle.DEFAULT_MAX_BODY_SIZE, handle.getMaxBodySize());
        assertEquals(PiiDetectionHandle.DEFAULT_DETECTOR_TIMEOUT_MS, handle.getDetectorTimeoutMs());
        assertFalse(handle.isFailClosed());
        assertEquals(Collections.emptyList(), handle.parsedDetectors());
        assertEquals(Collections.emptyMap(), handle.parsedCustomPatterns());
        assertEquals(Collections.emptyMap(), handle.parsedActions());
        assertTrue(handle.scansRequest());
        assertFalse(handle.scansResponse());
    }

    @Test
    void testParsedDetectorsPreservesOrderAndDeduplicates() {
        PiiDetectionHandle handle = new PiiDetectionHandle();
        handle.setDetectors(null);
        assertEquals(Collections.emptyList(), handle.parsedDetectors());

        handle.setDetectors("   ");
        assertEquals(Collections.emptyList(), handle.parsedDetectors());

        handle.setDetectors(" EMAIL , PHONE_CN , , EMAIL , CREDIT_CARD ");
        assertEquals(List.of("EMAIL", "PHONE_CN", "CREDIT_CARD"), handle.parsedDetectors());
    }

    @Test
    void testParsedCustomPatternsSkipsMalformedLinesAndKeepsRegexEquals() {
        PiiDetectionHandle handle = new PiiDetectionHandle();
        handle.setCustomPatterns(null);
        assertEquals(Collections.emptyMap(), handle.parsedCustomPatterns());

        handle.setCustomPatterns("   \n  ");
        assertEquals(Collections.emptyMap(), handle.parsedCustomPatterns());

        handle.setCustomPatterns(String.join("\n",
                "EMPLOYEE_ID = EMP-[0-9]{6} ",
                "malformed_without_separator",
                "=missing_type",
                "MISSING_REGEX=",
                "SIGNED_TOKEN=tok=[a-z0-9]+",
                "API_SECRET = sk-[A-Za-z0-9]{16}"));

        Map<String, String> patterns = handle.parsedCustomPatterns();
        assertEquals(3, patterns.size());
        assertEquals(List.of("EMPLOYEE_ID", "SIGNED_TOKEN", "API_SECRET"), new ArrayList<>(patterns.keySet()));
        assertEquals("EMP-[0-9]{6}", patterns.get("EMPLOYEE_ID"));
        assertEquals("tok=[a-z0-9]+", patterns.get("SIGNED_TOKEN"));
        assertEquals("sk-[A-Za-z0-9]{16}", patterns.get("API_SECRET"));
    }

    @Test
    void testParsedActionsSkipsInvalidEntries() {
        PiiDetectionHandle handle = new PiiDetectionHandle();
        handle.setActions(null);
        assertEquals(Collections.emptyMap(), handle.parsedActions());

        handle.setActions(" NATIONAL_ID_CN = BLOCK , INVALID , =BLOCK , TRAILING= , EMAIL=MASK ");
        Map<String, String> actions = handle.parsedActions();
        assertEquals(2, actions.size());
        assertEquals("BLOCK", actions.get("NATIONAL_ID_CN"));
        assertEquals("MASK", actions.get("EMAIL"));
    }

    @Test
    void testScanDirectionsHandleBlankNullAndCaseInsensitiveScopes() {
        PiiDetectionHandle handle = new PiiDetectionHandle();
        handle.setScope(null);
        assertTrue(handle.scansRequest());
        assertFalse(handle.scansResponse());

        handle.setScope("   ");
        assertTrue(handle.scansRequest());
        assertFalse(handle.scansResponse());

        handle.setScope("RESPONSE");
        assertFalse(handle.scansRequest());
        assertTrue(handle.scansResponse());

        handle.setScope(" Request , response ");
        assertTrue(handle.scansRequest());
        assertTrue(handle.scansResponse());

        handle.setScope("headers");
        assertFalse(handle.scansRequest());
        assertFalse(handle.scansResponse());
    }

    @Test
    void testMutatorsAndJsonRoundTrip() {
        PiiDetectionHandle handle = new PiiDetectionHandle();
        handle.setDetectors("EMAIL,PHONE_CN");
        handle.setCustomPatterns("ORDER_NO=ORD-[0-9]+");
        handle.setActions("PHONE_CN=BLOCK");
        handle.setDefaultAction("MASK");
        handle.setScope("request,response");
        handle.setMaxBodySize(0L);
        handle.setFailClosed(true);
        handle.setDetectorTimeoutMs(150L);

        String json = GsonUtils.getInstance().toJson(handle);
        PiiDetectionHandle decoded = GsonUtils.getInstance().fromJson(json, PiiDetectionHandle.class);

        assertEquals("EMAIL,PHONE_CN", decoded.getDetectors());
        assertEquals("ORDER_NO=ORD-[0-9]+", decoded.getCustomPatterns());
        assertEquals("PHONE_CN=BLOCK", decoded.getActions());
        assertEquals("MASK", decoded.getDefaultAction());
        assertEquals("request,response", decoded.getScope());
        assertEquals(0L, decoded.getMaxBodySize());
        assertTrue(decoded.isFailClosed());
        assertEquals(150L, decoded.getDetectorTimeoutMs());
        assertTrue(decoded.scansRequest());
        assertTrue(decoded.scansResponse());
    }
}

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

package org.apache.shenyu.plugin.ai.pii.audit;

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;

/**
 * Test cases for {@link PiiAuditRecord} and {@link LoggingPiiAuditSink}.
 */
class PiiAuditRecordTest {

    @Test
    void testAccessorsEqualsHashCodeAndToString() {
        PiiAuditRecord baseline = new PiiAuditRecord("EMAIL", 2, "request", "REDACT", "rule-1");

        assertEquals("EMAIL", baseline.getPiiType());
        assertEquals(2, baseline.getCount());
        assertEquals("request", baseline.getDirection());
        assertEquals("REDACT", baseline.getAction());
        assertEquals("rule-1", baseline.getRuleId());
        PiiAuditRecord identical = new PiiAuditRecord("EMAIL", 2, "request", "REDACT", "rule-1");
        assertEquals(baseline, baseline);
        assertEquals(baseline, identical);
        assertEquals(baseline.hashCode(), identical.hashCode());
        assertNotEquals(baseline, null);
        assertNotEquals(baseline, "not-a-record");
        assertNotEquals(baseline, new PiiAuditRecord("PHONE_CN", 2, "request", "REDACT", "rule-1"));
        assertNotEquals(baseline, new PiiAuditRecord("EMAIL", 3, "request", "REDACT", "rule-1"));
        assertNotEquals(baseline, new PiiAuditRecord("EMAIL", 2, "response", "REDACT", "rule-1"));
        assertNotEquals(baseline, new PiiAuditRecord("EMAIL", 2, "request", "BLOCK", "rule-1"));
        assertNotEquals(baseline, new PiiAuditRecord("EMAIL", 2, "request", "REDACT", "rule-2"));
        assertEquals("piiType=EMAIL count=2 direction=request action=REDACT ruleId=rule-1", baseline.toString());
    }

    @Test
    void testLoggingSinkAcceptsAuditRecordWithoutThrowing() {
        PiiAuditRecord record = new PiiAuditRecord("ID_CARD", 1, "response", "AUDIT_ONLY", "rule-9");
        PiiAuditSink sink = new LoggingPiiAuditSink();

        assertDoesNotThrow(() -> sink.record(record));
    }
}

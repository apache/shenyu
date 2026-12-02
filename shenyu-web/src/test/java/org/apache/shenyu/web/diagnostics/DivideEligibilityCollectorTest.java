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

package org.apache.shenyu.web.diagnostics;

import com.google.gson.JsonParser;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.plugin.base.cache.DivideEligibilityEvidence;
import org.junit.jupiter.api.Test;

import java.nio.charset.StandardCharsets;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DivideEligibilityCollectorTest {

    @Test
    void byteCapRetainsOnlyCompleteRowsAndSignalsOmittedMembers() {
        DivideEligibilityEvidence evidence = new DivideEligibilityEvidence("ns");
        Upstream a = Upstream.builder().url("first-private:80").build();
        Upstream b = Upstream.builder().url("second-private:80").build();
        evidence.apply("ns", "private-selector", List.of(a), () -> { });
        DivideEligibilityCollector collector = new DivideEligibilityCollector(evidence);
        DiagnosticSection one = collector.collect(new DiagnosticBudget(1000, 4096));
        assertEquals(SectionStatus.OK, one.getStatus());
        evidence.apply("ns", "private-selector", List.of(a, b), () -> { });
        DiagnosticSection limited = collector.collect(new DiagnosticBudget(1000, one.getSizeBytes()));
        assertEquals(SectionStatus.TRUNCATED, limited.getStatus());
        assertTrue(limited.getSizeBytes() <= one.getSizeBytes());
        assertEquals(1, JsonParser.parseString(new String(limited.getContent(), StandardCharsets.UTF_8)).getAsJsonArray().size());
        assertEquals(0, collector.collect(new DiagnosticBudget(1000, 1)).getSizeBytes());

        DiagnosticBudget cancelled = new DiagnosticBudget(1000, 4096);
        cancelled.cancel();
        assertEquals(SectionStatus.TRUNCATED, collector.collect(cancelled).getStatus());
    }
}

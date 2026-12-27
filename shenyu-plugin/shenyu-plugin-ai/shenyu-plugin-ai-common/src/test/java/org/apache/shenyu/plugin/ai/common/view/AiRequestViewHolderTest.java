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
import org.apache.shenyu.plugin.ai.protocol.AiProtocols;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiRequestViewHolder}.
 */
class AiRequestViewHolderTest {

    private static final String INITIAL_BODY = "{\"model\":\"gpt-4\",\"messages\":[{\"role\":\"user\",\"content\":\"hi\"}]}";

    private static final String MUTATED_BODY = "{\"model\":\"gpt-4o\",\"messages\":[{\"role\":\"user\",\"content\":\"hello\"}]}";

    @Test
    void testEmptyHolderHasNoViewsOrInspections() {
        AiRequestViewHolder holder = new AiRequestViewHolder();

        assertNull(holder.snapshot());
        assertNull(holder.wire());
        assertNull(holder.recordInspection("pii"));
        assertTrue(holder.inspectionReport().isEmpty());
    }

    @Test
    void testFirstPublishStoresWireViewAndIgnoresMutatorName() {
        AiRequestViewHolder holder = new AiRequestViewHolder();

        AiNormalizedRequestView wire = holder.ensurePublished(INITIAL_BODY, null, "ignoredMutator", AiProtocols.OPENAI_CHAT);

        assertEquals(AiNormalizedRequestView.ViewKind.WIRE, wire.viewKind());
        assertNull(wire.mutator());
        assertEquals(1L, wire.generation());
        assertSame(wire, holder.snapshot());
        assertSame(wire, holder.wire());
    }

    @Test
    void testSameFingerprintReusesCurrentViewWithoutAdvancingGeneration() {
        AiRequestViewHolder holder = new AiRequestViewHolder();
        AiNormalizedRequestView first = holder.ensurePublished(INITIAL_BODY, null, null, AiProtocols.OPENAI_CHAT);

        AiNormalizedRequestView repeated = holder.ensurePublished(new String(INITIAL_BODY), null, "aiPrompt", AiProtocols.OPENAI_CHAT);

        assertSame(first, repeated);
        assertEquals(1L, repeated.generation());
        assertSame(first, holder.snapshot());
    }

    @Test
    void testNullBodyPublishesUnsupportedWireViewAndTransitionsOnMutation() {
        AiRequestViewHolder holder = new AiRequestViewHolder();

        AiNormalizedRequestView nullView = holder.ensurePublished(null, null, null, AiProtocols.UNKNOWN);
        assertFalse(nullView.supported());
        assertEquals(1L, nullView.generation());
        assertSame(nullView, holder.ensurePublished(null, null, "aiPrompt", AiProtocols.UNKNOWN));

        AiNormalizedRequestView effective = holder.ensurePublished(INITIAL_BODY, null, "aiPrompt", AiProtocols.OPENAI_CHAT);
        assertNotSame(nullView, effective);
        assertEquals(AiNormalizedRequestView.ViewKind.EFFECTIVE, effective.viewKind());
        assertEquals("aiPrompt", effective.mutator());
        assertEquals(2L, effective.generation());
        assertSame(nullView, holder.wire());
        assertSame(effective, holder.snapshot());
    }

    @Test
    void testInspectionReportTracksCurrentnessAndCapsDistinctConsumers() {
        AiRequestViewHolder holder = new AiRequestViewHolder();
        holder.ensurePublished(INITIAL_BODY, null, null, AiProtocols.OPENAI_CHAT);

        for (int i = 0; i < AiNormalizedRequestView.MAX_INSPECTIONS + 4; i++) {
            assertEquals(1L, holder.recordInspection("consumer-" + i).generation());
        }
        assertEquals(AiNormalizedRequestView.MAX_INSPECTIONS, holder.inspectionReport().size());

        holder.ensurePublished(MUTATED_BODY, null, "aiRequestTransformer", AiProtocols.OPENAI_CHAT);
        assertEquals(2L, holder.recordInspection("consumer-0").generation());
        assertEquals(2L, holder.recordInspection("overflow-consumer").generation());

        List<AiRequestViewOperations.Inspection> report = holder.inspectionReport();
        assertEquals(AiNormalizedRequestView.MAX_INSPECTIONS, report.size());
        assertEquals("consumer-0", report.get(0).consumer());
        assertEquals(2L, report.get(0).generation());
        assertTrue(report.get(0).current());
        assertEquals("consumer-1", report.get(1).consumer());
        assertEquals(1L, report.get(1).generation());
        assertFalse(report.get(1).current());
        assertTrue(report.stream().noneMatch(item -> "overflow-consumer".equals(item.consumer())));
    }
}

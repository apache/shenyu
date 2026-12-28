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

package org.apache.shenyu.common.audit;

import org.apache.shenyu.common.dto.AgentRequestContext;
import org.apache.shenyu.common.metrics.AiAttemptEvent;
import org.apache.shenyu.common.metrics.AiAttemptTiming;
import org.apache.shenyu.common.metrics.AiRequestObservation;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.SignalType;

import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.CopyOnWriteArrayList;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class AgentInvocationAuditTimingTest {

    @Test
    void projectsTheAttemptBoundariesOntoTheAttemptRecord() {
        final List<AgentInvocationAuditEvent> records = new CopyOnWriteArrayList<>();
        final AgentRequestContext base = context("timing");
        final AiRequestObservation observation = new AiRequestObservation(AgentInvocationAuditBridge.ai(null, records::add), base);
        final AiRequestObservation.Attempt attempt = observation.startAttempt(base.withTarget("primary", "chat", null),
                AiAttemptEvent.Kind.PRIMARY, "openai", "chat", false);
        attempt.status(200);
        attempt.firstUpstreamByte();
        attempt.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        final AgentInvocationAuditEvent audit = records.stream()
                .filter(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.ATTEMPT)
                .findFirst().orElseThrow();
        final AiAttemptTiming timing = audit.getTiming().orElseThrow();
        assertTrue(Objects.nonNull(timing.headersMillis()));
        assertTrue(Objects.nonNull(timing.firstByteMillis()));
        assertTrue(timing.firstByteMillis() >= timing.headersMillis());
    }

    @Test
    void projectsTheDownstreamHandoverOntoTheLogicalRecord() {
        final List<AgentInvocationAuditEvent> records = new CopyOnWriteArrayList<>();
        final AgentRequestContext base = context("flush");
        final AiRequestObservation observation = new AiRequestObservation(AgentInvocationAuditBridge.ai(null, records::add), base);
        final AiRequestObservation.Attempt attempt = observation.startAttempt(base.withTarget("primary", "chat", null),
                AiAttemptEvent.Kind.PRIMARY, "openai", "chat", false);
        attempt.status(200);
        observation.downstreamFlushed();
        attempt.finish(SignalType.ON_COMPLETE, null);
        observation.finish(SignalType.ON_COMPLETE, 200);
        final AgentInvocationAuditEvent logical = records.stream()
                .filter(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.LOGICAL)
                .findFirst().orElseThrow();
        assertTrue(logical.getDownstreamFlushMillis().isPresent());
        // The handover belongs to the logical request, so an attempt record never carries it.
        assertTrue(records.stream().filter(event -> event.getAttempt().isPresent())
                .allMatch(event -> event.getDownstreamFlushMillis().isEmpty()));
    }

    @Test
    void anUnobservedBoundaryStaysAbsentInsteadOfBecomingZero() {
        final List<AgentInvocationAuditEvent> records = new CopyOnWriteArrayList<>();
        final AgentRequestContext base = context("absent");
        final AiRequestObservation observation = new AiRequestObservation(AgentInvocationAuditBridge.ai(null, records::add), base);
        final AiRequestObservation.Attempt attempt = observation.startAttempt(base.withTarget("primary", "chat", null),
                AiAttemptEvent.Kind.PRIMARY, "openai", "chat", false);
        attempt.finish(SignalType.ON_ERROR, null);
        observation.finish(SignalType.ON_ERROR, null);
        final AgentInvocationAuditEvent logical = records.stream()
                .filter(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.LOGICAL)
                .findFirst().orElseThrow();
        assertEquals(Optional.empty(), logical.getDownstreamFlushMillis());
        final AgentInvocationAuditEvent audit = records.stream()
                .filter(event -> event.getRecordType() == AgentInvocationAuditEvent.RecordType.ATTEMPT)
                .findFirst().orElseThrow();
        final AiAttemptTiming timing = audit.getTiming().orElseThrow();
        assertEquals(null, timing.headersMillis());
        assertEquals(null, timing.firstByteMillis());
    }

    @Test
    void onlyAttemptRecordsMayCarryAttemptBoundariesAndOnlyLogicalOnesTheHandover() {
        assertThrows(IllegalArgumentException.class, () -> AgentInvocationAuditEvent.logical()
                .requestId("logical").outcome("SUCCESS").timing(AiAttemptTiming.UNOBSERVED).build());
        assertThrows(IllegalArgumentException.class, () -> AgentInvocationAuditEvent.attempt(1)
                .requestId("attempt").outcome("SUCCESS").downstreamFlushMillis(1L).build());
        assertThrows(IllegalArgumentException.class, () -> AgentInvocationAuditEvent.governance()
                .requestId("governance").outcome("ALLOW").downstreamFlushMillis(1L).build());
        assertThrows(IllegalArgumentException.class, () -> AgentInvocationAuditEvent.logical()
                .requestId("negative").outcome("SUCCESS").downstreamFlushMillis(-1L).build());
    }

    private AgentRequestContext context(final String id) {
        return new AgentRequestContext(id, "llm", "selector", "rule").withIdentity("tenant-" + id, "subject-" + id)
                .withApiKeyId("key-id-" + id).withConfigurationVersion(7);
    }
}

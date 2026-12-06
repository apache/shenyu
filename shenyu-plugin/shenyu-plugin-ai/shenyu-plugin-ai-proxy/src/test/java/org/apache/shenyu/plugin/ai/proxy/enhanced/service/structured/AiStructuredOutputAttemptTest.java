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
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiProxyException;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiStructuredOutputPolicy;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution.AiExecutionState;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.failure.AiStatusFailure;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration.AiAttemptPlan;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;

import java.util.Map;
import java.util.Optional;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiStructuredOutputAttempt}, {@link AiStructuredOutputSession},
 * {@link AiStructuredOutputDecision} and {@link AiExecutionState}.
 */
class AiStructuredOutputAttemptTest {

    @Test
    void testSessionTracksRepairBudget() {
        AiStructuredOutputPolicy disabled = AiStructuredOutputPolicy.of(null);
        AiStructuredOutputSession session = new AiStructuredOutputSession(disabled);

        assertSame(disabled, session.policy());
        assertEquals(0, session.repairsRemaining());
        assertEquals(-1, session.consumeRepair());
        assertEquals(-2, session.consumeRepair());
        assertThrows(NullPointerException.class, () -> new AiStructuredOutputSession(null));
    }

    @Test
    void testAttemptValidatesRequiredFacts() {
        AiStructuredOutputSession session = new AiStructuredOutputSession(AiStructuredOutputPolicy.of(null));
        AiStructuredOutputAttempt attempt = new AiStructuredOutputAttempt(session, "{}", AiStructuredOutputAttempt.Phase.REPAIR);

        assertSame(session, attempt.session());
        assertEquals("{}", attempt.originalRequestBody());
        assertEquals(AiStructuredOutputAttempt.Phase.REPAIR, attempt.phase());
        assertThrows(NullPointerException.class,
                () -> new AiStructuredOutputAttempt(null, "{}", AiStructuredOutputAttempt.Phase.INITIAL));
        assertThrows(NullPointerException.class,
                () -> new AiStructuredOutputAttempt(session, null, AiStructuredOutputAttempt.Phase.INITIAL));
        assertThrows(NullPointerException.class, () -> new AiStructuredOutputAttempt(session, "{}", null));
    }

    @Test
    void testDecisionsValidateRequiredComponents() {
        AiUpstreamResponse response = new AiUpstreamResponse(200, Map.of(), Flux.empty());
        AiStructuredOutputDecision.Accepted accepted =
                new AiStructuredOutputDecision.Accepted(response, AiContentCompliance.VALID);
        assertSame(response, accepted.response());
        assertEquals(AiContentCompliance.VALID, accepted.compliance());

        AiProxyException failure = new AiProxyException(AiProxyException.Kind.CONTENT, "rejected", null);
        AiStructuredOutputDecision.Rejected rejected =
                new AiStructuredOutputDecision.Rejected(failure, AiContentCompliance.SCHEMA_MISMATCH);
        assertSame(failure, rejected.failure());
        assertEquals(AiContentCompliance.SCHEMA_MISMATCH, rejected.compliance());

        AiStructuredOutputDecision.RepairRequired repair =
                new AiStructuredOutputDecision.RepairRequired("{\"repair\":true}", AiContentCompliance.INVALID_JSON);
        assertEquals("{\"repair\":true}", repair.requestBody());
        assertEquals(AiContentCompliance.INVALID_JSON, repair.compliance());

        assertThrows(NullPointerException.class, () -> new AiStructuredOutputDecision.Accepted(null, AiContentCompliance.VALID));
        assertThrows(NullPointerException.class, () -> new AiStructuredOutputDecision.Accepted(response, null));
        assertThrows(NullPointerException.class,
                () -> new AiStructuredOutputDecision.RepairRequired(null, AiContentCompliance.INVALID_JSON));
        assertThrows(NullPointerException.class,
                () -> new AiStructuredOutputDecision.RepairRequired("{}", null));
        assertThrows(NullPointerException.class,
                () -> new AiStructuredOutputDecision.Rejected(null, AiContentCompliance.SCHEMA_MISMATCH));
        assertThrows(NullPointerException.class, () -> new AiStructuredOutputDecision.Rejected(failure, null));
    }

    @Test
    void testPolicyRepairGateOnlyAllowsConfiguredRepairableOutcomes() {
        AiStructuredOutputConfig config = new AiStructuredOutputConfig();
        config.setSchema("{\"type\":\"object\"}");
        config.setRepairEnabled(true);
        config.setRepairPrompt("repair");
        AiStructuredOutputPolicy policy = AiStructuredOutputPolicy.of(config);

        assertTrue(policy.isActive());
        assertTrue(policy.canRepair(AiContentCompliance.INVALID_JSON));
        assertTrue(policy.canRepair(AiContentCompliance.SCHEMA_MISMATCH));
        assertFalse(policy.canRepair(AiContentCompliance.TRUNCATED));
        assertFalse(policy.canRepair(AiContentCompliance.TOOL_CALLS_PRESENT));
        assertFalse(AiStructuredOutputPolicy.of(null).canRepair(AiContentCompliance.INVALID_JSON));
        assertNull(AiStructuredOutputPolicy.of(null).validator());
    }

    @Test
    void testExecutionStateRecordsValidateAndOwnMutableBoundaries() {
        AiExecutionState.RequestPayload payload = new AiExecutionState.RequestPayload("{}");
        assertEquals("{}", payload.body());
        assertThrows(NullPointerException.class, () -> new AiExecutionState.RequestPayload(null));

        AiExecutionState.ActiveUpstream upstream =
                new AiExecutionState.ActiveUpstream(new org.apache.shenyu.plugin.ai.common.config.AiCommonConfig());
        assertSame(upstream.current(), upstream.current());
        assertThrows(NullPointerException.class, () -> new AiExecutionState.ActiveUpstream(null));
        assertThrows(NullPointerException.class, () -> upstream.select(null));

        AiExecutionState.RequestDeadline deadline = new AiExecutionState.RequestDeadline(System.nanoTime() - 1L);
        assertTrue(deadline.expired());
        assertTrue(deadline.remaining().isNegative());
        assertEquals(1L, deadline.remainingTimeout().toNanos());
        assertEquals("AI proxy request deadline exceeded", deadline.timeoutException().getMessage());
        assertThrows(NullPointerException.class, () -> new AiExecutionState.AttemptLifecycle(deadline, null));

        org.apache.shenyu.common.metrics.AiRequestObservation observation =
                new org.apache.shenyu.common.metrics.AiRequestObservation(null,
                        new org.apache.shenyu.common.dto.AgentRequestContext("req-1", "llm", "sel", "rule"));
        AiExecutionState.AttemptLifecycle lifecycle = new AiExecutionState.AttemptLifecycle(deadline, observation);
        assertEquals(0, lifecycle.nextAttemptIndex());
        assertEquals(1, lifecycle.nextAttemptIndex());
        assertTrue(lifecycle.invocationId().length() > 0);
        assertSame(deadline, lifecycle.requestDeadline());
        assertSame(observation, lifecycle.observation());

        AiExecutionState.ResponseBoundary boundary = new AiExecutionState.ResponseBoundary(response -> null);
        assertFalse(boundary.emitted().get());
        assertSame(boundary.consumer(), boundary.consumer());

        AiAttemptPlan plan = new AiAttemptPlan(null, null, Optional.empty(),
                new AiAttemptPlan.RetryBudget(1, 1), org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptEvent.Phase.PRIMARY);
        assertNull(plan.execution());
        assertNull(new AiStatusFailure(new AiUpstreamResponse(500, Map.of(), Flux.empty()), false).response().getBody().blockFirst());
    }
}

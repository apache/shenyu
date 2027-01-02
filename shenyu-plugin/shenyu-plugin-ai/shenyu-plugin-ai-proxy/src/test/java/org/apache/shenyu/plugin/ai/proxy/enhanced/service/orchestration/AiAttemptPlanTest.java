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

package org.apache.shenyu.plugin.ai.proxy.enhanced.service.orchestration;

import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.model.AiUpstreamResponse;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution.AiExecutionState;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.failure.AiStatusFailure;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiPreparedExchange;
import org.junit.jupiter.api.Test;
import reactor.core.publisher.Flux;

import java.util.List;
import java.util.Map;
import java.util.Optional;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link AiAttemptPlan}, {@link AiAttemptOutcome} and {@link AiStatusFailure}.
 */
class AiAttemptPlanTest {

    @Test
    void testRetryBudgetTracksRetryIndexAndConsumption() {
        AiAttemptPlan.RetryBudget budget = new AiAttemptPlan.RetryBudget(3, 3);

        assertEquals(0, budget.retryIndex());
        assertEquals(1, budget.consume().retryIndex());
        assertEquals(3, budget.consume().configured());
        assertEquals(2, budget.consume().remaining());
        assertEquals(2, budget.consume().consume().retryIndex());
    }

    @Test
    void testNextRetryKeepsExchangeAndConsumesOneAllowance() {
        AiExecutionState execution = null;
        AiPreparedExchange prepared = null;
        AiAttemptPlan.RetryBudget budget = new AiAttemptPlan.RetryBudget(2, 2);
        AiAttemptPlan plan = new AiAttemptPlan(execution, prepared, Optional.empty(), budget,
                AiProxyAttemptEvent.Phase.PRIMARY);

        AiAttemptPlan next = plan.nextRetry();

        assertSame(execution, next.execution());
        assertSame(prepared, next.prepared());
        assertEquals(AiProxyAttemptEvent.Phase.PRIMARY, next.phase());
        assertEquals(new AiAttemptPlan.RetryBudget(2, 1), next.retryBudget());
        assertEquals(2, plan.retryBudget().remaining());
    }

    @Test
    void testFallbackAndRepairPlansDropFallbackAndDisableRetries() {
        AiExecutionState execution = null;
        AiPreparedExchange prepared = null;
        AiPreparedExchange fallbackExchange = null;
        AiCommonConfig fallbackConfig = new AiCommonConfig();
        AiAttemptPlan plan = new AiAttemptPlan(execution, prepared,
                Optional.of(new AiAttemptPlan.FallbackPlan(fallbackConfig, true)),
                new AiAttemptPlan.RetryBudget(2, 2), AiProxyAttemptEvent.Phase.PRIMARY);

        AiAttemptPlan fallback = plan.forFallback(fallbackExchange);
        assertSame(fallbackExchange, fallback.prepared());
        assertTrue(fallback.fallback().isEmpty());
        assertEquals(new AiAttemptPlan.RetryBudget(0, 0), fallback.retryBudget());
        assertEquals(AiProxyAttemptEvent.Phase.FALLBACK, fallback.phase());

        AiAttemptPlan repair = plan.forRepair(fallbackExchange);
        assertSame(fallbackExchange, repair.prepared());
        assertEquals(AiProxyAttemptEvent.Phase.REPAIR, repair.phase());
        assertEquals(new AiAttemptPlan.RetryBudget(0, 0), repair.retryBudget());

        assertSame(fallbackConfig, plan.fallback().orElseThrow().config());
        assertTrue(plan.fallback().orElseThrow().providerDeclaredReplaySafe());
    }

    @Test
    void testCompletedOutcomeHasNoTransitionAndTransitionRejectsForwardResponses() {
        assertEquals(new AiAttemptOutcome.Completed(), new AiAttemptOutcome.Completed());
        assertEquals(new AiAttemptOutcome.Completed().hashCode(), new AiAttemptOutcome.Completed().hashCode());

        RuntimeException failure = new RuntimeException("failure");
        Map<String, List<String>> headers = Map.of("Retry-After", List.of("1"));
        AiAttemptOutcome.Transition transition =
                new AiAttemptOutcome.Transition(AiAttemptOutcome.Decision.RETRY, failure, headers);

        assertEquals(AiAttemptOutcome.Decision.RETRY, transition.decision());
        assertSame(failure, transition.failure());
        assertSame(headers, transition.responseHeaders());

        assertThrows(NullPointerException.class,
                () -> new AiAttemptOutcome.Transition(null, failure, headers));
        assertThrows(NullPointerException.class,
                () -> new AiAttemptOutcome.Transition(AiAttemptOutcome.Decision.RETRY, null, headers));
        assertThrows(NullPointerException.class,
                () -> new AiAttemptOutcome.Transition(AiAttemptOutcome.Decision.RETRY, failure, null));
        assertThrows(IllegalArgumentException.class,
                () -> new AiAttemptOutcome.Transition(AiAttemptOutcome.Decision.FORWARD_RESPONSE, failure, headers));

        AiAttemptOutcome.Repair repair = new AiAttemptOutcome.Repair("{\"messages\":[]}");
        assertEquals("{\"messages\":[]}", repair.requestBody());
        assertEquals(new AiAttemptOutcome.Repair("{\"messages\":[]}"), repair);
        assertThrows(NullPointerException.class, () -> new AiAttemptOutcome.Repair(null));
    }

    @Test
    void testStatusFailureRequiresErrorResponse() {
        AiUpstreamResponse error = new AiUpstreamResponse(429, Map.of(), Flux.empty());
        AiStatusFailure failure = new AiStatusFailure(error, true);

        assertSame(error, failure.response());
        assertTrue(failure.credentialFailure());

        assertThrows(NullPointerException.class, () -> new AiStatusFailure(null, false));
        assertThrows(IllegalArgumentException.class,
                () -> new AiStatusFailure(new AiUpstreamResponse(399, Map.of(), Flux.empty()), false));
    }
}

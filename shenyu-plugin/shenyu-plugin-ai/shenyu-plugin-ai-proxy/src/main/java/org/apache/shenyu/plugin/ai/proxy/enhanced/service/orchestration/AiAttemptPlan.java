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

import org.apache.shenyu.common.metrics.AiFallbackFacts;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.event.AiProxyAttemptEvent;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.execution.AiExecutionState;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.planning.AiPreparedExchange;

import java.util.Objects;
import java.util.Optional;

/**
 * Stable orchestration facts shared while one primary, fallback or repair attempt sequence is evaluated.
 *
 * @param execution logical request execution state
 * @param prepared provider-ready exchange for this sequence
 * @param fallback optional fallback configuration and its replay capability
 * @param retryBudget configured and remaining retry allowance
 * @param phase primary, fallback or repair execution phase
 * @param fallbackFacts facts of the fallback transition this attempt starts, null when it starts none
 */
public record AiAttemptPlan(
        AiExecutionState execution,
        AiPreparedExchange prepared,
        Optional<FallbackPlan> fallback,
        RetryBudget retryBudget,
        AiProxyAttemptEvent.Phase phase,
        AiFallbackFacts fallbackFacts) {

    /**
     * Build a plan that starts no fallback transition.
     *
     * <p>The fallback facts stay absent, so a caller that does not know the transition yet
     * keeps working against the plan.</p>
     *
     * @param execution logical request execution state
     * @param prepared provider-ready exchange for this sequence
     * @param fallback optional fallback configuration and its replay capability
     * @param retryBudget configured and remaining retry allowance
     * @param phase primary, fallback or repair execution phase
     */
    public AiAttemptPlan(final AiExecutionState execution, final AiPreparedExchange prepared,
                         final Optional<FallbackPlan> fallback, final RetryBudget retryBudget,
                         final AiProxyAttemptEvent.Phase phase) {
        this(execution, prepared, fallback, retryBudget, phase, null);
    }

    /**
     * Check the live cooldown and grant before replaying this captured target.
     * @return admitted retry allowance
     */
    public int availableRetries() {
        return Objects.isNull(execution.lifecycle().routedCall()) || execution.lifecycle().routedCall().eligible() ? retryBudget.remaining() : 0;
    }

    /**
     * Select an alternate from this invocation's tenant, policy and capability set.
     * @return the currently available fallback with its actual replay capability
     */
    public Optional<FallbackPlan> availableFallback() {
        if (Objects.isNull(execution.lifecycle().routedCall())) {
            return fallback;
        }
        return phase == AiProxyAttemptEvent.Phase.PRIMARY
                ? execution.lifecycle().routedCall().fallback(prepared.operation()) : Optional.empty();
    }

    public AiAttemptPlan nextRetry() {
        return new AiAttemptPlan(execution, prepared, fallback, retryBudget.consume(), phase, fallbackFacts);
    }

    /**
     * Move to the fallback attempt and carry the facts of the transition it starts.
     *
     * @param fallbackExchange provider-ready exchange for the fallback target
     * @param facts facts of the fallback transition
     * @return plan for the fallback attempt
     */
    public AiAttemptPlan forFallback(final AiPreparedExchange fallbackExchange, final AiFallbackFacts facts) {
        return new AiAttemptPlan(execution, fallbackExchange, Optional.empty(),
                new RetryBudget(0, 0), AiProxyAttemptEvent.Phase.FALLBACK, facts);
    }

    /**
     * Move to the fallback attempt of a caller that does not observe the transition yet.
     *
     * @param fallbackExchange provider-ready exchange for the fallback target
     * @return plan for the fallback attempt
     */
    public AiAttemptPlan forFallback(final AiPreparedExchange fallbackExchange) {
        return forFallback(fallbackExchange, null);
    }

    public AiAttemptPlan forRepair(final AiPreparedExchange repairExchange) {
        return new AiAttemptPlan(execution, repairExchange, Optional.empty(),
                new RetryBudget(0, 0), AiProxyAttemptEvent.Phase.REPAIR, null);
    }

    /**
     * Fallback configuration coupled with the provider capability used by replay policy.
     *
     * @param config fallback configuration
     * @param providerDeclaredReplaySafe whether the fallback provider declares replay safety
     */
    public record FallbackPlan(AiCommonConfig config, boolean providerDeclaredReplaySafe) {
    }

    /**
     * Retry allowance for the current execution phase.
     *
     * @param configured originally configured retry count
     * @param remaining retries remaining before the current attempt
     */
    public record RetryBudget(int configured, int remaining) {

        public int retryIndex() {
            return configured - remaining;
        }

        public RetryBudget consume() {
            return new RetryBudget(configured, remaining - 1);
        }
    }
}

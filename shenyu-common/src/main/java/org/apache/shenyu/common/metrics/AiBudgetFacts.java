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

package org.apache.shenyu.common.metrics;

import java.util.Objects;

/**
 * The shared request budget observed on an attempt or a logical request.
 *
 * <p>The budget belongs to the logical request, not to an attempt: the initial budget is
 * published once and is never reset when an attempt starts. The remaining budget is the
 * budget that was left at the most recent admission decision, not the budget that was left
 * when the record was produced. An attempt reports what was left at the decision that
 * admitted it, and a logical record reports what was left at the most recent decision of
 * the request. Two records of the same request therefore carry different remaining budgets,
 * and neither is wrong.</p>
 *
 * <p>A budget that was not observed stays absent rather than being reported as zero, because
 * a zero remaining budget is a real fact that means the deadline had passed.</p>
 *
 * @param timeoutBudgetMillis the initial effective request budget in milliseconds, shared by
 *                           every attempt of the request and never reset for an attempt
 * @param remainingBudgetMillis the remaining budget in milliseconds observed at the most
 *                              recent admission decision, null when it was not observed
 */
public record AiBudgetFacts(Long timeoutBudgetMillis, Long remainingBudgetMillis) {

    /**
     * Create the budget facts.
     *
     * @param timeoutBudgetMillis the initial effective request budget in milliseconds
     * @param remainingBudgetMillis the remaining budget in milliseconds observed at the most
     *                              recent admission decision
     */
    public AiBudgetFacts {
        if (Objects.nonNull(timeoutBudgetMillis) && timeoutBudgetMillis < 0L) {
            throw new IllegalArgumentException("timeoutBudgetMillis must not be negative");
        }
        if (Objects.nonNull(remainingBudgetMillis) && remainingBudgetMillis < 0L) {
            throw new IllegalArgumentException("remainingBudgetMillis must not be negative");
        }
    }
}

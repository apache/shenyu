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

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Tests for the shared budget facts contract.
 */
class AiBudgetFactsTest {

    @Test
    void anAbsentBudgetComponentStaysAbsent() {
        final AiBudgetFacts facts = new AiBudgetFacts(null, null);
        assertNull(facts.timeoutBudgetMillis());
        assertNull(facts.remainingBudgetMillis());
    }

    @Test
    void aZeroRemainingBudgetIsARealFact() {
        // Zero means the deadline had passed, which is different from not having observed
        // a budget at all, so it must survive the guard.
        final AiBudgetFacts facts = new AiBudgetFacts(5_000L, 0L);
        assertEquals(Long.valueOf(0L), facts.remainingBudgetMillis());
    }

    @Test
    void aNegativeInitialBudgetIsRejected() {
        assertThrows(IllegalArgumentException.class, () -> new AiBudgetFacts(-1L, null));
    }

    @Test
    void aNegativeRemainingBudgetIsRejected() {
        assertThrows(IllegalArgumentException.class, () -> new AiBudgetFacts(null, -1L));
    }
}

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

package org.apache.shenyu.plugin.agent.gateway;

import org.junit.jupiter.api.Test;

import java.time.Duration;
import java.time.Instant;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class AgentGatewayDeadlinesTest {

    @Test
    void clampsInstantMaxAndFarFutureDeadlinesToMaxTimerDuration() {
        Duration maxRemaining = AgentGatewayDeadlines.remainingTimerDuration(Instant.MAX);
        assertEquals(AgentGatewayDeadlines.MAX_TIMER_DURATION, maxRemaining);
        assertEquals(Long.MAX_VALUE, maxRemaining.toNanos());
        assertEquals(Long.MAX_VALUE / 1_000_000L, maxRemaining.toMillis());

        Duration threeHundredYears = AgentGatewayDeadlines.remainingTimerDuration(
                Instant.now().plus(Duration.ofDays(365L * 300)));
        assertEquals(AgentGatewayDeadlines.MAX_TIMER_DURATION, threeHundredYears);
        assertEquals(Long.MAX_VALUE, threeHundredYears.toNanos());
        assertEquals(Long.MAX_VALUE / 1_000_000L, threeHundredYears.toMillis());
    }

    @Test
    void preservesThresholdFiniteAndExpiredDurations() {
        assertEquals(AgentGatewayDeadlines.MAX_TIMER_DURATION,
                AgentGatewayDeadlines.clampTimerDuration(AgentGatewayDeadlines.MAX_TIMER_DURATION));
        assertEquals(AgentGatewayDeadlines.MAX_TIMER_DURATION,
                AgentGatewayDeadlines.clampTimerDuration(AgentGatewayDeadlines.MAX_TIMER_DURATION.plusNanos(1)));

        Duration finite = AgentGatewayDeadlines.remainingTimerDuration(Instant.now().plusSeconds(5));
        assertTrue(!finite.isNegative() && !finite.isZero() && finite.compareTo(Duration.ofSeconds(5)) <= 0);

        assertTrue(AgentGatewayDeadlines.remainingTimerDuration(Instant.now().minusSeconds(1)).isNegative());
        assertTrue(AgentGatewayDeadlines.remainingTimerDuration(Instant.MIN).isNegative());
        assertEquals(Duration.ZERO, AgentGatewayDeadlines.clampTimerDuration(Duration.ZERO));
    }

    @Test
    void rejectsNullInputs() {
        assertThrows(NullPointerException.class, () -> AgentGatewayDeadlines.remainingTimerDuration(null));
        assertThrows(NullPointerException.class, () -> AgentGatewayDeadlines.clampTimerDuration(null));
    }
}

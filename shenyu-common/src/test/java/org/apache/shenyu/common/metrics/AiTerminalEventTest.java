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

import org.apache.shenyu.common.dto.AgentRequestContext;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Tests for the terminal event retry count contract.
 */
class AiTerminalEventTest {

    private static final AgentRequestContext CONTEXT = new AgentRequestContext("request", "llm", null, null);

    @Test
    void anAbsentRetryCountStaysAbsent() {
        final AiTerminalEvent event = terminal(null);
        assertNull(event.retryCount());
    }

    @Test
    void theNineArgumentConstructorHasASingleCandidate() {
        // A caller that passes an untyped null as the last argument must not have to choose
        // between two overloads. The compile of this line is the assertion: a second
        // nine-argument overload makes it ambiguous and fails the build.
        final AiTerminalEvent event = new AiTerminalEvent(CONTEXT, AiCallOutcome.SUCCESS, 200, 1L, 1,
                AiUsage.UNKNOWN, AiUsageSummary.EMPTY, AiStreamCompletion.NOT_INSPECTED, null);
        assertNull(event.retryCount());
        assertNull(event.downstreamFlushMillis());
    }

    @Test
    void anObservedZeroIsReported() {
        assertEquals(Integer.valueOf(0), terminal(0).retryCount());
    }

    @Test
    void aNegativeRetryCountIsRejected() {
        // The audit record rejects a negative count, so the shared event must reject it
        // as well: one invariant holds for every carrier of the count.
        assertThrows(IllegalArgumentException.class, () -> terminal(-1));
    }

    @Test
    void theLegacyConstructorsLeaveTheCountAbsent() {
        // Callers that predate the count keep working and observe no count.
        assertNull(new AiTerminalEvent(CONTEXT, AiCallOutcome.SUCCESS, 200, 1L, 1, AiUsage.UNKNOWN).retryCount());
        assertNull(new AiTerminalEvent(CONTEXT, AiCallOutcome.SUCCESS, 200, 1L, 1, AiUsage.UNKNOWN,
                AiStreamCompletion.NOT_INSPECTED).retryCount());
    }

    private static AiTerminalEvent terminal(final Integer retryCount) {
        return new AiTerminalEvent(CONTEXT, AiCallOutcome.SUCCESS, 200, 1L, 1, AiUsage.UNKNOWN,
                AiUsageSummary.EMPTY, AiStreamCompletion.NOT_INSPECTED, retryCount);
    }
}

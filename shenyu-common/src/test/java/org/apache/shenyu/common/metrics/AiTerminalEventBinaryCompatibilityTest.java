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

import java.lang.reflect.Constructor;
import java.lang.reflect.RecordComponent;
import java.util.Arrays;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Proves that a client compiled against the previous terminal record still links.
 *
 * <p>The record grew the budget component, so the canonical constructor changed its arity. A
 * client that was compiled against the previous signature keeps a reference to the exact
 * constructor descriptor, and it fails to link when that descriptor disappears. The test
 * therefore names the descriptors the previous release exposed and resolves them by reflection,
 * which is what the class loader does when it links such a client.</p>
 */
class AiTerminalEventBinaryCompatibilityTest {

    private static final Class<AgentRequestContext> CONTEXT = AgentRequestContext.class;

    private static final Class<AiCallOutcome> OUTCOME = AiCallOutcome.class;

    private static final Class<AiUsage> USAGE = AiUsage.class;

    private static final Class<AiUsageSummary> USAGE_SUMMARY = AiUsageSummary.class;

    private static final Class<AiStreamCompletion> COMPLETION = AiStreamCompletion.class;

    /**
     * The canonical constructor of the previous release, which reported the retry count.
     */
    @Test
    void theCanonicalConstructorOfThePreviousReleaseStillExists() throws Exception {
        final Constructor<AiTerminalEvent> constructor = AiTerminalEvent.class.getConstructor(
                CONTEXT, OUTCOME, Integer.class, long.class, int.class, USAGE, USAGE_SUMMARY, COMPLETION, Integer.class);

        assertNotNull(constructor);
    }

    /**
     * The canonical constructor that reported the downstream flush duration stays alive, because
     * a client that used it keeps a reference to that exact descriptor.
     */
    @Test
    void theCanonicalConstructorThatReportedTheFlushDurationStillExists() throws Exception {
        final Constructor<AiTerminalEvent> constructor = AiTerminalEvent.class.getConstructor(
                CONTEXT, OUTCOME, Integer.class, long.class, int.class, USAGE, USAGE_SUMMARY, COMPLETION, Integer.class, Long.class);

        assertNotNull(constructor);
    }

    /**
     * That constructor reports no budget, because the previous release could not report one.
     */
    @Test
    void thePreviousCanonicalConstructorReportsNoBudget() throws Exception {
        final Constructor<AiTerminalEvent> constructor = AiTerminalEvent.class.getConstructor(
                CONTEXT, OUTCOME, Integer.class, long.class, int.class, USAGE, USAGE_SUMMARY, COMPLETION, Integer.class, Long.class);

        final AiTerminalEvent event = constructor.newInstance(
                new AgentRequestContext("request", "llm", "selector", "rule"),
                AiCallOutcome.SUCCESS, 200, 12L, 1,
                AiUsage.UNKNOWN, AiUsageSummary.EMPTY, AiStreamCompletion.NOT_INSPECTED, 0, 34L);

        assertNull(event.budgetFacts());
    }

    /**
     * The record keeps its previous components, so a client that reads them by name still
     * finds them.
     */
    @Test
    void thePreviousComponentsKeepTheirNames() {
        final RecordComponent[] components = AiTerminalEvent.class.getRecordComponents();
        final String[] names = new String[components.length];
        for (int index = 0; index < components.length; index++) {
            names[index] = components[index].getName();
        }

        assertTrue(Arrays.asList(names).containsAll(Arrays.asList(
                "context", "outcome", "httpStatus", "elapsedMillis", "attemptCount", "usage",
                "usageTotals", "completion", "retryCount", "downstreamFlushMillis", "budgetFacts")),
                "the components must keep their names: " + Arrays.toString(names));
        assertEquals(11, components.length);
    }
}

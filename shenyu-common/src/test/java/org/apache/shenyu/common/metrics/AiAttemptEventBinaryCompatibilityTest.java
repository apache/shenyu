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
 * Proves that a client compiled against the previous attempt record still links.
 *
 * <p>The record grew a component, so the canonical constructor changed its arity. A client
 * that was compiled against the previous signature keeps a reference to the exact constructor
 * descriptor, and it fails to link when that descriptor disappears. The test therefore names
 * the descriptors the previous release exposed and resolves them by reflection, which is what
 * the class loader does when it links such a client.</p>
 */
public final class AiAttemptEventBinaryCompatibilityTest {

    private static final Class<AgentRequestContext> CONTEXT = AgentRequestContext.class;

    private static final Class<AiCallOutcome> OUTCOME = AiCallOutcome.class;

    private static final Class<AiUsage> USAGE = AiUsage.class;

    private static final Class<AiStreamCompletion> COMPLETION = AiStreamCompletion.class;

    private static final Class<AiAttemptRoute> ROUTE = AiAttemptRoute.class;

    private static final Class<AiAttemptEvent.Kind> KIND = AiAttemptEvent.Kind.class;

    /**
     * The provider and protocol constructor of the previous release.
     */
    @Test
    void theProviderAndProtocolConstructorOfThePreviousReleaseStillExists() throws Exception {
        final Constructor<AiAttemptEvent> constructor = AiAttemptEvent.class.getConstructor(
                CONTEXT, int.class, KIND, String.class, String.class, boolean.class,
                OUTCOME, Integer.class, long.class, USAGE, COMPLETION);

        assertNotNull(constructor);
    }

    /**
     * The provider and protocol constructor of the previous release, without completion evidence.
     */
    @Test
    void theProviderAndProtocolConstructorWithoutCompletionStillExists() throws Exception {
        final Constructor<AiAttemptEvent> constructor = AiAttemptEvent.class.getConstructor(
                CONTEXT, int.class, KIND, String.class, String.class, boolean.class,
                OUTCOME, Integer.class, long.class, USAGE);

        assertNotNull(constructor);
    }

    /**
     * The route constructor of the previous release.
     */
    @Test
    void theRouteConstructorWithoutCompletionStillExists() throws Exception {
        final Constructor<AiAttemptEvent> constructor = AiAttemptEvent.class.getConstructor(
                CONTEXT, int.class, KIND, ROUTE, boolean.class,
                OUTCOME, Integer.class, long.class, USAGE);

        assertNotNull(constructor);
    }

    /**
     * The canonical constructor of the previous release, which is the one a client that used
     * the route and the completion evidence resolved to.
     */
    @Test
    void theCanonicalConstructorOfThePreviousReleaseStillExists() throws Exception {
        final Constructor<AiAttemptEvent> constructor = AiAttemptEvent.class.getConstructor(
                CONTEXT, int.class, KIND, ROUTE, boolean.class,
                OUTCOME, Integer.class, long.class, USAGE, COMPLETION);

        assertNotNull(constructor);
    }

    /**
     * The canonical constructor that reported the fallback transition facts stays alive,
     * because a client that used it keeps a reference to that exact descriptor.
     */
    @Test
    void theCanonicalConstructorThatReportedTheFallbackFactsStillExists() throws Exception {
        final Constructor<AiAttemptEvent> constructor = AiAttemptEvent.class.getConstructor(
                CONTEXT, int.class, KIND, ROUTE, boolean.class,
                OUTCOME, Integer.class, long.class, USAGE, COMPLETION,
                AiAttemptTiming.class, AiFallbackFacts.class);

        assertNotNull(constructor);
    }

    /**
     * The previous canonical constructor reports no fallback facts, because the previous
     * release could not report them.
     */
    @Test
    void thePreviousCanonicalConstructorReportsNoFallbackFacts() throws Exception {
        final Constructor<AiAttemptEvent> constructor = AiAttemptEvent.class.getConstructor(
                CONTEXT, int.class, KIND, ROUTE, boolean.class,
                OUTCOME, Integer.class, long.class, USAGE, COMPLETION);

        final AiAttemptEvent event = constructor.newInstance(
                new AgentRequestContext("request", "llm", "selector", "rule"),
                1, AiAttemptEvent.Kind.PRIMARY, new AiAttemptRoute("openai", "openai", "openai", "gpt", "gpt"),
                true, AiCallOutcome.SUCCESS, 200, 12L,
                new AiUsage(1L, 2L, 3L, AiUsage.Status.REPORTED), AiStreamCompletion.NOT_INSPECTED);

        assertNull(event.fallbackFacts());
    }

    /**
     * The record keeps its previous components, so a client that reads them by name still
     * finds them.
     */
    @Test
    void thePreviousComponentsKeepTheirNames() {
        final RecordComponent[] components = AiAttemptEvent.class.getRecordComponents();
        final String[] names = new String[components.length];
        for (int index = 0; index < components.length; index++) {
            names[index] = components[index].getName();
        }

        assertTrue(Arrays.asList(names).containsAll(Arrays.asList(
                "context", "attemptNumber", "kind", "route", "streaming",
                "outcome", "httpStatus", "elapsedMillis", "usage", "completion",
                "timing", "fallbackFacts", "budgetFacts")),
                "the components must keep their names: " + Arrays.toString(names));
        assertEquals(13, components.length);
    }
}

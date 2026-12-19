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
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests for the bounded fallback facts.
 */
class AiFallbackFactsTest {

    @Test
    void classifiesATransportFailureAsATransitionOfTheTransport() {
        assertEquals(AiFallbackFacts.Reason.UPSTREAM_TRANSPORT,
                AiFallbackFacts.Reason.classify(true, false));
    }

    @Test
    void classifiesARejectedCredentialAsACredentialTransition() {
        assertEquals(AiFallbackFacts.Reason.CREDENTIAL_FAILURE,
                AiFallbackFacts.Reason.classify(false, true));
    }

    @Test
    void classifiesAnUpstreamStatusAsAStatusTransition() {
        assertEquals(AiFallbackFacts.Reason.UPSTREAM_STATUS,
                AiFallbackFacts.Reason.classify(false, false));
    }

    @Test
    void aTransportFailureWinsOverACredentialFailure() {
        assertEquals(AiFallbackFacts.Reason.UPSTREAM_TRANSPORT,
                AiFallbackFacts.Reason.classify(true, true));
    }

    @Test
    void keepsBothTargetsAndTheBoundedReason() {
        final AiFallbackFacts facts = new AiFallbackFacts("openai", "gpt-a", "anthropic", "claude-b",
                AiFallbackFacts.Reason.UPSTREAM_STATUS);
        assertEquals("openai", facts.fromProvider());
        assertEquals("gpt-a", facts.fromModel());
        assertEquals("anthropic", facts.toProvider());
        assertEquals("claude-b", facts.toModel());
        assertEquals(AiFallbackFacts.Reason.UPSTREAM_STATUS, facts.reason());
        assertFalse(facts.sameProvider());
    }

    @Test
    void reportsTheSameProviderWhenTheFallbackKeepsIt() {
        final AiFallbackFacts facts = new AiFallbackFacts("openai", "gpt-a", "openai", "gpt-b",
                AiFallbackFacts.Reason.UPSTREAM_TRANSPORT);
        assertTrue(facts.sameProvider());
        assertEquals(AiFallbackFacts.Reason.UPSTREAM_TRANSPORT, facts.reason());
    }

    @Test
    void keepsAnUnknownModelAbsentRatherThanFabricatingOne() {
        final AiFallbackFacts facts = new AiFallbackFacts("openai", null, "openai", null,
                AiFallbackFacts.Reason.CREDENTIAL_FAILURE);
        assertNull(facts.fromModel());
        assertNull(facts.toModel());
        assertEquals(AiFallbackFacts.Reason.CREDENTIAL_FAILURE, facts.reason());
    }

    @Test
    void rejectsUnboundedOrUnusableText() {
        assertThrows(IllegalArgumentException.class, () -> new AiFallbackFacts("openai", "gpt-a", " ", "gpt-b",
                AiFallbackFacts.Reason.UPSTREAM_STATUS));
        assertThrows(IllegalArgumentException.class, () -> new AiFallbackFacts("openai", "gpt-a", "openai", "  ",
                AiFallbackFacts.Reason.UPSTREAM_STATUS));
        assertThrows(NullPointerException.class, () -> new AiFallbackFacts("openai", "gpt-a", "openai", "gpt-b", null));
    }
}

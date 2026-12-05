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

package org.apache.shenyu.common.dto.convert.plugin;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import java.util.Map;
import java.util.stream.Collectors;
import java.util.stream.IntStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class DivideDeveloperProfilesTest {

    private static final String USER = """
            "user":{"labelKey":"dev","sharedValue":"shared","fallback":"strict"}
            """.strip();

    private static final String ALICE = """
            "alice@example.org":{"labelValue":"alice","selectors":["user"]}
            """.strip();

    private String config(final String selectors, final String principals) {
        return "{\"otherLegacyField\":true,\"developerProfiles\":{\"selectors\":{" + selectors + "},\"principals\":{" + principals + "}}}";
    }

    @Test
    void resolvesImmutableServiceAuthorizationsWithIndependentLabelValues() {
        String orders = USER.replace("user", "orders").replace("strict", "shared");
        String bob = ALICE.replace("alice", "bob").replace("user", "orders");
        DivideDeveloperProfiles result = DivideDeveloperProfiles.parse(config(USER + "," + orders, ALICE + "," + bob));
        DivideDeveloperProfiles.SelectorPolicy user = result.getSelectors().get("user");
        assertEquals(Map.of("alice@example.org", "alice"), user.getPersonalLabels());
        assertEquals("dev", user.getLabelKey());
        assertEquals("shared", user.getSharedValue());
        assertFalse(user.isSharedFallback());
        assertTrue(result.getSelectors().get("orders").isSharedFallback());
        assertThrows(UnsupportedOperationException.class, () -> user.getPersonalLabels().clear());
        assertThrows(UnsupportedOperationException.class, () -> result.getSelectors().clear());
    }

    @Test
    void replayedPoliciesCompareByRoutingSemantics() {
        DivideDeveloperProfiles.SelectorPolicy before = DivideDeveloperProfiles.parse(config(USER, ALICE)).getSelectors().get("user");
        DivideDeveloperProfiles.SelectorPolicy replay = DivideDeveloperProfiles.parse(config(USER, ALICE)).getSelectors().get("user");
        assertEquals(before, replay);
        assertEquals(before.hashCode(), replay.hashCode());
        assertNotEquals(before, DivideDeveloperProfiles.parse(config(USER, "")).getSelectors().get("user"));
        assertNotEquals(before, DivideDeveloperProfiles.parse(config(USER.replace("strict", "shared"), ALICE)).getSelectors().get("user"));
    }

    @ParameterizedTest
    @ValueSource(strings = {"{}", "null", "", "{multiSelectorHandle: 1, multiRuleHandle:0}", "{\"developerProfilesInAnotherField\":false}"})
    void legacyAndRollbackHaveNoProfiles(final String value) {
        assertNull(DivideDeveloperProfiles.parse(value));
    }

    @ParameterizedTest
    @ValueSource(strings = {"null", "[]", "true", "{}", "{\"selectors\":{},\"principals\":{}}", "{\"selectors\":{},\"unexpected\":{}}"})
    void rejectsMalformedOptIn(final String block) {
        assertThrows(IllegalArgumentException.class, () -> DivideDeveloperProfiles.parse("{\"developerProfiles\":" + block + "}"));
    }

    @Test
    void rejectsUnknownServicesAmbiguousLabelsDuplicateMembersAndCoercion() {
        final String policy = config(USER, ALICE);
        String sameLabel = ALICE + "," + ALICE.replace("alice@example.org", "bob@example.org");
        assertInvalid(config(USER, sameLabel));
        assertInvalid(config(USER, ALICE.replace("\"alice\"", "\"shared\"")));
        assertInvalid(config(USER, ALICE.replace("\"user\"", "\"missing\"")));
        assertInvalid(config(USER, ALICE.replace("\"user\"", "\"user\",\"user\"")));
        assertInvalid(policy.replace("\"dev\"", "1"));
        assertInvalid(policy.replace("strict", "automatic"));
        assertInvalid(policy.replace("\"fallback\":", "\"fallback\":\"shared\",\"fallback\":"));
        assertInvalid(policy.replace("\"labelKey\"", "labelKey"));
        assertInvalid(policy + "{}");
    }

    @Test
    void checksBoundsAndHandlesEmptyPrincipalRegistry() {
        assertTrue(DivideDeveloperProfiles.parse(config(USER, "")).getSelectors().get("user").getPersonalLabels().isEmpty());
        assertInvalid(config(USER.replace("dev", "d".repeat(129)), ALICE));
        assertInvalid(config(USER, ALICE.replace("alice@example.org", "x".repeat(129))));
        assertInvalid(config(USER, ALICE).replace("true", "\"" + "界".repeat(22_000) + "\""));
        assertInvalid(config(IntStream.range(0, 65).mapToObj(i -> USER.replace("user", "s" + i)).collect(Collectors.joining(",")), ""));
        assertInvalid(config(USER, IntStream.range(0, 129).mapToObj(i -> ALICE.replace("alice", "a" + i)).collect(Collectors.joining(","))));
    }

    private void assertInvalid(final String source) {
        assertThrows(IllegalArgumentException.class, () -> DivideDeveloperProfiles.parse(source));
    }
}

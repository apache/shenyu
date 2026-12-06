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

package org.apache.shenyu.plugin.ai.sensitive.word;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.NullAndEmptySource;
import org.junit.jupiter.params.provider.ValueSource;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link JsonTextValues}.
 */
class JsonTextValuesTest {

    @ParameterizedTest
    @NullAndEmptySource
    @ValueSource(strings = {"   ", "plain text secret", "\"secret\"", "123", "true", "null"})
    void testNonContainerInputsAreSkipped(final String body) {
        assertFalse(JsonTextValues.anyMatch(body, value -> true));
    }

    @Test
    void testWalksDecodedStringsInOrderWhileIgnoringMemberNamesAndNonStrings() {
        String body = " \n {\"forbiddenKey\":123,\"flag\":true,\"empty\":null,"
                + "\"messages\":[{\"role\":\"user\",\"content\":\"\\u0073\\u0065\\u0063\\u0072\\u0065\\u0074\"},"
                + "{\"role\":\"assistant\",\"content\":\"never-visited\"}]}";
        List<String> visited = new ArrayList<>();

        boolean matched = JsonTextValues.anyMatch(body, value -> {
            visited.add(value);
            return "secret".equals(value);
        });

        assertTrue(matched);
        assertEquals(List.of("user", "secret"), visited);
    }

    @Test
    void testTopLevelArrayAndEmbeddedJsonStringsAreDecodedOnce() {
        String body = "[\"first\", {\"arguments\":\"{\\\"nested\\\":\\\"\\\\u0062\\\\u0061\\\\u0064\\\"}\"}]";
        List<String> visited = new ArrayList<>();

        boolean matched = JsonTextValues.anyMatch(body, value -> {
            visited.add(value);
            return false;
        });

        assertFalse(matched);
        assertEquals(List.of("first", "{\"nested\":\"\\u0062\\u0061\\u0064\"}"), visited);
    }

    @Test
    void testMalformedJsonAndExcessiveNestingReturnFalse() {
        assertFalse(JsonTextValues.anyMatch("{\"messages\":[{\"content\":\"safe\"}, broken", "secret"::equals));

        String withinLimit = "[".repeat(64) + "\"target\"" + "]".repeat(64);
        String overLimit = "[".repeat(65) + "\"target\"" + "]".repeat(65);

        assertTrue(JsonTextValues.anyMatch(withinLimit, "target"::equals));
        assertFalse(JsonTextValues.anyMatch(overLimit, "target"::equals));
    }
}

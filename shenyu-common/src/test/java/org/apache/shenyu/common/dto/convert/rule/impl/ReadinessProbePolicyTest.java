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

package org.apache.shenyu.common.dto.convert.rule.impl;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import java.util.HashMap;
import java.util.Map;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class ReadinessProbePolicyTest {

    private static final String POLICY = "{\"selectorId\":\"one\",\"targets\":[\"127.0.0.1:9090\"],\"probe\":{\"type\":\"TCP\"}}";

    private static final String TIMED_POLICY = """
            {"readinessProbes":[{"selectorId":"one","targets":["127.0.0.1:9090"],"probe":{"type":"TCP"},
            "intervalMillis":1000,"timeoutMillis":200,"successThreshold":%d,"freshnessMillis":%d}]}
            """;

    @Test
    void parseOptionalPoliciesAndLegacyFields() {
        assertTrue(ReadinessProbePolicy.parse(null).isEmpty());
        assertTrue(ReadinessProbePolicy.parse("{\"multiSelectorHandle\":\"1\"}").isEmpty());
        // Both the Kubernetes ingress reconciler and Gateway API starter use this exact legacy configuration.
        assertTrue(ReadinessProbePolicy.parse("{multiSelectorHandle: 1, multiRuleHandle:0}").isEmpty());
        assertNull(ReadinessProbePolicy.descriptor(null));
        ReadinessProbePolicy policy = ReadinessProbePolicy.parse("{\"readinessProbes\":[" + POLICY + "]}").get("one");
        assertEquals("TCP", policy.probe());
        assertTrue(policy.targets().contains(ReadinessProbePolicy.address("127.0.0.1:9090")));
        assertEquals(ReadinessProbePolicy.address("[::1]:8080"), ReadinessProbePolicy.address("::1:8080"));
    }

    @ParameterizedTest
    @ValueSource(ints = {1000, 1200, 1300})
    void rejectFreshnessThatExpiresBeforeTheNextSuccess(final int freshness) {
        assertThrows(IllegalArgumentException.class, () -> ReadinessProbePolicy.parse(TIMED_POLICY.formatted(2, freshness)));
    }

    @Test
    void allowOneSuccessOrTimeForTheNextProbeAndSchedulerTick() {
        assertEquals(1000, ReadinessProbePolicy.parse(TIMED_POLICY.formatted(1, 1000)).get("one").freshnessMillis());
        assertEquals(1301, ReadinessProbePolicy.parse(TIMED_POLICY.formatted(2, 1301)).get("one").freshnessMillis());
    }

    @ParameterizedTest
    @ValueSource(strings = {"localhost:8080", "127.0.0.1", "127.0.0.1:0", "127.0.0.1:65536", "0.0.0.0:443",
        "169.254.0.1:80", "[fe80::1%lo0]:443", "127.0.0.1:8080/ready", "127.0.0.1:8080?x=1"})
    void rejectUnsupportedDestinations(final String value) {
        assertThrows(IllegalArgumentException.class, () -> ReadinessProbePolicy.address(value));
    }

    @ParameterizedTest
    @ValueSource(strings = {"credentials", "credentialRef", "headers", "host", "port", "url", "timeoutMillis"})
    void rejectUnrecognizedClientParametersWithoutEchoingValues(final String key) {
        Map<String, String> declaration = new HashMap<>(Map.of("type", "HTTP", "method", "HEAD", "path", "/ready", "expectedStatus", "204"));
        assertEquals("HEAD /ready 204", ReadinessProbePolicy.descriptor(declaration));
        declaration.put(key, "private-value");
        IllegalArgumentException rejected = assertThrows(IllegalArgumentException.class, () -> ReadinessProbePolicy.descriptor(declaration));
        assertEquals("Invalid readiness probe", rejected.getMessage());
    }

    @ParameterizedTest
    @ValueSource(strings = {"/a/../b", "/%2f", "//other/ready", "http://localhost:1/", "/ready?name=secret", "/ready#x", "/ok\r\n"})
    void restrictHttpPath(final String path) {
        assertThrows(IllegalArgumentException.class, () -> ReadinessProbePolicy.descriptor(
                Map.of("type", "HTTP", "method", "GET", "path", path, "expectedStatus", "200")));
    }

    @ParameterizedTest
    @ValueSource(strings = {"\"timeoutMillis\":0", "\"intervalMillis\":0", "\"concurrency\":99", "\"failureThreshold\":0", "\"successThreshold\":0",
        "\"maxBackoffMillis\":10", "\"freshnessMillis\":1", "\"concurrency\":1.1", "\"headers\":{}", "\"selectorId\":\"duplicate\""})
    void rejectInvalidOperatorOptions(final String extra) {
        String entry = POLICY.substring(0, POLICY.length() - 1) + "," + extra + "}";
        assertThrows(IllegalArgumentException.class, () -> ReadinessProbePolicy.parse("{\"readinessProbes\":[" + entry + "]}"));
        assertThrows(IllegalArgumentException.class, () -> ReadinessProbePolicy.parse("{\"readinessProbes\":[" + POLICY + "," + POLICY + "]}"));
    }
}

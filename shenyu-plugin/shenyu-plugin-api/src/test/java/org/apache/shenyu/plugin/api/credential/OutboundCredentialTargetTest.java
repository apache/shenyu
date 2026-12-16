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

package org.apache.shenyu.plugin.api.credential;

import org.apache.shenyu.plugin.api.credential.OutboundCredentialTarget.Capability;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;

import java.net.URI;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Tests validation and authority comparisons for outbound credential bindings.
 */
class OutboundCredentialTargetTest {

    private static final String NAMESPACE = "tenant-1";

    private static final String OWNER = "selector-1";

    private static final String REFERENCE = "mounted/key-1";

    private static final String VERSION = "v1";

    private static final URI ENDPOINT = URI.create("https://backend.test:8443/v1");

    @Test
    void testLegacyMcpUsesAnEmptyNamespace() {
        OutboundCredentialTarget target = new OutboundCredentialTarget(Capability.MCP_BEARER, "", OWNER, ENDPOINT, REFERENCE, VERSION);

        assertEquals("", target.namespace());
        assertThrows(IllegalArgumentException.class, () -> new OutboundCredentialTarget(Capability.MCP_BEARER, NAMESPACE, OWNER, ENDPOINT, REFERENCE, VERSION));
        assertThrows(IllegalArgumentException.class, () -> new OutboundCredentialTarget(Capability.AI_OPENAI, "", OWNER, ENDPOINT, REFERENCE, VERSION));
    }

    @ParameterizedTest
    @ValueSource(strings = {"/v1", "https:/v1", "ftp://backend.test/v1", "https://user@backend.test/v1",
            "https://backend.test/v1?mode=private", "https://backend.test/v1#fragment"})
    void testRejectsEndpointsOutsideTheBindingContract(final String invalidEndpoint) {
        URI uri = URI.create(invalidEndpoint);

        assertThrows(IllegalArgumentException.class, () -> new OutboundCredentialTarget(Capability.AI_OPENAI, NAMESPACE, OWNER, uri, REFERENCE, VERSION));
    }

    @ParameterizedTest
    @MethodSource("invalidIdentifiers")
    void testRejectsInvalidIdentityFields(final String namespace, final String owner, final String reference, final String version) {
        assertThrows(IllegalArgumentException.class, () -> new OutboundCredentialTarget(Capability.AI_OPENAI, namespace, owner, ENDPOINT, reference, version));
    }

    @Test
    void testAcceptsIdentifiersAtTheirLengthLimits() {
        String identifier = "a".repeat(48);
        String reference = "r".repeat(96);

        OutboundCredentialTarget target = new OutboundCredentialTarget(Capability.AI_OPENAI, identifier, identifier, ENDPOINT, reference, identifier);

        assertEquals(reference, target.reference());
    }

    @Test
    void testVersionRotationPreservesAuthorityButChangesBinding() {
        OutboundCredentialTarget original = target(VERSION);
        OutboundCredentialTarget replacement = target("v2");

        assertTrue(original.sameAuthority(replacement));
        assertFalse(original.equals(replacement));
    }

    @ParameterizedTest
    @MethodSource("differentAuthorities")
    void testRejectsReuseAcrossDifferentAuthorities(final OutboundCredentialTarget other) {
        assertFalse(target(VERSION).sameAuthority(other));
    }

    @Test
    void testDiagnosticsOnlyIncludeCapability() {
        assertEquals("OutboundCredentialTarget[AI_OPENAI]", target(VERSION).toString());
    }

    private static OutboundCredentialTarget target(final String version) {
        return new OutboundCredentialTarget(Capability.AI_OPENAI, NAMESPACE, OWNER, ENDPOINT, REFERENCE, version);
    }

    private static Stream<Arguments> invalidIdentifiers() {
        return Stream.of(
                Arguments.of("wrong scope", OWNER, REFERENCE, VERSION),
                Arguments.of(NAMESPACE, "a".repeat(49), REFERENCE, VERSION),
                Arguments.of(NAMESPACE, OWNER, "r".repeat(97), VERSION),
                Arguments.of(NAMESPACE, OWNER, REFERENCE, null),
                Arguments.of(NAMESPACE, OWNER, "mounted:key", VERSION),
                Arguments.of(NAMESPACE, OWNER, REFERENCE, "v.1"));
    }

    private static Stream<Arguments> differentAuthorities() {
        return Stream.of(
                Arguments.of(new OutboundCredentialTarget(Capability.AI_OPENAI, "tenant-2", OWNER, ENDPOINT, REFERENCE, VERSION)),
                Arguments.of(new OutboundCredentialTarget(Capability.AI_OPENAI, NAMESPACE, "selector-2", ENDPOINT, REFERENCE, VERSION)),
                Arguments.of(new OutboundCredentialTarget(Capability.AI_OPENAI, NAMESPACE, OWNER, URI.create("https://backend.test:8443/v2"), REFERENCE, VERSION)),
                Arguments.of(new OutboundCredentialTarget(Capability.AI_OPENAI, NAMESPACE, OWNER, URI.create("https://backend.test:9443/v1"), REFERENCE, VERSION)),
                Arguments.of(new OutboundCredentialTarget(Capability.AI_OPENAI, NAMESPACE, OWNER, ENDPOINT, "mounted/key-2", VERSION)),
                Arguments.of(new OutboundCredentialTarget(Capability.MCP_BEARER, "", OWNER, ENDPOINT, REFERENCE, VERSION)),
                Arguments.of((Object) null));
    }
}

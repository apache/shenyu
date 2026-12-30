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
import org.apache.shenyu.plugin.api.credential.PreparedOutboundCredential.Lease;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.NullAndEmptySource;
import org.junit.jupiter.params.provider.ValueSource;

import java.net.URI;
import java.util.function.Function;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Tests admission and request ownership of prepared outbound credentials.
 */
class PreparedOutboundCredentialTest {

    private static final String MATERIAL = "sample-credential";

    private static final String OWNER = "selector-1";

    private static final String VERSION = "v1";

    @Test
    void testAdapterReceivesTheMaterialForAnEquivalentBinding() {
        try (PreparedOutboundCredential prepared = new PreparedOutboundCredential(target(OWNER, VERSION), MATERIAL);
                Lease lease = prepared.acquire(target(OWNER, VERSION))) {
            String adapted = lease.apply(value -> "adapter:" + value);

            assertEquals("adapter:sample-credential", adapted);
        }
    }

    @Test
    void testDifferentOwnerOrVersionCannotAcquireThePreparedMaterial() {
        OutboundCredentialTarget expected = target(OWNER, VERSION);
        try (PreparedOutboundCredential prepared = new PreparedOutboundCredential(expected, MATERIAL)) {
            assertThrows(IllegalStateException.class, () -> prepared.acquire(target("selector-2", VERSION)));
            assertThrows(IllegalStateException.class, () -> prepared.acquire(target(OWNER, "v2")));

            try (Lease lease = prepared.acquire(expected)) {
                assertEquals(MATERIAL, lease.apply(Function.identity()));
            }
        }
    }

    @Test
    void testRetirementPreventsAdmissionWhileAnAdmittedLeaseCanFinish() {
        OutboundCredentialTarget expected = target(OWNER, VERSION);
        try (PreparedOutboundCredential prepared = new PreparedOutboundCredential(expected, MATERIAL);
                Lease lease = prepared.acquire(expected)) {
            prepared.close();

            assertThrows(IllegalStateException.class, () -> prepared.acquire(expected));
            assertEquals(MATERIAL, lease.apply(Function.identity()));
        }
    }

    @Test
    void testClosingOneLeaseDoesNotCloseOtherLeases() {
        OutboundCredentialTarget expected = target(OWNER, VERSION);
        try (PreparedOutboundCredential prepared = new PreparedOutboundCredential(expected, MATERIAL);
                Lease first = prepared.acquire(expected);
                Lease second = prepared.acquire(expected)) {
            first.close();
            first.close();

            assertThrows(IllegalStateException.class, () -> first.apply(Function.identity()));
            assertEquals(MATERIAL, second.apply(Function.identity()));
        }
    }

    @ParameterizedTest
    @NullAndEmptySource
    @ValueSource(strings = {"  ", "value\r\n", "value\t"})
    void testRejectsInvalidMaterial(final String material) {
        IllegalArgumentException error = assertThrows(IllegalArgumentException.class,
                () -> new PreparedOutboundCredential(target(OWNER, VERSION), material));

        assertEquals("Invalid outbound credential material", error.getMessage());
    }

    @Test
    void testDiagnosticStringsKeepCredentialMaterialRedacted() {
        OutboundCredentialTarget expected = target(OWNER, VERSION);
        try (PreparedOutboundCredential prepared = new PreparedOutboundCredential(expected, MATERIAL);
                Lease lease = prepared.acquire(expected)) {
            assertEquals("PreparedOutboundCredential[REDACTED]", prepared.toString());
            assertEquals("OutboundCredentialLease[REDACTED]", lease.toString());
        }
    }

    private static OutboundCredentialTarget target(final String owner, final String version) {
        return new OutboundCredentialTarget(Capability.AI_OPENAI, "tenant-1", owner, URI.create("https://backend.test/v1"), "mounted/key", version);
    }
}

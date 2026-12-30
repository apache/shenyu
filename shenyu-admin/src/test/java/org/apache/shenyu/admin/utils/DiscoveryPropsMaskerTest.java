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

package org.apache.shenyu.admin.utils;

import org.apache.shenyu.admin.exception.DiscoveryCredentialPlaceholderException;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link DiscoveryPropsMasker}.
 */
public final class DiscoveryPropsMaskerTest {

    @Test
    public void testMaskReplacesPasswordAndKeepsOtherKeys() {
        String masked = DiscoveryPropsMasker.mask("{\"username\":\"nacos\",\"password\":\"secret\",\"groupName\":\"DEFAULT_GROUP\"}");
        assertTrue(masked.contains("\"password\":\"******\""));
        assertTrue(masked.contains("\"username\":\"nacos\""));
        assertTrue(masked.contains("\"groupName\":\"DEFAULT_GROUP\""));
        assertFalse(masked.contains("secret"));
    }

    @Test
    public void testMaskLeavesCredentialFreePropsUnchanged() {
        for (String props : new String[]{null, "", "  ", "{}", "{\"username\":\"nacos\"}", "{\"password\":\"\"}", "not-json"}) {
            assertEquals(props, DiscoveryPropsMasker.mask(props));
        }
    }

    @Test
    public void testMaskIsIdempotent() {
        String once = DiscoveryPropsMasker.mask("{\"password\":\"secret\"}");
        assertEquals(once, DiscoveryPropsMasker.mask(once));
    }

    @Test
    public void testRestoreReplacesPlaceholderWithStoredCredential() {
        String restored = DiscoveryPropsMasker.restore("{\"username\":\"nacos\",\"password\":\"******\"}",
                "{\"username\":\"nacos\",\"password\":\"secret\"}");
        assertEquals("{\"username\":\"nacos\",\"password\":\"secret\"}", restored);
    }

    @Test
    public void testRestoreReturnsNullWhenNothingToRestore() {
        assertNull(DiscoveryPropsMasker.restore("{\"password\":\"secret\"}", "{\"password\":\"stored\"}"));
        assertNull(DiscoveryPropsMasker.restore("{\"username\":\"nacos\"}", "{\"password\":\"stored\"}"));
        assertNull(DiscoveryPropsMasker.restore(null, "{\"password\":\"stored\"}"));
        assertNull(DiscoveryPropsMasker.restore("{\"password\":\"******\"}", "{}"));
        assertNull(DiscoveryPropsMasker.restore("{\"password\":\"******\"}", "not-json"));
    }

    @Test
    public void testRestoreKeepsSubmittedValueWhenStoredHasNoCredential() {
        assertNull(DiscoveryPropsMasker.restore("{\"password\":\"******\",\"groupName\":\"g\"}", "{\"groupName\":\"g\"}"));
    }

    @Test
    public void testPropsEqualIgnoresKeyValueOrder() {
        assertTrue(DiscoveryPropsMasker.propsEqual("{\"username\":\"nacos\",\"password\":\"secret\"}",
                "{\"password\":\"secret\",\"username\":\"nacos\"}"));
        assertFalse(DiscoveryPropsMasker.propsEqual("{\"password\":\"secret\"}", "{\"password\":\"other\"}"));
        assertTrue(DiscoveryPropsMasker.propsEqual(null, null));
        assertFalse(DiscoveryPropsMasker.propsEqual("{\"password\":\"secret\"}", null));
        assertFalse(DiscoveryPropsMasker.propsEqual("not-json", "{\"password\":\"secret\"}"));
    }

    @Test
    public void testMaskCoversAllRegistryCredentialKeys() {
        String masked = DiscoveryPropsMasker.mask("{\"username\":\"nacos\",\"password\":\"pw\",\"passwd\":\"pw2\","
                + "\"secret\":\"s\",\"secretKey\":\"sk\",\"accessKey\":\"ak\",\"token\":\"t\",\"digest\":\"zk-user:zk-pass\","
                + "\"groupName\":\"DEFAULT_GROUP\"}");
        for (String key : new String[]{"password", "passwd", "secret", "secretKey", "accessKey", "token", "digest"}) {
            assertTrue(masked.contains("\"" + key + "\":\"******\""), key + " should be masked");
        }
        assertTrue(masked.contains("\"username\":\"nacos\""));
        assertTrue(masked.contains("\"groupName\":\"DEFAULT_GROUP\""));
        assertFalse(masked.contains("pw"));
        assertFalse(masked.contains("zk-pass"));
    }

    @Test
    public void testMaskMatchesCredentialKeysCaseInsensitively() {
        String masked = DiscoveryPropsMasker.mask("{\"Password\":\"pw\",\"ACCESSKEY\":\"ak\",\"Token\":\"t\"}");
        assertTrue(masked.contains("\"Password\":\"******\""));
        assertTrue(masked.contains("\"ACCESSKEY\":\"******\""));
        assertTrue(masked.contains("\"Token\":\"******\""));
    }

    @Test
    public void testRestoreCoversAllRegistryCredentialKeys() {
        String submitted = "{\"password\":\"******\",\"secretKey\":\"******\",\"digest\":\"******\"}";
        String stored = "{\"password\":\"pw\",\"secretKey\":\"sk\",\"digest\":\"zk-user:zk-pass\"}";
        String restored = DiscoveryPropsMasker.restore(submitted, stored);
        assertTrue(restored.contains("\"password\":\"pw\""));
        assertTrue(restored.contains("\"secretKey\":\"sk\""));
        assertTrue(restored.contains("\"digest\":\"zk-user:zk-pass\""));
    }

    @Test
    public void testContainsPlaceholderDetectsCredentialPlaceholders() {
        assertTrue(DiscoveryPropsMasker.containsPlaceholder("{\"password\":\"******\"}"));
        assertTrue(DiscoveryPropsMasker.containsPlaceholder("{\"GroupName\":\"g\",\"accessKey\":\"******\"}"));
        assertFalse(DiscoveryPropsMasker.containsPlaceholder("{\"password\":\"real\"}"));
        assertFalse(DiscoveryPropsMasker.containsPlaceholder("{\"username\":\"nacos\"}"));
        assertFalse(DiscoveryPropsMasker.containsPlaceholder(null));
        assertFalse(DiscoveryPropsMasker.containsPlaceholder("not-json"));
    }

    @Test
    public void testMaskKeepsNonStringCredentialValuesUnchanged() {
        String props = "{\"password\":42,\"token\":true,\"secretKey\":\"ak\",\"username\":\"nacos\"}";
        String masked = DiscoveryPropsMasker.mask(props);
        assertTrue(masked.contains("\"password\":42"));
        assertTrue(masked.contains("\"token\":true"));
        assertTrue(masked.contains("\"secretKey\":\"******\""));
        assertTrue(masked.contains("\"username\":\"nacos\""));
        assertFalse(masked.contains("42\""));
        assertFalse(masked.contains("true\""));
    }

    @Test
    public void testHasUnrestorablePlaceholderDetectsMissingStoredCounterpart() {
        assertTrue(DiscoveryPropsMasker.hasUnrestorablePlaceholder("{\"password\":\"******\"}", "{\"username\":\"nacos\"}"));
        assertTrue(DiscoveryPropsMasker.hasUnrestorablePlaceholder("{\"accessKey\":\"******\"}", "{}"));
        assertFalse(DiscoveryPropsMasker.hasUnrestorablePlaceholder("{\"password\":\"******\"}",
                "{\"password\":\"stored\"}"));
        assertFalse(DiscoveryPropsMasker.hasUnrestorablePlaceholder("{\"password\":\"real\"}", "{}"));
        assertFalse(DiscoveryPropsMasker.hasUnrestorablePlaceholder("{\"password\":42}", "{}"));
        assertFalse(DiscoveryPropsMasker.hasUnrestorablePlaceholder(null, "{}"));
        assertFalse(DiscoveryPropsMasker.hasUnrestorablePlaceholder("{\"password\":\"******\"}", "not-json"));
    }

    @Test
    public void testRestoreOrRejectRestoresEveryPlaceholderOrFails() {
        assertTrue(DiscoveryPropsMasker.propsEqual("{\"password\":\"pw\",\"token\":\"new\"}",
                DiscoveryPropsMasker.restoreOrReject("{\"password\":\"******\",\"token\":\"new\"}", "{\"password\":\"pw\"}")));
        assertEquals("{\"password\":\"******\"}", DiscoveryPropsMasker.restoreOrReject("{\"password\":\"******\"}", "{\"password\":\"******\"}"));
        assertNull(DiscoveryPropsMasker.restoreOrReject(null, "{\"password\":\"pw\"}"));
        for (String stored : new String[]{null, "not-json", "{}", "{\"token\":\"stored\"}"}) {
            assertThrows(DiscoveryCredentialPlaceholderException.class,
                () -> DiscoveryPropsMasker.restoreOrReject("{\"password\":\"******\",\"token\":\"******\"}", stored));
        }
    }

    @Test
    public void testMaskLeavesAnObjectOrAnArrayUnderACredentialKeyUnchanged() {
        for (String props : new String[]{"{\"password\":{\"value\":\"secret\"},\"username\":\"nacos\"}",
                "{\"digest\":[\"zk-user:zk-pass\"],\"username\":\"nacos\"}"}) {
            assertEquals(props, DiscoveryPropsMasker.mask(props));
        }
    }

    @Test
    public void testContainsPlaceholderReadsPastAnObjectUnderACredentialKey() {
        assertFalse(DiscoveryPropsMasker.containsPlaceholder("{\"password\":{\"value\":\"secret\"}}"));
        assertTrue(DiscoveryPropsMasker.containsPlaceholder("{\"password\":{\"value\":\"secret\"},\"token\":\"******\"}"));
    }

    @Test
    public void testHasUnrestorablePlaceholderReadsPastAnObjectUnderACredentialKey() {
        assertFalse(DiscoveryPropsMasker.hasUnrestorablePlaceholder("{\"password\":{\"value\":\"secret\"}}", "{}"));
        assertTrue(DiscoveryPropsMasker.hasUnrestorablePlaceholder("{\"password\":{\"value\":\"secret\"},\"token\":\"******\"}", "{}"));
    }
}

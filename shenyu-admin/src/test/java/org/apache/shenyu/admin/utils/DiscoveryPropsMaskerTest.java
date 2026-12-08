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

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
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
}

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

package org.apache.shenyu.register.common.protocol;

import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test cases for {@link RegistrationProtocol}.
 */
public final class RegistrationProtocolTest {

    @Test
    public void testResolveVersionDefaultsNullToV1() {
        assertEquals(RegistrationProtocol.V1, RegistrationProtocol.resolveVersion(null));
    }

    @Test
    public void testResolveVersionAcceptsV1() {
        assertEquals(RegistrationProtocol.V1, RegistrationProtocol.resolveVersion(RegistrationProtocol.V1));
    }

    @Test
    public void testResolveVersionRejectsUnsupportedVersions() {
        IllegalArgumentException empty = assertThrows(IllegalArgumentException.class,
                () -> RegistrationProtocol.resolveVersion(""));
        assertEquals(RegistrationProtocol.UNSUPPORTED_VERSION, empty.getMessage());

        IllegalArgumentException v2 = assertThrows(IllegalArgumentException.class,
                () -> RegistrationProtocol.resolveVersion("2"));
        assertEquals(RegistrationProtocol.UNSUPPORTED_VERSION, v2.getMessage());
    }

    @Test
    public void testStableContractConstants() {
        assertEquals("X-Shenyu-Register-Protocol-Version", RegistrationProtocol.VERSION_HEADER);
        assertEquals("X-Shenyu-Client-Version", RegistrationProtocol.CLIENT_VERSION_HEADER);
        assertEquals("X-Shenyu-Register-Capabilities", RegistrationProtocol.CAPABILITIES_HEADER);
        assertEquals("/shenyu-client", RegistrationProtocol.CLIENT_PATH);
        assertEquals("/shenyu-client/register-metadata", RegistrationProtocol.META_PATH);
        assertEquals("/shenyu-client/register-uri", RegistrationProtocol.URI_PATH);
        assertEquals("/shenyu-client/register-apiDoc", RegistrationProtocol.API_DOC_PATH);
        assertEquals("/shenyu-client/register-discoveryConfig", RegistrationProtocol.DISCOVERY_CONFIG_PATH);
        assertEquals("/shenyu-client/register-mcp", RegistrationProtocol.MCP_TOOLS_PATH);
        assertEquals("/shenyu-client/offline", RegistrationProtocol.OFFLINE_PATH);
        assertEquals("/instance/beat", RegistrationProtocol.BEAT_URI_PATH);
        assertEquals("/platform/login", RegistrationProtocol.LOGIN_PATH);
        assertEquals("metadata,uri,api-doc,discovery-config,mcp,offline,heartbeat", RegistrationProtocol.V1_CAPABILITIES);
    }
}

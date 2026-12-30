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

import org.apache.shenyu.register.common.dto.URIRegisterDTO;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;

/**
 * Test cases for {@link RegistrationFencingProtocol}.
 */
public final class RegistrationFencingProtocolTest {

    @Test
    public void testResponseOkBuildsSuccessEnvelope() {
        RegistrationFencingProtocol.MutationData payload =
                new RegistrationFencingProtocol.MutationData("1", "2", RegistrationFencingProtocol.REGISTER, "applied");

        RegistrationFencingProtocol.Response<RegistrationFencingProtocol.MutationData> response =
                RegistrationFencingProtocol.Response.ok(payload);

        assertEquals(RegistrationFencingProtocol.OK, response.code());
        assertEquals(RegistrationFencingProtocol.OK, response.message());
        assertSame(payload, response.data());
    }

    @Test
    public void testResponseErrorBuildsErrorEnvelopeWithoutData() {
        RegistrationFencingProtocol.Response<Void> response =
                RegistrationFencingProtocol.Response.error(RegistrationFencingProtocol.STALE_SESSION, "session superseded");

        assertEquals(RegistrationFencingProtocol.STALE_SESSION, response.code());
        assertEquals("session superseded", response.message());
        assertNull(response.data());
    }

    @Test
    public void testEndpointAndOperationConstants() {
        assertEquals("boot-session-fencing-v1", RegistrationFencingProtocol.CAPABILITY);
        assertEquals("/registration-fencing/targets", RegistrationFencingProtocol.TARGETS_PATH);
        assertEquals("/registration-fencing/targets/{targetId}/replace", RegistrationFencingProtocol.REPLACE_PATH);
        assertEquals("/registration-fencing/targets/{targetId}/disable", RegistrationFencingProtocol.DISABLE_PATH);
        assertEquals("/shenyu-client/registration-sessions/acquire", RegistrationFencingProtocol.ACQUIRE_PATH);
        assertEquals("/shenyu-client/registration-sessions/{sessionId}/mutate", RegistrationFencingProtocol.MUTATE_PATH);
        assertEquals("REGISTER", RegistrationFencingProtocol.REGISTER);
        assertEquals("UPDATE", RegistrationFencingProtocol.UPDATE);
        assertEquals("HEARTBEAT", RegistrationFencingProtocol.HEARTBEAT);
        assertEquals("OFFLINE", RegistrationFencingProtocol.OFFLINE);
    }

    @Test
    public void testProtocolRecordComponents() {
        RegistrationFencingProtocol.TargetRequest targetRequest = new RegistrationFencingProtocol.TargetRequest(
                "domain-1", "ns-1", "sel-1", "http://", "127.0.0.1", 8080, "principal-1");
        assertEquals("domain-1", targetRequest.domainId());
        assertEquals(Integer.valueOf(8080), targetRequest.port());

        RegistrationFencingProtocol.ReplaceRequest replaceRequest = new RegistrationFencingProtocol.ReplaceRequest(
                "req-1", "boot-1", "1", "boot-2", "principal-2");
        assertEquals("boot-2", replaceRequest.startupId());

        RegistrationFencingProtocol.AcquireRequest acquireRequest = new RegistrationFencingProtocol.AcquireRequest(
                "domain-1", "target-1", "boot-2", "1");
        assertEquals("target-1", acquireRequest.targetId());

        URIRegisterDTO uri = URIRegisterDTO.builder().host("127.0.0.1").port(8080).build();
        RegistrationFencingProtocol.MutationRequest mutationRequest = new RegistrationFencingProtocol.MutationRequest(
                "domain-1", "sess-1", "sel-1", "2", "1", RegistrationFencingProtocol.REGISTER, uri);
        assertSame(uri, mutationRequest.payload());

        RegistrationFencingProtocol.SessionData sessionData = new RegistrationFencingProtocol.SessionData(
                "domain-1", "target-1", "ns-1", "sel-1", "sess-1", "boot-2", "2", "ACTIVE", "1", "127.0.0.1", 8080, "http://");
        assertEquals("ACTIVE", sessionData.state());

        RegistrationFencingProtocol.TargetData targetData = new RegistrationFencingProtocol.TargetData(
                "target-1", "domain-1", "ns-1", "sel-1", "http://", "127.0.0.1", 8080, "2", "ENABLED");
        assertEquals("ENABLED", targetData.state());
    }
}

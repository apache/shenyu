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

package org.apache.shenyu.admin.controller;

import org.apache.shenyu.admin.config.properties.RegistrationFencingProperties;
import org.apache.shenyu.admin.model.custom.UserInfo;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingException;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingService;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shenyu.register.common.protocol.RegistrationFencingProtocol;
import org.apache.shenyu.register.common.protocol.RegistrationProtocol;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.http.HttpStatus;
import org.springframework.http.ResponseEntity;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Unit tests for {@link RegistrationFencingController}.
 */
@ExtendWith(MockitoExtension.class)
public final class RegistrationFencingControllerTest {

    @Mock
    private RegistrationFencingService fencingService;

    private RegistrationFencingProperties properties;

    private RegistrationFencingController controller;

    @BeforeEach
    public void setUp() {
        properties = new RegistrationFencingProperties();
        properties.setEnabled(true);
        controller = new RegistrationFencingController(fencingService, properties);
        SessionUtil.setLocalVisitor(UserInfo.builder().userId("u-1").userName(AdminConstants.ADMIN_NAME).build());
    }

    @AfterEach
    public void tearDown() {
        SessionUtil.clean();
    }

    @Test
    public void testRejectsWhenFencingDisabled() {
        properties.setEnabled(false);
        RegistrationFencingProtocol.TargetRequest request = new RegistrationFencingProtocol.TargetRequest(
                "dom", "ns", "sel", "http", "127.0.0.1", 8080, "u-1");
        ResponseEntity<RegistrationFencingProtocol.Response<RegistrationFencingProtocol.TargetData>> response =
                controller.createTarget(RegistrationProtocol.V1, request);
        assertEquals(HttpStatus.SERVICE_UNAVAILABLE, response.getStatusCode());
        assertNotNull(response.getBody());
        assertEquals(RegistrationFencingProtocol.FENCING_NOT_ENABLED, response.getBody().code());
        verify(fencingService, never()).createTarget(any(), eq(true));
    }

    @Test
    public void testRejectsInvalidOrMissingProtocolVersion() {
        RegistrationFencingProtocol.AcquireRequest request = new RegistrationFencingProtocol.AcquireRequest(
                "dom", "target-1", "startup-1", "1");
        ResponseEntity<RegistrationFencingProtocol.Response<RegistrationFencingProtocol.SessionData>> missingVersion =
                controller.acquire(null, request);
        assertEquals(HttpStatus.BAD_REQUEST, missingVersion.getStatusCode());
        assertNotNull(missingVersion.getBody());
        assertEquals(RegistrationFencingProtocol.INVALID_REQUEST, missingVersion.getBody().code());

        ResponseEntity<RegistrationFencingProtocol.Response<RegistrationFencingProtocol.SessionData>> wrongVersion =
                controller.acquire("2", request);
        assertEquals(HttpStatus.BAD_REQUEST, wrongVersion.getStatusCode());
        assertNotNull(wrongVersion.getBody());
        assertEquals(RegistrationFencingProtocol.INVALID_REQUEST, wrongVersion.getBody().code());
    }

    @Test
    public void testCreateTargetAndReplaceAndDisableSuccess() {
        RegistrationFencingProtocol.TargetData targetData = new RegistrationFencingProtocol.TargetData(
                "t-1", "dom", "ns", "sel", "http", "127.0.0.1", 8080, "1", "ACTIVE");
        when(fencingService.createTarget(any(), eq(true))).thenReturn(RegistrationFencingProtocol.Response.ok(targetData));
        RegistrationFencingProtocol.TargetRequest targetReq = new RegistrationFencingProtocol.TargetRequest(
                "dom", "ns", "sel", "http", "127.0.0.1", 8080, "u-1");
        ResponseEntity<RegistrationFencingProtocol.Response<RegistrationFencingProtocol.TargetData>> createResp =
                controller.createTarget(RegistrationProtocol.V1, targetReq);
        assertEquals(HttpStatus.OK, createResp.getStatusCode());
        assertEquals(targetData, createResp.getBody().data());

        RegistrationFencingProtocol.SessionData sessionData = new RegistrationFencingProtocol.SessionData(
                "dom", "t-1", "ns", "sel", "sess-1", "startup-2", "2", "ACTIVE", "0", "127.0.0.1", 8080, "http");
        when(fencingService.replace(eq("t-1"), any(), eq(true))).thenReturn(RegistrationFencingProtocol.Response.ok(sessionData));
        RegistrationFencingProtocol.ReplaceRequest replaceReq = new RegistrationFencingProtocol.ReplaceRequest(
                "req-1", "startup-1", "1", "startup-2", "u-1");
        ResponseEntity<RegistrationFencingProtocol.Response<RegistrationFencingProtocol.SessionData>> replaceResp =
                controller.replace(RegistrationProtocol.V1, "t-1", replaceReq);
        assertEquals(HttpStatus.OK, replaceResp.getStatusCode());
        assertEquals("sess-1", replaceResp.getBody().data().sessionId());

        when(fencingService.disable("t-1", true)).thenReturn(RegistrationFencingProtocol.Response.ok(targetData));
        ResponseEntity<RegistrationFencingProtocol.Response<RegistrationFencingProtocol.TargetData>> disableResp =
                controller.disable(RegistrationProtocol.V1, "t-1");
        assertEquals(HttpStatus.OK, disableResp.getStatusCode());
        verify(fencingService).disable("t-1", true);
    }

    @Test
    public void testMutateOverridesMismatchedBodySessionIdWithPathSessionId() {
        RegistrationFencingProtocol.MutationRequest request = new RegistrationFencingProtocol.MutationRequest(
                "dom", "wrong-session", "sel", "1", "1", RegistrationFencingProtocol.REGISTER, null);
        RegistrationFencingProtocol.MutationData mutationData = new RegistrationFencingProtocol.MutationData(
                "1", "1", RegistrationFencingProtocol.REGISTER, "APPLIED");
        when(fencingService.mutate(any(), eq("u-1"))).thenReturn(RegistrationFencingProtocol.Response.ok(mutationData));

        ResponseEntity<RegistrationFencingProtocol.Response<RegistrationFencingProtocol.MutationData>> response =
                controller.mutate(RegistrationProtocol.V1, "path-session", request);

        assertEquals(HttpStatus.OK, response.getStatusCode());
        ArgumentCaptor<RegistrationFencingProtocol.MutationRequest> captor =
                ArgumentCaptor.forClass(RegistrationFencingProtocol.MutationRequest.class);
        verify(fencingService).mutate(captor.capture(), eq("u-1"));
        assertEquals("path-session", captor.getValue().sessionId());
        assertEquals("sel", captor.getValue().selectorId());
    }

    @Test
    public void testMapsFencingExceptionCodesToHttpStatuses() {
        when(fencingService.acquire(any(), eq("u-1")))
                .thenThrow(new RegistrationFencingException(RegistrationFencingProtocol.FORBIDDEN, "forbidden"))
                .thenThrow(new RegistrationFencingException(RegistrationFencingProtocol.TARGET_NOT_FOUND, "missing"))
                .thenThrow(new RegistrationFencingException(RegistrationFencingProtocol.INVALID_REQUEST, "bad"))
                .thenThrow(new RegistrationFencingException(RegistrationFencingProtocol.CAS_MISMATCH, "conflict"));
        RegistrationFencingProtocol.AcquireRequest request = new RegistrationFencingProtocol.AcquireRequest(
                "dom", "target-1", "startup-1", "1");

        assertEquals(HttpStatus.FORBIDDEN, controller.acquire(RegistrationProtocol.V1, request).getStatusCode());
        assertEquals(HttpStatus.NOT_FOUND, controller.acquire(RegistrationProtocol.V1, request).getStatusCode());
        assertEquals(HttpStatus.BAD_REQUEST, controller.acquire(RegistrationProtocol.V1, request).getStatusCode());
        assertEquals(HttpStatus.CONFLICT, controller.acquire(RegistrationProtocol.V1, request).getStatusCode());
    }
}

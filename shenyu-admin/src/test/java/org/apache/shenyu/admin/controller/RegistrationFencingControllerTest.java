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
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.register.common.protocol.RegistrationFencingProtocol;
import org.apache.shenyu.register.common.protocol.RegistrationProtocol;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.http.MediaType;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.request.MockMvcRequestBuilders;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;

import static org.hamcrest.core.Is.is;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * Unit tests for {@link RegistrationFencingController}.
 */
@ExtendWith(MockitoExtension.class)
public final class RegistrationFencingControllerTest {

    @Mock
    private RegistrationFencingService fencingService;

    private RegistrationFencingProperties properties;

    private MockMvc mockMvc;

    @BeforeEach
    public void setUp() {
        properties = new RegistrationFencingProperties();
        properties.setEnabled(true);
        RegistrationFencingController controller = new RegistrationFencingController(fencingService, properties);
        mockMvc = MockMvcBuilders.standaloneSetup(controller).build();
        SessionUtil.setLocalVisitor(UserInfo.builder().userId("u-1").userName(AdminConstants.ADMIN_NAME).build());
    }

    @AfterEach
    public void tearDown() {
        SessionUtil.clean();
    }

    @Test
    public void testRejectsWhenFencingDisabled() throws Exception {
        properties.setEnabled(false);
        RegistrationFencingProtocol.TargetRequest request = new RegistrationFencingProtocol.TargetRequest(
                "dom", "ns", "sel", "http", "127.0.0.1", 8080, "u-1");
        mockMvc.perform(MockMvcRequestBuilders.post(RegistrationFencingProtocol.TARGETS_PATH)
                        .header(RegistrationProtocol.VERSION_HEADER, RegistrationProtocol.V1)
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(request)))
                .andExpect(status().isServiceUnavailable())
                .andExpect(jsonPath("$.code", is(RegistrationFencingProtocol.FENCING_NOT_ENABLED)));
        verify(fencingService, never()).createTarget(any(), eq(true));
    }

    @Test
    public void testRejectsMissingProtocolVersionHeader() throws Exception {
        RegistrationFencingProtocol.AcquireRequest request = new RegistrationFencingProtocol.AcquireRequest(
                "dom", "target-1", "startup-1", "1");
        mockMvc.perform(MockMvcRequestBuilders.post(RegistrationFencingProtocol.ACQUIRE_PATH)
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(request)))
                .andExpect(status().isBadRequest())
                .andExpect(jsonPath("$.code", is(RegistrationFencingProtocol.INVALID_REQUEST)));
        verify(fencingService, never()).acquire(any(), any());
    }

    @Test
    public void testRejectsInvalidProtocolVersionHeader() throws Exception {
        RegistrationFencingProtocol.AcquireRequest request = new RegistrationFencingProtocol.AcquireRequest(
                "dom", "target-1", "startup-1", "1");
        mockMvc.perform(MockMvcRequestBuilders.post(RegistrationFencingProtocol.ACQUIRE_PATH)
                        .header(RegistrationProtocol.VERSION_HEADER, "2")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(request)))
                .andExpect(status().isBadRequest())
                .andExpect(jsonPath("$.code", is(RegistrationFencingProtocol.INVALID_REQUEST)));
        verify(fencingService, never()).acquire(any(), any());
    }

    @Test
    public void testCreateTargetSuccess() throws Exception {
        RegistrationFencingProtocol.TargetData targetData = new RegistrationFencingProtocol.TargetData(
                "t-1", "dom", "ns", "sel", "http", "127.0.0.1", 8080, "1", "ACTIVE");
        when(fencingService.createTarget(any(), eq(true))).thenReturn(RegistrationFencingProtocol.Response.ok(targetData));
        RegistrationFencingProtocol.TargetRequest targetReq = new RegistrationFencingProtocol.TargetRequest(
                "dom", "ns", "sel", "http", "127.0.0.1", 8080, "u-1");
        mockMvc.perform(MockMvcRequestBuilders.post(RegistrationFencingProtocol.TARGETS_PATH)
                        .header(RegistrationProtocol.VERSION_HEADER, RegistrationProtocol.V1)
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(targetReq)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(RegistrationFencingProtocol.OK)))
                .andExpect(jsonPath("$.data.targetId", is("t-1")));
    }

    @Test
    public void testReplaceSuccess() throws Exception {
        RegistrationFencingProtocol.SessionData sessionData = new RegistrationFencingProtocol.SessionData(
                "dom", "t-1", "ns", "sel", "sess-1", "startup-2", "2", "ACTIVE", "0", "127.0.0.1", 8080, "http");
        when(fencingService.replace(eq("t-1"), any(), eq(true))).thenReturn(RegistrationFencingProtocol.Response.ok(sessionData));
        RegistrationFencingProtocol.ReplaceRequest replaceReq = new RegistrationFencingProtocol.ReplaceRequest(
                "req-1", "startup-1", "1", "startup-2", "u-1");
        mockMvc.perform(MockMvcRequestBuilders.post(RegistrationFencingProtocol.REPLACE_PATH, "t-1")
                        .header(RegistrationProtocol.VERSION_HEADER, RegistrationProtocol.V1)
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(replaceReq)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(RegistrationFencingProtocol.OK)))
                .andExpect(jsonPath("$.data.sessionId", is("sess-1")));
    }

    @Test
    public void testDisableSuccess() throws Exception {
        RegistrationFencingProtocol.TargetData targetData = new RegistrationFencingProtocol.TargetData(
                "t-1", "dom", "ns", "sel", "http", "127.0.0.1", 8080, "1", "DISABLED");
        when(fencingService.disable("t-1", true)).thenReturn(RegistrationFencingProtocol.Response.ok(targetData));
        mockMvc.perform(MockMvcRequestBuilders.post(RegistrationFencingProtocol.DISABLE_PATH, "t-1")
                        .header(RegistrationProtocol.VERSION_HEADER, RegistrationProtocol.V1))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(RegistrationFencingProtocol.OK)))
                .andExpect(jsonPath("$.data.state", is("DISABLED")));
        verify(fencingService).disable("t-1", true);
    }

    @Test
    public void testMutateOverridesMismatchedBodySessionIdWithPathSessionId() throws Exception {
        RegistrationFencingProtocol.MutationRequest request = new RegistrationFencingProtocol.MutationRequest(
                "dom", "wrong-session", "sel", "1", "1", RegistrationFencingProtocol.REGISTER, null);
        RegistrationFencingProtocol.MutationData mutationData = new RegistrationFencingProtocol.MutationData(
                "1", "1", RegistrationFencingProtocol.REGISTER, "APPLIED");
        when(fencingService.mutate(any(), eq("u-1"))).thenReturn(RegistrationFencingProtocol.Response.ok(mutationData));

        mockMvc.perform(MockMvcRequestBuilders.post(RegistrationFencingProtocol.MUTATE_PATH, "path-session")
                        .header(RegistrationProtocol.VERSION_HEADER, RegistrationProtocol.V1)
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(request)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(RegistrationFencingProtocol.OK)));

        ArgumentCaptor<RegistrationFencingProtocol.MutationRequest> captor =
                ArgumentCaptor.forClass(RegistrationFencingProtocol.MutationRequest.class);
        verify(fencingService).mutate(captor.capture(), eq("u-1"));
        assertEquals("path-session", captor.getValue().sessionId());
        assertEquals("sel", captor.getValue().selectorId());
    }

    @Test
    public void testMapsFencingExceptionCodesToHttpStatuses() throws Exception {
        when(fencingService.acquire(any(), eq("u-1")))
                .thenThrow(new RegistrationFencingException(RegistrationFencingProtocol.FORBIDDEN, "forbidden"))
                .thenThrow(new RegistrationFencingException(RegistrationFencingProtocol.TARGET_NOT_FOUND, "missing"))
                .thenThrow(new RegistrationFencingException(RegistrationFencingProtocol.INVALID_REQUEST, "bad"))
                .thenThrow(new RegistrationFencingException(RegistrationFencingProtocol.CAS_MISMATCH, "conflict"));
        RegistrationFencingProtocol.AcquireRequest request = new RegistrationFencingProtocol.AcquireRequest(
                "dom", "target-1", "startup-1", "1");
        String payload = GsonUtils.getInstance().toJson(request);

        mockMvc.perform(MockMvcRequestBuilders.post(RegistrationFencingProtocol.ACQUIRE_PATH)
                        .header(RegistrationProtocol.VERSION_HEADER, RegistrationProtocol.V1)
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(payload))
                .andExpect(status().isForbidden());
        mockMvc.perform(MockMvcRequestBuilders.post(RegistrationFencingProtocol.ACQUIRE_PATH)
                        .header(RegistrationProtocol.VERSION_HEADER, RegistrationProtocol.V1)
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(payload))
                .andExpect(status().isNotFound());
        mockMvc.perform(MockMvcRequestBuilders.post(RegistrationFencingProtocol.ACQUIRE_PATH)
                        .header(RegistrationProtocol.VERSION_HEADER, RegistrationProtocol.V1)
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(payload))
                .andExpect(status().isBadRequest());
        mockMvc.perform(MockMvcRequestBuilders.post(RegistrationFencingProtocol.ACQUIRE_PATH)
                        .header(RegistrationProtocol.VERSION_HEADER, RegistrationProtocol.V1)
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(payload))
                .andExpect(status().isConflict());
    }
}

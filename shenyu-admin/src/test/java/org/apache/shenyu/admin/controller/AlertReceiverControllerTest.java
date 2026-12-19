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

import org.apache.shenyu.admin.exception.ExceptionHandlers;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.model.query.AlertReceiverQuery;
import org.apache.shenyu.admin.service.AlertReceiverService;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shenyu.alert.model.AlertReceiverDTO;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.http.MediaType;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.request.MockMvcRequestBuilders;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;

import java.util.Collections;
import java.util.List;

import static org.hamcrest.core.Is.is;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * Unit tests for {@link AlertReceiverController}.
 */
@ExtendWith(MockitoExtension.class)
public final class AlertReceiverControllerTest {

    private MockMvc mockMvc;

    @InjectMocks
    private AlertReceiverController alertReceiverController;

    @Mock
    private AlertReceiverService alertReceiverService;

    @BeforeEach
    public void setUp() {
        this.mockMvc = MockMvcBuilders.standaloneSetup(alertReceiverController)
                .setControllerAdvice(new ExceptionHandlers(null))
                .build();
    }

    @Test
    public void testAddAndEditAndDeleteReceiver() throws Exception {
        final AlertReceiverDTO dto = new AlertReceiverDTO();
        dto.setId("r-1");
        dto.setName("ops-webhook");

        mockMvc.perform(MockMvcRequestBuilders.post("/alert/receiver")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(dto)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.CREATE_SUCCESS)));
        verify(alertReceiverService).addReceiver(any(AlertReceiverDTO.class));

        mockMvc.perform(MockMvcRequestBuilders.put("/alert/receiver")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(dto)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.UPDATE_SUCCESS)));
        verify(alertReceiverService).updateReceiver(any(AlertReceiverDTO.class));

        mockMvc.perform(MockMvcRequestBuilders.delete("/alert/receiver/batch")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(List.of("r-1", "r-2"))))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.DELETE_SUCCESS)));
        verify(alertReceiverService).deleteReceiver(List.of("r-1", "r-2"));
    }

    @Test
    public void testGetReceiverDetailAndPagedQuery() throws Exception {
        final AlertReceiverDTO dto = new AlertReceiverDTO();
        dto.setId("r-1");
        dto.setName("ops-email");
        when(alertReceiverService.detail("r-1")).thenReturn(dto);

        mockMvc.perform(MockMvcRequestBuilders.get("/alert/receiver/{id}", "r-1"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.data.id", is("r-1")))
                .andExpect(jsonPath("$.data.name", is("ops-email")));

        final CommonPager<AlertReceiverDTO> pager = new CommonPager<>(new PageParameter(1, 10), Collections.singletonList(dto));
        when(alertReceiverService.listByPage(any(AlertReceiverQuery.class))).thenReturn(pager);

        mockMvc.perform(MockMvcRequestBuilders.get("/alert/receiver")
                        .param("currentPage", "1")
                        .param("pageSize", "10")
                        .param("namespaceId", "ns-1"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.data.dataList[0].id", is("r-1")));

        final ArgumentCaptor<AlertReceiverQuery> captor = ArgumentCaptor.forClass(AlertReceiverQuery.class);
        verify(alertReceiverService).listByPage(captor.capture());
        assertEquals("ns-1", captor.getValue().getNamespaceId());
        assertEquals(1, captor.getValue().getPageParameter().getCurrentPage());
        assertEquals(10, captor.getValue().getPageParameter().getPageSize());
    }

    @Test
    public void testGetReceiversMissingRequiredPageParamReturnsError() throws Exception {
        mockMvc.perform(MockMvcRequestBuilders.get("/alert/receiver")
                        .param("pageSize", "10"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", is("currentPage parameter is missing")));
        verifyNoInteractions(alertReceiverService);
    }

    @Test
    public void testSendTestMsgSuccessUnavailableAndException() throws Exception {
        final AlertReceiverDTO dto = new AlertReceiverDTO();
        dto.setId("r-1");
        when(alertReceiverService.sendTestMsg(any(AlertReceiverDTO.class)))
                .thenReturn(true)
                .thenReturn(false)
                .thenThrow(new IllegalStateException("smtp down"));

        final String payload = GsonUtils.getInstance().toJson(dto);
        mockMvc.perform(MockMvcRequestBuilders.post("/alert/receiver/test")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(payload))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)));

        mockMvc.perform(MockMvcRequestBuilders.post("/alert/receiver/test")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(payload))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", is("Notify service not available, please check config!")));

        mockMvc.perform(MockMvcRequestBuilders.post("/alert/receiver/test")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(payload))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", is("Notify service error: smtp down")));
    }
}

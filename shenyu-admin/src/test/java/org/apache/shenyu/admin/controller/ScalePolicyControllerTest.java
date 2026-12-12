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
import org.apache.shenyu.admin.mapper.ScalePolicyMapper;
import org.apache.shenyu.admin.model.dto.ScalePolicyDTO;
import org.apache.shenyu.admin.model.vo.ScalePolicyVO;
import org.apache.shenyu.admin.service.ScalePolicyService;
import org.apache.shenyu.admin.spring.SpringBeanUtils;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.context.ConfigurableApplicationContext;
import org.springframework.http.MediaType;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.request.MockMvcRequestBuilders;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;

import java.util.List;

import static org.hamcrest.Matchers.containsString;
import static org.hamcrest.core.Is.is;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * Unit tests for {@link ScalePolicyController}.
 */
@ExtendWith(MockitoExtension.class)
public final class ScalePolicyControllerTest {

    private MockMvc mockMvc;

    @InjectMocks
    private ScalePolicyController scalePolicyController;

    @Mock
    private ScalePolicyService scalePolicyService;

    @Mock
    private ScalePolicyMapper scalePolicyMapper;

    private ConfigurableApplicationContext applicationContext;

    @BeforeEach
    public void setUp() {
        this.mockMvc = MockMvcBuilders.standaloneSetup(scalePolicyController)
                .setControllerAdvice(new ExceptionHandlers(null))
                .build();
        this.applicationContext = mock(ConfigurableApplicationContext.class);
        SpringBeanUtils.getInstance().setApplicationContext(applicationContext);
    }

    @AfterEach
    public void tearDown() {
        SpringBeanUtils.getInstance().setApplicationContext(null);
    }

    @Test
    public void testSelectAllAndDetailPolicyFoundAndMissing() throws Exception {
        final ScalePolicyVO vo = new ScalePolicyVO("p-1", 1, 1, 2, null, null, null, null);
        when(scalePolicyService.selectAll()).thenReturn(List.of(vo));
        mockMvc.perform(MockMvcRequestBuilders.get("/scale/policy/getAllPolicies"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.QUERY_SUCCESS)))
                .andExpect(jsonPath("$.data[0].id", is("p-1")));

        when(scalePolicyService.findById("p-1")).thenReturn(vo).thenReturn(null);
        mockMvc.perform(MockMvcRequestBuilders.get("/scale/policy/{id}", "p-1"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.DETAIL_SUCCESS)))
                .andExpect(jsonPath("$.data.id", is("p-1")));

        mockMvc.perform(MockMvcRequestBuilders.get("/scale/policy/{id}", "p-1"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.DETAIL_FAILED)));
    }

    @Test
    public void testUpdateScalePolicySuccessAndValidationErrors() throws Exception {
        when(applicationContext.getBean(ScalePolicyMapper.class)).thenReturn(scalePolicyMapper);
        when(scalePolicyMapper.existed("p-1")).thenReturn(Boolean.TRUE);
        when(scalePolicyService.update(any(ScalePolicyDTO.class))).thenReturn(1);

        mockMvc.perform(MockMvcRequestBuilders.put("/scale/policy")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content("{\"id\":\"p-1\",\"sort\":1,\"status\":1,\"num\":3}"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.UPDATE_SUCCESS)))
                .andExpect(jsonPath("$.data", is(1)));
        verify(scalePolicyService).update(any(ScalePolicyDTO.class));

        mockMvc.perform(MockMvcRequestBuilders.put("/scale/policy")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content("{\"num\":1}"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", containsString("Request error! invalid argument")));

        when(scalePolicyMapper.existed("missing-id")).thenReturn(Boolean.FALSE);
        mockMvc.perform(MockMvcRequestBuilders.put("/scale/policy")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content("{\"id\":\"missing-id\",\"sort\":1,\"status\":1,\"num\":2}"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", containsString("scale policy is not existed")));

        verify(scalePolicyService, times(1)).update(any(ScalePolicyDTO.class));
    }
}

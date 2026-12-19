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
import org.apache.shenyu.admin.mapper.ScaleRuleMapper;
import org.apache.shenyu.admin.model.dto.ScaleRuleDTO;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.model.query.ScaleRuleQuery;
import org.apache.shenyu.admin.model.vo.ScaleRuleVO;
import org.apache.shenyu.admin.service.ScaleRuleService;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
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

import java.util.List;

import static org.hamcrest.Matchers.containsString;
import static org.hamcrest.core.Is.is;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * Unit tests for {@link ScaleRlueController}.
 */
@ExtendWith(MockitoExtension.class)
public final class ScaleRlueControllerTest {

    private MockMvc mockMvc;

    @InjectMocks
    private ScaleRlueController scaleRuleController;

    @Mock
    private ScaleRuleService scaleRuleService;

    @Mock
    private ScaleRuleMapper scaleRuleMapper;

    @BeforeEach
    public void setUp() {
        this.mockMvc = MockMvcBuilders.standaloneSetup(scaleRuleController)
                .setControllerAdvice(new ExceptionHandlers(null))
                .build();
    }

    @Test
    public void testSelectAllAndQueryAndDetailRule() throws Exception {
        final ScaleRuleVO vo = new ScaleRuleVO("r-1", "cpu", 0, 1, 1, "10", "80", null, null);
        when(scaleRuleService.selectAll()).thenReturn(List.of(vo));
        mockMvc.perform(MockMvcRequestBuilders.get("/scale/rule/getAllRules"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.data[0].metricName", is("cpu")));

        final CommonPager<ScaleRuleVO> pager = new CommonPager<>(new PageParameter(1, 10), List.of(vo));
        when(scaleRuleService.listByPage(any(ScaleRuleQuery.class))).thenReturn(pager);
        mockMvc.perform(MockMvcRequestBuilders.get("/scale/rule")
                        .param("metricName", "cpu")
                        .param("type", "0")
                        .param("status", "1")
                        .param("currentPage", "1")
                        .param("pageSize", "10"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.data.dataList[0].id", is("r-1")));

        final ArgumentCaptor<ScaleRuleQuery> queryCaptor = ArgumentCaptor.forClass(ScaleRuleQuery.class);
        verify(scaleRuleService).listByPage(queryCaptor.capture());
        assertEquals("cpu", queryCaptor.getValue().getMetricName());
        assertEquals(0, queryCaptor.getValue().getType());
        assertEquals(1, queryCaptor.getValue().getStatus());

        when(scaleRuleService.findById("r-1")).thenReturn(vo).thenReturn(null);
        mockMvc.perform(MockMvcRequestBuilders.get("/scale/rule/{id}", "r-1"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.DETAIL_SUCCESS)));

        mockMvc.perform(MockMvcRequestBuilders.get("/scale/rule/{id}", "r-1"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.DETAIL_FAILED)));
    }

    @Test
    public void testCreateAndUpdateAndDeleteRule() throws Exception {
        final ScaleRuleDTO createDto = new ScaleRuleDTO(null, "cpu", 0, 1, 1, "10", "80");
        when(scaleRuleService.createOrUpdate(any(ScaleRuleDTO.class))).thenReturn(1);
        mockMvc.perform(MockMvcRequestBuilders.post("/scale/rule")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(createDto)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.CREATE_SUCCESS)))
                .andExpect(jsonPath("$.data", is(1)));

        final ScaleRuleDTO invalidDto = new ScaleRuleDTO(null, "", 0, 1, 1, "10", "80");
        mockMvc.perform(MockMvcRequestBuilders.post("/scale/rule")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(invalidDto)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", containsString("Request error! invalid argument")));

        final ScaleRuleDTO missingRule = new ScaleRuleDTO("missing", "cpu", 0, 1, 1, "10", "80");
        when(scaleRuleMapper.existed("missing")).thenReturn(Boolean.FALSE);
        mockMvc.perform(MockMvcRequestBuilders.put("/scale/rule")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(missingRule)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", is("scale rule is not existed")));
        verify(scaleRuleService, never()).createOrUpdate(missingRule);

        final ScaleRuleDTO existingRule = new ScaleRuleDTO("r-1", "cpu", 0, 1, 1, "10", "80");
        when(scaleRuleMapper.existed("r-1")).thenReturn(Boolean.TRUE);
        mockMvc.perform(MockMvcRequestBuilders.put("/scale/rule")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(existingRule)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.UPDATE_SUCCESS)));

        when(scaleRuleService.delete(List.of("r-1", "r-2"))).thenReturn(2);
        mockMvc.perform(MockMvcRequestBuilders.delete("/scale/rule/batch")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(List.of("r-1", "r-2"))))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.data", is(2)));
    }

    @Test
    public void testUpdateRuleIsRejectedForAnIdWhichMatchesNoRow() throws Exception {
        // the statement behind existed() is `SELECT 1 ... limit 1`: without a row it answers null
        final ScaleRuleDTO missingRule = new ScaleRuleDTO("missing", "cpu", 0, 1, 1, "10", "80");
        when(scaleRuleMapper.existed("missing")).thenReturn(null);
        mockMvc.perform(MockMvcRequestBuilders.put("/scale/rule")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(missingRule)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", is("scale rule is not existed")));
        verify(scaleRuleService, never()).createOrUpdate(missingRule);
    }
}

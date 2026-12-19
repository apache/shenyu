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
import org.apache.shenyu.admin.model.dto.FieldDTO;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.model.query.FieldQuery;
import org.apache.shenyu.admin.model.vo.FieldVO;
import org.apache.shenyu.admin.service.FieldService;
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
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * Unit tests for {@link FieldController}.
 */
@ExtendWith(MockitoExtension.class)
public final class FieldControllerTest {

    private MockMvc mockMvc;

    @InjectMocks
    private FieldController fieldController;

    @Mock
    private FieldService fieldService;

    @BeforeEach
    public void setUp() {
        this.mockMvc = MockMvcBuilders.standaloneSetup(fieldController)
                .setControllerAdvice(new ExceptionHandlers(null))
                .build();
    }

    @Test
    public void testCreateOrUpdateSuccessAndValidationRejectsMissingFields() throws Exception {
        final FieldDTO valid = new FieldDTO();
        valid.setModelId("m-1");
        valid.setSelfModelId("sm-1");
        valid.setName("userId");
        valid.setFieldDesc("user identifier");
        valid.setRequired(Boolean.TRUE);
        valid.setExt("{}");
        when(fieldService.createOrUpdate(any(FieldDTO.class))).thenReturn(1);

        mockMvc.perform(MockMvcRequestBuilders.post("/field/insertOrUpdate")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(valid)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.data", is(1)));

        final FieldDTO invalid = new FieldDTO();
        mockMvc.perform(MockMvcRequestBuilders.post("/field/insertOrUpdate")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(invalid)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", containsString("Request error! invalid argument")));
    }

    @Test
    public void testBatchDeleteAndListByPage() throws Exception {
        when(fieldService.deleteBatch(List.of("f-1"))).thenReturn(1);
        mockMvc.perform(MockMvcRequestBuilders.delete("/field/batchDelete")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(List.of("f-1"))))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.DELETE_SUCCESS)))
                .andExpect(jsonPath("$.data", is(1)));

        final FieldVO vo = new FieldVO();
        vo.setId("f-1");
        vo.setName("userId");
        final CommonPager<FieldVO> pager = new CommonPager<>(new PageParameter(2, 5), List.of(vo));
        when(fieldService.listByPage(any(FieldQuery.class))).thenReturn(pager);

        mockMvc.perform(MockMvcRequestBuilders.get("/field/findPageByQuery")
                        .param("name", "userId")
                        .param("fieldDesc", "desc")
                        .param("currentPage", "2")
                        .param("pageSize", "5"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.data.dataList[0].id", is("f-1")));

        final ArgumentCaptor<FieldQuery> captor = ArgumentCaptor.forClass(FieldQuery.class);
        verify(fieldService).listByPage(captor.capture());
        assertEquals("userId", captor.getValue().getName());
        assertEquals("desc", captor.getValue().getFieldDesc());
        assertEquals(2, captor.getValue().getPageParameter().getCurrentPage());
    }

    @Test
    public void testListByPageMissingParamReturnsError() throws Exception {
        mockMvc.perform(MockMvcRequestBuilders.get("/field/findPageByQuery")
                        .param("pageSize", "5"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", is("currentPage parameter is missing")));
        verifyNoInteractions(fieldService);
    }
}

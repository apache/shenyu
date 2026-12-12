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
import org.apache.shenyu.admin.mapper.DetailMapper;
import org.apache.shenyu.admin.model.dto.DetailDTO;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.model.query.DetailQuery;
import org.apache.shenyu.admin.model.vo.DetailVO;
import org.apache.shenyu.admin.service.DetailService;
import org.apache.shenyu.admin.spring.SpringBeanUtils;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.ArgumentCaptor;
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
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * Unit tests for {@link DetailController}.
 */
@ExtendWith(MockitoExtension.class)
public final class DetailControllerTest {

    private MockMvc mockMvc;

    @InjectMocks
    private DetailController detailController;

    @Mock
    private DetailService detailService;

    @Mock
    private DetailMapper detailMapper;

    private ConfigurableApplicationContext applicationContext;

    @BeforeEach
    public void setUp() {
        this.mockMvc = MockMvcBuilders.standaloneSetup(detailController)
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
    public void testCreateOrUpdateAndRejectNonExistentId() throws Exception {
        when(applicationContext.getBean(DetailMapper.class)).thenReturn(detailMapper);
        final DetailDTO dto = new DetailDTO();
        dto.setFieldId("f-1");
        dto.setFieldValue("sample");
        when(detailService.createOrUpdate(any(DetailDTO.class))).thenReturn(1);

        mockMvc.perform(MockMvcRequestBuilders.post("/detail/insertOrUpdate")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(dto)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.data", is(1)));

        final DetailDTO missing = new DetailDTO();
        missing.setId("missing-detail");
        when(detailMapper.existed("missing-detail")).thenReturn(Boolean.FALSE);

        mockMvc.perform(MockMvcRequestBuilders.post("/detail/insertOrUpdate")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(missing)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", containsString("detail is not existed")));
    }

    @Test
    public void testBatchDeleteAndListByPage() throws Exception {
        when(detailService.deleteBatch(List.of("d-1", "d-2"))).thenReturn(2);
        mockMvc.perform(MockMvcRequestBuilders.delete("/detail/batchDelete")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(List.of("d-1", "d-2"))))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.DELETE_SUCCESS)))
                .andExpect(jsonPath("$.data", is(2)));

        final DetailVO vo = new DetailVO();
        vo.setId("d-1");
        vo.setFieldValue("val");
        final CommonPager<DetailVO> pager = new CommonPager<>(new PageParameter(1, 10), List.of(vo));
        when(detailService.listByPage(any(DetailQuery.class))).thenReturn(pager);

        mockMvc.perform(MockMvcRequestBuilders.get("/detail/findPageByQuery")
                        .param("fieldValue", "val")
                        .param("valueDesc", "desc")
                        .param("currentPage", "1")
                        .param("pageSize", "10"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.data.dataList[0].id", is("d-1")));

        final ArgumentCaptor<DetailQuery> captor = ArgumentCaptor.forClass(DetailQuery.class);
        verify(detailService).listByPage(captor.capture());
        assertEquals("val", captor.getValue().getFieldValue());
        assertEquals("desc", captor.getValue().getValueDesc());
    }

    @Test
    public void testListByPageMissingParamReturnsError() throws Exception {
        mockMvc.perform(MockMvcRequestBuilders.get("/detail/findPageByQuery")
                        .param("currentPage", "1"))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", is("pageSize parameter is missing")));
        verifyNoInteractions(detailService);
    }
}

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

import com.github.pagehelper.PageInfo;
import org.apache.shenyu.admin.exception.ExceptionHandlers;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageCondition;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.service.PageService;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.apache.shenyu.common.utils.GsonUtils;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.http.MediaType;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.request.MockMvcRequestBuilders;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;
import org.springframework.web.bind.annotation.RequestMapping;
import org.springframework.web.bind.annotation.RestController;

import java.util.List;

import static org.hamcrest.Matchers.containsString;
import static org.hamcrest.core.Is.is;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.jsonPath;
import static org.springframework.test.web.servlet.result.MockMvcResultMatchers.status;

/**
 * Unit tests for {@link PagedController}.
 */
@ExtendWith(MockitoExtension.class)
public final class PagedControllerTest {

    private MockMvc mockMvc;

    @Mock
    private PageService<String, String> pageService;

    @BeforeEach
    public void setUp() {
        final TestPagedController controller = new TestPagedController(pageService);
        this.mockMvc = MockMvcBuilders.standaloneSetup(controller)
                .setControllerAdvice(new ExceptionHandlers(null))
                .build();
    }

    @Test
    public void testSearchAndSearchAdaptorReturnPagedResults() throws Exception {
        final PageInfo<String> pageInfo = new PageInfo<>(List.of("row-1"));
        when(pageService.searchByPage(any())).thenReturn(pageInfo);

        final PageCondition<String> condition = new PageCondition<>(1, 10, "filter");
        mockMvc.perform(MockMvcRequestBuilders.post("/paged-test/list/search")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(condition)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.QUERY_SUCCESS)))
                .andExpect(jsonPath("$.data.list[0]", is("row-1")));

        final CommonPager<String> pager = new CommonPager<>(new PageParameter(1, 10), List.of("row-2"));
        when(pageService.searchByPageToPager(any())).thenReturn(pager);

        mockMvc.perform(MockMvcRequestBuilders.post("/paged-test/list/search/adaptor")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(condition)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.SUCCESSFUL)))
                .andExpect(jsonPath("$.message", is(ShenyuResultMessage.QUERY_SUCCESS)))
                .andExpect(jsonPath("$.data.dataList[0]", is("row-2")));
    }

    @Test
    public void testSearchRejectsInvalidPageBounds() throws Exception {
        final PageCondition<String> tooSmall = new PageCondition<>(1, 0, "filter");
        mockMvc.perform(MockMvcRequestBuilders.post("/paged-test/list/search")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(tooSmall)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", containsString("size min support is 1")));

        final PageCondition<String> tooLarge = new PageCondition<>(1, 1001, "filter");
        mockMvc.perform(MockMvcRequestBuilders.post("/paged-test/list/search/adaptor")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(tooLarge)))
                .andExpect(status().isOk())
                .andExpect(jsonPath("$.code", is(CommonErrorCode.ERROR)))
                .andExpect(jsonPath("$.message", containsString("size max support is 1000")));

        verifyNoInteractions(pageService);
    }

    @RestController
    @RequestMapping("/paged-test")
    private static final class TestPagedController implements PagedController<String, String> {

        private final PageService<String, String> service;

        private TestPagedController(final PageService<String, String> service) {
            this.service = service;
        }

        @Override
        public PageService<String, String> pageService() {
            return service;
        }
    }
}

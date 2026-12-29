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

import com.jayway.jsonpath.JsonPath;
import jakarta.annotation.Resource;
import org.apache.shenyu.admin.AbstractSpringIntegrationTest;
import org.apache.shenyu.admin.spring.SpringBeanUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shiro.web.servlet.AbstractShiroFilter;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.http.MediaType;
import org.springframework.jdbc.core.JdbcTemplate;
import org.springframework.test.web.servlet.MockMvc;
import org.springframework.test.web.servlet.MvcResult;
import org.springframework.test.web.servlet.request.MockMvcRequestBuilders;
import org.springframework.test.web.servlet.setup.MockMvcBuilders;
import org.springframework.web.context.WebApplicationContext;

import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.Map;
import java.util.UUID;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Batch deletion of selectors through the admin API, on the statements which run behind it.
 */
public final class SelectorBatchDeleteIntegrationTest extends AbstractSpringIntegrationTest {

    private static final String PASSWORD = "123456";

    @Resource
    private WebApplicationContext context;

    @Resource
    private JdbcTemplate jdbcTemplate;

    private MockMvc mockMvc;

    private String token;

    @BeforeEach
    public void setUp() throws Exception {
        // unit tests replace this shared holder with a mock context, and a cached application context does not set it again
        SpringBeanUtils.getInstance().setApplicationContext(context);
        mockMvc = MockMvcBuilders.webAppContextSetup(context)
                .addFilters(context.getBean(AbstractShiroFilter.class))
                .build();
        final String body = mockMvc.perform(MockMvcRequestBuilders.post("/platform/login")
                        .contentType(MediaType.APPLICATION_JSON)
                        .content("{\"userName\":\"admin\",\"password\":\"" + PASSWORD + "\"}"))
                .andReturn().getResponse().getContentAsString();
        token = JsonPath.read(body, "$.data.token");
    }

    @Test
    public void testIdsWhichMatchNoSelectorDeleteNothing() throws Exception {
        final String response = delete("no-such-selector", "neither-does-this-one");

        assertEquals(CommonErrorCode.SUCCESSFUL, code(response));
        assertEquals(0, data(response));
    }

    @Test
    public void testAnEmptyBatchDeletesNothing() throws Exception {
        final String response = delete();

        assertEquals(CommonErrorCode.SUCCESSFUL, code(response));
        assertEquals(0, data(response));
    }

    @Test
    public void testTheSelectorsWhichExistAreDeletedNextToTheOthers() throws Exception {
        final String selectorId = createSelector();

        final String response = delete(selectorId, "no-such-selector");

        assertEquals(CommonErrorCode.SUCCESSFUL, code(response));
        assertEquals(1, data(response));
        // the selector is gone now, so a repeated request meets ids which match no selector
        final String repeated = delete(selectorId);
        assertEquals(CommonErrorCode.SUCCESSFUL, code(repeated));
        assertEquals(0, data(repeated));
    }

    private String delete(final String... ids) throws Exception {
        final Map<String, Object> body = Map.of("ids", Arrays.asList(ids),
                "namespaceId", Constants.SYS_DEFAULT_NAMESPACE_ID);
        final MvcResult result = mockMvc.perform(MockMvcRequestBuilders.delete("/selector/batch")
                        .header(Constants.X_ACCESS_TOKEN, token)
                        .contentType(MediaType.APPLICATION_JSON)
                        .content(GsonUtils.getInstance().toJson(body)))
                .andReturn();
        return result.getResponse().getContentAsString(StandardCharsets.UTF_8);
    }

    private String createSelector() throws Exception {
        final String pluginId = jdbcTemplate.queryForObject("SELECT id FROM plugin WHERE name = 'divide'", String.class);
        final MvcResult result = mockMvc.perform(MockMvcRequestBuilders.post("/selector")
                        .header(Constants.X_ACCESS_TOKEN, token)
                        .contentType(MediaType.APPLICATION_JSON)
                        .content("{\"pluginId\":\"" + pluginId + "\",\"name\":\"batch-delete-" + UUID.randomUUID() + "\",\"type\":0,"
                                + "\"matchMode\":0,\"sort\":1,\"enabled\":true,\"logged\":true,\"continued\":true,"
                                + "\"matchRestful\":false,\"handle\":\"\",\"namespaceId\":\"" + Constants.SYS_DEFAULT_NAMESPACE_ID + "\"}"))
                .andReturn();
        return JsonPath.read(result.getResponse().getContentAsString(StandardCharsets.UTF_8), "$.data");
    }

    private static int code(final String response) {
        return ((Number) JsonPath.read(response, "$.code")).intValue();
    }

    private static int data(final String response) {
        return ((Number) JsonPath.read(response, "$.data")).intValue();
    }
}

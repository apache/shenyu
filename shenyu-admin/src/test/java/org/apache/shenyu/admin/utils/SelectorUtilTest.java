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

package org.apache.shenyu.admin.utils;

import org.apache.shenyu.admin.model.dto.SelectorConditionDTO;
import org.apache.shenyu.admin.model.dto.SelectorDTO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.convert.selector.DivideUpstream;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

import java.util.List;

/**
 * Test case for {@link SelectorUtil}.
 */
public class SelectorUtilTest {

    @Test
    public void testBuildDivideUpstreamWithDividePluginAndValidHandle() {
        // Test case: plugin is divide and handle is not blank - should parse JSON
        SelectorDO selectorDO = new SelectorDO();
        String jsonHandle = "[{\"upstreamHost\":\"localhost\",\"protocol\":\"http\",\"upstreamUrl\":\"http://localhost:8080\",\"weight\":50,\"warmup\":100}]";
        selectorDO.setHandle(jsonHandle);

        List<DivideUpstream> result = SelectorUtil.buildDivideUpstream(selectorDO, PluginEnum.DIVIDE.getName());

        Assertions.assertNotNull(result);
        Assertions.assertEquals(1, result.size());
        Assertions.assertEquals("localhost", result.get(0).getUpstreamHost());
        Assertions.assertEquals("http", result.get(0).getProtocol());
        Assertions.assertEquals("http://localhost:8080", result.get(0).getUpstreamUrl());
        Assertions.assertEquals(50, result.get(0).getWeight());
        Assertions.assertEquals(100, result.get(0).getWarmup());
    }

    @Test
    public void testBuildDivideUpstreamWithDividePluginAndEmptyHandle() {
        // Test case: plugin is divide but handle is empty - should return empty list
        SelectorDO selectorDO = new SelectorDO();
        selectorDO.setHandle("");

        List<DivideUpstream> result = SelectorUtil.buildDivideUpstream(selectorDO, PluginEnum.DIVIDE.getName());

        Assertions.assertNotNull(result);
        Assertions.assertTrue(result.isEmpty());
    }

    @Test
    public void testBuildDivideUpstreamWithDividePluginAndNullHandle() {
        // Test case: plugin is divide but handle is null - should return empty list
        SelectorDO selectorDO = new SelectorDO();
        selectorDO.setHandle(null);

        List<DivideUpstream> result = SelectorUtil.buildDivideUpstream(selectorDO, PluginEnum.DIVIDE.getName());

        Assertions.assertNotNull(result);
        Assertions.assertTrue(result.isEmpty());
    }

    @Test
    public void testBuildDivideUpstreamWithNonDividePlugin() {
        // Test case: plugin is not divide - should return empty list
        SelectorDO selectorDO = new SelectorDO();
        selectorDO.setHandle("[{\"upstreamHost\":\"localhost\"}]");

        List<DivideUpstream> result = SelectorUtil.buildDivideUpstream(selectorDO, "other-plugin");

        Assertions.assertNotNull(result);
        Assertions.assertTrue(result.isEmpty());
    }

    @Test
    public void testBuildDivideUpstreamWithNullSelectorDO() {
        // Test case: selectorDO is null - should throw NullPointerException
        Assertions.assertThrows(NullPointerException.class,
                () -> SelectorUtil.buildDivideUpstream(null, PluginEnum.DIVIDE.getName()));
    }

    @Test
    public void testBuildDivideUpstreamWithNullPluginName() {
        // Test case: pluginName is null - should return empty list
        SelectorDO selectorDO = new SelectorDO();
        selectorDO.setHandle("[{\"upstreamHost\":\"localhost\"}]");

        List<DivideUpstream> result = SelectorUtil.buildDivideUpstream(selectorDO, null);

        Assertions.assertNotNull(result);
        Assertions.assertTrue(result.isEmpty());
    }

    @Test
    public void testBuildDivideUpstreamWithMultipleUpstreams() {
        // Test case: multiple upstreams in JSON
        SelectorDO selectorDO = new SelectorDO();
        String jsonHandle = "[{\"upstreamHost\":\"host1\",\"protocol\":\"http\",\"upstreamUrl\":\"http://host1:8080\",\"weight\":30,\"warmup\":50},"
                          + "{\"upstreamHost\":\"host2\",\"protocol\":\"http\",\"upstreamUrl\":\"http://host2:8080\",\"weight\":70,\"warmup\":75}]";
        selectorDO.setHandle(jsonHandle);

        List<DivideUpstream> result = SelectorUtil.buildDivideUpstream(selectorDO, PluginEnum.DIVIDE.getName());

        Assertions.assertNotNull(result);
        Assertions.assertEquals(2, result.size());
        Assertions.assertEquals("host1", result.get(0).getUpstreamHost());
        Assertions.assertEquals("host2", result.get(1).getUpstreamHost());
    }

    @Test
    public void testBuildSelectorDTO() {
        // Test normal case
        String contextPath = "/test";
        String pluginId = "test-plugin-id";

        SelectorDTO result = SelectorUtil.buildSelectorDTO(contextPath, pluginId);

        Assertions.assertNotNull(result);
        Assertions.assertEquals(contextPath, result.getName());
        Assertions.assertEquals(pluginId, result.getPluginId());
        Assertions.assertEquals(Long.valueOf(SelectorTypeEnum.CUSTOM_FLOW.getCode()), Long.valueOf(result.getType()));
        Assertions.assertEquals(Long.valueOf(MatchModeEnum.AND.getCode()), Long.valueOf(result.getMatchMode()));
        Assertions.assertTrue(result.getEnabled());
        Assertions.assertTrue(result.getLogged());
        Assertions.assertTrue(result.getContinued());
        Assertions.assertFalse(result.getMatchRestful());
        Assertions.assertEquals(Long.valueOf(1), Long.valueOf(result.getSort()));

        // Check selector conditions
        Assertions.assertNotNull(result.getSelectorConditions());
        Assertions.assertEquals(1, result.getSelectorConditions().size());
        SelectorConditionDTO condition = result.getSelectorConditions().get(0);
        Assertions.assertEquals(ParamTypeEnum.URI.getName(), condition.getParamType());
        Assertions.assertEquals("/", condition.getParamName());
        Assertions.assertEquals(OperatorEnum.STARTS_WITH.getAlias(), condition.getOperator());
        Assertions.assertEquals(contextPath + Constants.PATH_SEPARATOR, condition.getParamValue());
    }

    @Test
    public void testBuildSelectorDTOWithNullInputs() {
        // Test with null inputs
        SelectorDTO result = SelectorUtil.buildSelectorDTO(null, null);

        Assertions.assertNotNull(result);
        Assertions.assertNull(result.getName());
        Assertions.assertNull(result.getPluginId());
        Assertions.assertNotNull(result.getSelectorConditions());
    }

    @Test
    public void testBuildSelectorDTOWithEmptyInputs() {
        // Test with empty inputs
        SelectorDTO result = SelectorUtil.buildSelectorDTO("", "");

        Assertions.assertNotNull(result);
        Assertions.assertEquals("", result.getName());
        Assertions.assertEquals("", result.getPluginId());
        Assertions.assertNotNull(result.getSelectorConditions());
        Assertions.assertEquals(1, result.getSelectorConditions().size());
        Assertions.assertEquals(Constants.PATH_SEPARATOR, result.getSelectorConditions().get(0).getParamValue());
    }

    @Test
    public void testBuildDefaultSelectorDTO() {
        // Test normal case
        String name = "test-selector";

        SelectorDTO result = SelectorUtil.buildDefaultSelectorDTO(name);

        Assertions.assertNotNull(result);
        Assertions.assertEquals(name, result.getName());
        Assertions.assertEquals(Long.valueOf(SelectorTypeEnum.CUSTOM_FLOW.getCode()), Long.valueOf(result.getType()));
        Assertions.assertEquals(Long.valueOf(MatchModeEnum.AND.getCode()), Long.valueOf(result.getMatchMode()));
        Assertions.assertTrue(result.getEnabled());
        Assertions.assertTrue(result.getLogged());
        Assertions.assertTrue(result.getContinued());
        Assertions.assertFalse(result.getMatchRestful());
        Assertions.assertEquals(Long.valueOf(1), Long.valueOf(result.getSort()));
    }

    @Test
    public void testBuildDefaultSelectorDTOWithNullName() {
        // Test with null name
        SelectorDTO result = SelectorUtil.buildDefaultSelectorDTO(null);

        Assertions.assertNotNull(result);
        Assertions.assertNull(result.getName());
        Assertions.assertEquals(Long.valueOf(SelectorTypeEnum.CUSTOM_FLOW.getCode()), Long.valueOf(result.getType()));
        Assertions.assertEquals(Long.valueOf(MatchModeEnum.AND.getCode()), Long.valueOf(result.getMatchMode()));
        Assertions.assertTrue(result.getEnabled());
        Assertions.assertTrue(result.getLogged());
        Assertions.assertTrue(result.getContinued());
        Assertions.assertFalse(result.getMatchRestful());
        Assertions.assertEquals(Long.valueOf(1), Long.valueOf(result.getSort()));
    }

    @Test
    public void testBuildDefaultSelectorDTOWithEmptyName() {
        // Test with empty name
        SelectorDTO result = SelectorUtil.buildDefaultSelectorDTO("");

        Assertions.assertNotNull(result);
        Assertions.assertEquals("", result.getName());
        Assertions.assertEquals(Long.valueOf(SelectorTypeEnum.CUSTOM_FLOW.getCode()), Long.valueOf(result.getType()));
        Assertions.assertEquals(Long.valueOf(MatchModeEnum.AND.getCode()), Long.valueOf(result.getMatchMode()));
        Assertions.assertTrue(result.getEnabled());
        Assertions.assertTrue(result.getLogged());
        Assertions.assertTrue(result.getContinued());
        Assertions.assertFalse(result.getMatchRestful());
        Assertions.assertEquals(Long.valueOf(1), Long.valueOf(result.getSort()));
    }

    @Test
    public void testBuildDefaultSelectorConditionDTO() {
        // Test normal case
        String contextPath = "/test";

        List<SelectorConditionDTO> result = SelectorUtil.buildDefaultSelectorConditionDTO(contextPath);

        Assertions.assertNotNull(result);
        Assertions.assertEquals(1, result.size());
        SelectorConditionDTO condition = result.get(0);
        Assertions.assertEquals(ParamTypeEnum.URI.getName(), condition.getParamType());
        Assertions.assertEquals("/", condition.getParamName());
        Assertions.assertEquals(OperatorEnum.STARTS_WITH.getAlias(), condition.getOperator());
        Assertions.assertEquals(contextPath + Constants.PATH_SEPARATOR, condition.getParamValue());
    }

    @Test
    public void testBuildDefaultSelectorConditionDTOWithNullContextPath() {
        // Test with null context path - will concatenate with PATH_SEPARATOR
        List<SelectorConditionDTO> result = SelectorUtil.buildDefaultSelectorConditionDTO(null);

        Assertions.assertNotNull(result);
        Assertions.assertEquals(1, result.size());
        SelectorConditionDTO condition = result.get(0);
        Assertions.assertEquals(ParamTypeEnum.URI.getName(), condition.getParamType());
        Assertions.assertEquals("/", condition.getParamName());
        Assertions.assertEquals(OperatorEnum.STARTS_WITH.getAlias(), condition.getOperator());
        // null + PATH_SEPARATOR results in "null/"
        Assertions.assertEquals("null" + Constants.PATH_SEPARATOR, condition.getParamValue());
    }

    @Test
    public void testBuildDefaultSelectorConditionDTOWithEmptyContextPath() {
        // Test with empty context path
        List<SelectorConditionDTO> result = SelectorUtil.buildDefaultSelectorConditionDTO("");

        Assertions.assertNotNull(result);
        Assertions.assertEquals(1, result.size());
        SelectorConditionDTO condition = result.get(0);
        Assertions.assertEquals(ParamTypeEnum.URI.getName(), condition.getParamType());
        Assertions.assertEquals("/", condition.getParamName());
        Assertions.assertEquals(OperatorEnum.STARTS_WITH.getAlias(), condition.getOperator());
        Assertions.assertEquals(Constants.PATH_SEPARATOR, condition.getParamValue());
    }

    @Test
    public void testBuildDivideUpstreamWithInvalidJson() {
        // Test case: plugin is divide but handle contains invalid JSON - should throw exception
        SelectorDO selectorDO = new SelectorDO();
        selectorDO.setHandle("invalid json");

        Assertions.assertThrows(RuntimeException.class,
                () -> SelectorUtil.buildDivideUpstream(selectorDO, PluginEnum.DIVIDE.getName()));
    }
}





































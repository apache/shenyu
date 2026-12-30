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

package org.apache.shenyu.admin.service;

import com.jayway.jsonpath.JsonPath;
import jakarta.annotation.Resource;
import org.apache.shenyu.admin.AbstractSpringIntegrationTest;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.utils.ZipUtil;
import org.apache.shenyu.common.constant.ExportImportConstants;
import org.junit.jupiter.api.Test;
import org.springframework.transaction.annotation.Transactional;

import java.util.List;
import java.util.Map;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * Exercises global configuration archives through the real H2 condition mappers.
 */
@Transactional
public class GlobalMatchingConditionImportTest extends AbstractSpringIntegrationTest {

    @Resource
    private ConfigsService configsService;

    @Resource
    private PluginMapper pluginMapper;

    @Test
    void testGlobalImportPreservesConditionsOnReExport() {
        String selectors = """
                [{"id":"legacy-selector","name":"legacy-selector","pluginId":"%s","type":1,"matchMode":0,
                  "namespaceId":"test-namespace","sort":1,"enabled":true,"logged":false,"continued":true,"matchRestful":false,"handle":"[]",
                  "selectorConditions":[{"paramType":"header","operator":"=","paramName":"X-Tenant","paramValue":""}]}]
                """.formatted(pluginMapper.selectByName("divide").getId());
        String rules = """
                [{"id":"legacy-rule","name":"legacy-rule","selectorId":"legacy-selector","matchMode":0,
                  "namespaceId":"test-namespace","sort":1,"enabled":true,"logged":false,"matchRestful":false,"handle":"{}",
                  "ruleConditions":[{"paramType":"customSource","operator":"customOperator","paramName":"","paramValue":"North West"}]}]
                """;
        byte[] archive = ZipUtil.zip(List.of(new ZipUtil.ZipItem(ExportImportConstants.SELECTOR_JSON, selectors),
                new ZipUtil.ZipItem(ExportImportConstants.RULE_JSON, rules)));

        Map<?, ?> counts = (Map<?, ?>) configsService.configsImport(archive).getData();
        assertEquals(1, counts.get(ExportImportConstants.SELECTOR_IMPORT_SUCCESS_COUNT));
        assertEquals(1, counts.get(ExportImportConstants.RULE_IMPORT_SUCCESS_COUNT));

        byte[] exported = (byte[]) configsService.configsExport().getData();
        Map<String, String> files = ZipUtil.unzip(exported).getZipItemList().stream()
                .collect(Collectors.toMap(ZipUtil.ZipItem::getItemName, ZipUtil.ZipItem::getItemData));
        List<Map<String, String>> selectorConditions = JsonPath.read(files.get(ExportImportConstants.SELECTOR_JSON),
                "$[?(@.id == 'legacy-selector')].selectorConditions[*]");
        assertEquals(1, selectorConditions.size());
        assertEquals("header", selectorConditions.get(0).get("paramType"));
        assertEquals("=", selectorConditions.get(0).get("operator"));
        assertEquals("X-Tenant", selectorConditions.get(0).get("paramName"));
        assertEquals("", selectorConditions.get(0).get("paramValue"));

        List<Map<String, String>> ruleConditions = JsonPath.read(files.get(ExportImportConstants.RULE_JSON),
                "$[?(@.id == 'legacy-rule' && @.selectorId == 'legacy-selector')].ruleConditions[*]");
        assertEquals(1, ruleConditions.size());
        assertEquals("customSource", ruleConditions.get(0).get("paramType"));
        assertEquals("customOperator", ruleConditions.get(0).get("operator"));
        assertEquals("", ruleConditions.get(0).get("paramName"));
        assertEquals("North West", ruleConditions.get(0).get("paramValue"));
    }
}

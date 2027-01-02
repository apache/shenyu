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

package org.apache.shenyu.integrated.test.rewrite;

import okhttp3.RequestBody;
import okhttp3.Response;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.convert.rule.RewriteHandle;
import org.apache.shenyu.common.dto.convert.rule.WafHandle;
import org.apache.shenyu.common.dto.convert.rule.impl.ContextMappingRuleHandle;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.enums.WafEnum;
import org.apache.shenyu.common.utils.JsonUtils;
import org.apache.shenyu.integratedtest.common.AbstractPluginDataInit;
import org.apache.shenyu.integratedtest.common.helper.HttpHelper;
import org.apache.shenyu.web.controller.LocalPluginController.RuleLocalData;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.is;
import static org.junit.jupiter.api.Assertions.assertEquals;

/**
 * The integrated test for rewrite plugin rechecking the rewritten uri with waf plugin.
 */
public final class RewriteWafPluginTest extends AbstractPluginDataInit {

    private static final String CONTEXT_PATH = "/http";

    private static final String DEFAULT_CONTEXT_PATH_RULE_HANDLE = "{\"contextPath\":\"/http\"}";

    private static final String REWRITE_SOURCE = "/http/test/waf/pass";

    private static final String REWRITE_TARGET = "/http/test/waf/deny";

    private static final String REWRITE_URI = "/test/waf/deny";

    @BeforeAll
    public static void setup() throws IOException {
        String pluginResult = initPlugin(PluginEnum.CONTEXT_PATH.getName(), "");
        assertThat(pluginResult, is("success"));
        String selectorAndRulesResult = initSelectorAndRules(PluginEnum.CONTEXT_PATH.getName(), "",
                buildContextPathSelectorConditionList(), buildContextPathRuleLocalDataList());
        assertThat(selectorAndRulesResult, is("success"));

        pluginResult = initPlugin(PluginEnum.WAF.getName(), "{\"model\":\"black\"}");
        assertThat(pluginResult, is("success"));
        selectorAndRulesResult = initSelectorAndRules(PluginEnum.WAF.getName(), "",
                buildWafSelectorConditionList(), buildWafRuleLocalDataList());
        assertThat(selectorAndRulesResult, is("success"));

        pluginResult = initPlugin(PluginEnum.REWRITE.getName(), "");
        assertThat(pluginResult, is("success"));
        selectorAndRulesResult = initSelectorAndRules(PluginEnum.REWRITE.getName(), "",
                buildRewriteSelectorConditionList(), buildRewriteRuleLocalDataList());
        assertThat(selectorAndRulesResult, is("success"));
    }

    @Test
    public void testRewriteToWafDeniedPath() throws IOException {
        // the source uri passes the waf allow rule, but the rewritten uri hits the waf reject rule,
        // so the gateway answers 403 instead of committing the rewrite and proxying upstream
        try (Response response = HttpHelper.INSTANCE.postGatewayForResponse(REWRITE_SOURCE,
                RequestBody.create("{}", HttpHelper.JSON))) {
            assertEquals(403, response.code());
        }
    }

    @AfterAll
    public static void clean() throws IOException {
        cleanPluginData(PluginEnum.CONTEXT_PATH.getName());
        cleanPluginData(PluginEnum.REWRITE.getName());
        cleanPluginData(PluginEnum.WAF.getName());
        restoreDefaultContextPathConfiguration();
    }

    private static void restoreDefaultContextPathConfiguration() throws IOException {
        String pluginResult = initPlugin(PluginEnum.CONTEXT_PATH.getName(), "");
        assertThat(pluginResult, is("success"));
        final RuleLocalData ruleLocalData = new RuleLocalData();
        ruleLocalData.setRuleHandler(DEFAULT_CONTEXT_PATH_RULE_HANDLE);
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.MATCH.getAlias());
        conditionData.setParamValue("/http/**");
        ruleLocalData.setConditionDataList(Collections.singletonList(conditionData));
        String selectorAndRulesResult = initSelectorAndRules(PluginEnum.CONTEXT_PATH.getName(), "",
                buildDefaultContextPathSelectorConditionList(), Collections.singletonList(ruleLocalData));
        assertThat(selectorAndRulesResult, is("success"));
    }

    private static List<ConditionData> buildDefaultContextPathSelectorConditionList() {
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.MATCH.getAlias());
        conditionData.setParamValue("/http/**");
        return Collections.singletonList(conditionData);
    }

    private static List<ConditionData> buildContextPathSelectorConditionList() {
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.EQ.getAlias());
        conditionData.setParamValue(REWRITE_SOURCE);
        return Collections.singletonList(conditionData);
    }

    private static List<RuleLocalData> buildContextPathRuleLocalDataList() {
        final RuleLocalData ruleLocalData = new RuleLocalData();
        ContextMappingRuleHandle contextMappingRuleHandle = new ContextMappingRuleHandle();
        contextMappingRuleHandle.setContextPath(CONTEXT_PATH);
        contextMappingRuleHandle.setRewriteContextPath(CONTEXT_PATH);
        contextMappingRuleHandle.setPercentage(100);
        ruleLocalData.setRuleHandler(JsonUtils.toJson(contextMappingRuleHandle));
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.EQ.getAlias());
        conditionData.setParamValue(REWRITE_SOURCE);
        ruleLocalData.setConditionDataList(Collections.singletonList(conditionData));
        return Collections.singletonList(ruleLocalData);
    }

    private static List<ConditionData> buildWafSelectorConditionList() {
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.MATCH.getAlias());
        conditionData.setParamValue("/http/test/waf/**");
        return Collections.singletonList(conditionData);
    }

    private static List<RuleLocalData> buildWafRuleLocalDataList() {
        List<RuleLocalData> ruleLocalDataList = new ArrayList<>();
        ruleLocalDataList.add(buildWafRuleLocalData(WafEnum.ALLOW.getName(), "200", REWRITE_SOURCE));
        ruleLocalDataList.add(buildWafRuleLocalData(WafEnum.REJECT.getName(), "403", REWRITE_TARGET));
        return ruleLocalDataList;
    }

    private static RuleLocalData buildWafRuleLocalData(final String permission, final String statusCode, final String paramValue) {
        final RuleLocalData ruleLocalData = new RuleLocalData();
        WafHandle wafHandle = new WafHandle();
        wafHandle.setPermission(permission);
        wafHandle.setStatusCode(statusCode);
        ruleLocalData.setRuleHandler(JsonUtils.toJson(wafHandle));
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.EQ.getAlias());
        conditionData.setParamValue(paramValue);
        ruleLocalData.setConditionDataList(Collections.singletonList(conditionData));
        return ruleLocalData;
    }

    private static List<ConditionData> buildRewriteSelectorConditionList() {
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.MATCH.getAlias());
        conditionData.setParamValue("/http/test/**");
        return Collections.singletonList(conditionData);
    }

    private static List<RuleLocalData> buildRewriteRuleLocalDataList() {
        final RuleLocalData ruleLocalData = new RuleLocalData();
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.EQ.getAlias());
        conditionData.setParamValue(REWRITE_SOURCE);
        ruleLocalData.setConditionDataList(Collections.singletonList(conditionData));

        RewriteHandle rewriteHandle = new RewriteHandle();
        rewriteHandle.setRegex(REWRITE_SOURCE);
        rewriteHandle.setReplace(REWRITE_URI);
        rewriteHandle.setPercentage(100);
        ruleLocalData.setRuleHandler(JsonUtils.toJson(rewriteHandle));
        return Collections.singletonList(ruleLocalData);
    }
}

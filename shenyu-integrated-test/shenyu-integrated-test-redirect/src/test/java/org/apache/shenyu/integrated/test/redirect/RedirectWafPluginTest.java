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

package org.apache.shenyu.integrated.test.redirect;

import okhttp3.Response;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.convert.rule.RedirectHandle;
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
 * The integrated test for post-WAF rechecking the effective URI before a Redirect dispatcher redispatches.
 * The context-path plugin rewrites the effective path with {@code addPrefix}, so the request URI that the
 * first WAF pass allows differs from the path that postRedirectWaf rechecks after Redirect stashes a root-path handle.
 */
public final class RedirectWafPluginTest extends AbstractPluginDataInit {

    private static final String CONTEXT_PATH = "/http";

    private static final String ADD_PREFIX = "/v2";

    private static final String DEFAULT_CONTEXT_PATH_RULE_HANDLE = "{\"contextPath\":\"/http\"}";

    private static final String REDIRECT_SOURCE = "/http/test/waf/redirect";

    private static final String EFFECTIVE_PATH = "/http/v2/test/waf/redirect";

    private static final String REDIRECT_URI = Constants.URI_ROOT_PATH_PREFIX + "actuator/health";

    @BeforeAll
    public static void setup() throws IOException {
        String pluginResult = initPlugin(PluginEnum.CONTEXT_PATH.getName(), "");
        assertThat(pluginResult, is("success"));
        // sort 0 outranks the context-path selector that admin auto-registers for /http (sort 1),
        // otherwise the default rule without addPrefix wins and the effective path never diverges.
        String selectorAndRulesResult = initSelectorAndRules(PluginEnum.CONTEXT_PATH.getName(), "", 0,
                buildContextPathSelectorConditionList(), buildContextPathRuleLocalDataList());
        assertThat(selectorAndRulesResult, is("success"));

        pluginResult = initPlugin(PluginEnum.WAF.getName(), "{\"model\":\"black\"}");
        assertThat(pluginResult, is("success"));
        selectorAndRulesResult = initSelectorAndRules(PluginEnum.WAF.getName(), "",
                buildWafSelectorConditionList(), buildWafRuleLocalDataList());
        assertThat(selectorAndRulesResult, is("success"));

        pluginResult = initPlugin(PluginEnum.REDIRECT.getName(), "");
        assertThat(pluginResult, is("success"));
        selectorAndRulesResult = initSelectorAndRules(PluginEnum.REDIRECT.getName(), "",
                buildRedirectSelectorConditionList(), buildRedirectRuleLocalDataList());
        assertThat(selectorAndRulesResult, is("success"));
    }

    @Test
    public void testRedirectToWafRejectedPath() throws IOException {
        // The source URI passes the normal WAF allow rule and the context-path addPrefix turns the
        // effective URI into the WAF rejected path. Redirect matches the effective URI and stashes a
        // root-path handle, but postRedirectWaf rejects the effective URI before redirectDispatcher can
        // redispatch the target, so the gateway answers 403 instead of 200.
        try (Response response = HttpHelper.INSTANCE.getResponseFromGateway(REDIRECT_SOURCE, null)) {
            assertEquals(403, response.code());
        }
    }

    @AfterAll
    public static void clean() throws IOException {
        cleanPluginData(PluginEnum.CONTEXT_PATH.getName());
        cleanPluginData(PluginEnum.REDIRECT.getName());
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
        conditionData.setParamValue(REDIRECT_SOURCE);
        return Collections.singletonList(conditionData);
    }

    private static List<RuleLocalData> buildContextPathRuleLocalDataList() {
        final RuleLocalData ruleLocalData = new RuleLocalData();
        ContextMappingRuleHandle contextMappingRuleHandle = new ContextMappingRuleHandle();
        contextMappingRuleHandle.setContextPath(CONTEXT_PATH);
        contextMappingRuleHandle.setAddPrefix(ADD_PREFIX);
        contextMappingRuleHandle.setPercentage(100);
        ruleLocalData.setRuleHandler(JsonUtils.toJson(contextMappingRuleHandle));
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.EQ.getAlias());
        conditionData.setParamValue(REDIRECT_SOURCE);
        ruleLocalData.setConditionDataList(Collections.singletonList(conditionData));
        return Collections.singletonList(ruleLocalData);
    }

    private static List<ConditionData> buildWafSelectorConditionList() {
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.MATCH.getAlias());
        conditionData.setParamValue("/http/**");
        return Collections.singletonList(conditionData);
    }

    private static List<RuleLocalData> buildWafRuleLocalDataList() {
        List<RuleLocalData> ruleLocalDataList = new ArrayList<>();
        ruleLocalDataList.add(buildWafRuleLocalData(WafEnum.ALLOW.getName(), "200", REDIRECT_SOURCE));
        ruleLocalDataList.add(buildWafRuleLocalData(WafEnum.REJECT.getName(), "403", EFFECTIVE_PATH));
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

    private static List<ConditionData> buildRedirectSelectorConditionList() {
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.EQ.getAlias());
        conditionData.setParamValue(EFFECTIVE_PATH);
        return Collections.singletonList(conditionData);
    }

    private static List<RuleLocalData> buildRedirectRuleLocalDataList() {
        final RuleLocalData ruleLocalData = new RuleLocalData();
        RedirectHandle redirectHandle = new RedirectHandle();
        redirectHandle.setRedirectURI(REDIRECT_URI);
        ruleLocalData.setRuleHandler(JsonUtils.toJson(redirectHandle));
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType(ParamTypeEnum.URI.getName());
        conditionData.setOperator(OperatorEnum.EQ.getAlias());
        conditionData.setParamValue(EFFECTIVE_PATH);
        ruleLocalData.setConditionDataList(Collections.singletonList(conditionData));
        return Collections.singletonList(ruleLocalData);
    }
}

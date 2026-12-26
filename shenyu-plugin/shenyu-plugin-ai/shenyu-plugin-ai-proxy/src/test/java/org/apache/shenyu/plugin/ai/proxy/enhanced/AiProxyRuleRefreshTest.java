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

package org.apache.shenyu.plugin.ai.proxy.enhanced;

import org.apache.shenyu.common.config.ShenyuConfig.RuleMatchCache;
import org.apache.shenyu.common.config.ShenyuConfig.SelectorMatchCache;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.plugin.ai.proxy.enhanced.handler.AiProxyPluginHandler;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonPluginDataSubscriber;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

class AiProxyRuleRefreshTest {

    @ParameterizedTest
    @ValueSource(strings = {"delete", "refresh", "reuse"})
    void deletedRuleCannotLeaveAPublishedModel(final String operation) {
        AiProxyPluginHandler handler = new AiProxyPluginHandler();
        CommonPluginDataSubscriber subscriber = new CommonPluginDataSubscriber(List.of(handler), new SelectorMatchCache(), new RuleMatchCache());
        RuleData rule = new RuleData();
        rule.setId("rule-a");
        rule.setSelectorId("selector-a");
        rule.setPluginName(handler.pluginNamed());
        rule.setEnabled(true);
        rule.setSort(1);
        rule.setHandle("{\"generationOverrides\":{\"model\":\"retired-model\"}}");
        try {
            subscriber.onRuleSubscribe(rule);
            assertEquals("retired-model", handler.getRuleOverrides("selector-a", "rule-a").model());
            assertEquals(1, BaseDataCache.getInstance().obtainRuleData("selector-a").size());
            if ("delete".equals(operation)) {
                subscriber.unRuleSubscribe(rule);
            } else {
                subscriber.refreshRuleDataAll();
                subscriber.onRuleRefresh(List.of());
            }
            assertNull(BaseDataCache.getInstance().obtainRuleData("selector-a"));
            if ("reuse".equals(operation)) {
                rule.setHandle("legacy text");
                subscriber.onRuleSubscribe(rule);
                assertEquals(1, BaseDataCache.getInstance().obtainRuleData("selector-a").size());
            }
            assertTrue(handler.getRuleOverrides("selector-a", "rule-a").specified().isEmpty(), operation + " retained a retired model");
        } finally {
            subscriber.unRuleSubscribe(rule);
        }
    }
}

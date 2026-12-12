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

package org.apache.shenyu.plugin.resilience4j.build;

import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.convert.rule.Resilience4JHandle;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.resilience4j.conf.Resilience4JConf;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/**
 * The Test Case For Resilience4JConf.
 */
public final class Resilience4JBuilderTest {

    private static final String ID = "selector_rule";

    @Test
    public void testBuild() {
        Resilience4JHandle handle = GsonUtils.getGson().fromJson("{\"circuitEnable\":\"1\"}", Resilience4JHandle.class);
        Resilience4JConf resilience4JConf = Resilience4JBuilder.build(ID, handle);
        Assertions.assertEquals(ID, resilience4JConf.getId());
        Assertions.assertNotNull(resilience4JConf.getCircuitBreakerConfig());
    }

    @Test
    public void testBuildFromDefaultHandle() {
        Resilience4JConf resilience4JConf = Resilience4JBuilder.build(ID, Resilience4JHandle.newDefaultInstance());
        Assertions.assertEquals(ID, resilience4JConf.getId());
        Assertions.assertNull(resilience4JConf.getCircuitBreakerConfig());
        Assertions.assertNotNull(resilience4JConf.getRateLimiterConfig());
    }

    @Test
    @SuppressWarnings("deprecation")
    public void testBuildFromRuleData() {
        RuleData ruleData = new RuleData();
        ruleData.setSelectorId("selector");
        ruleData.setId("rule");
        ruleData.setHandle("{\"circuitEnable\":\"1\"}");
        Resilience4JConf resilience4JConf = Resilience4JBuilder.build(ruleData);
        Assertions.assertEquals(ID, resilience4JConf.getId());
        Assertions.assertNotNull(resilience4JConf.getCircuitBreakerConfig());
    }
}

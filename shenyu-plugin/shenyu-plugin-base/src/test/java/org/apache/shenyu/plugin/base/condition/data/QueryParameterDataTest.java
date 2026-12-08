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

package org.apache.shenyu.plugin.base.condition.data;

import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.plugin.base.condition.judge.PredicateJudgeFactory;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.BeforeEach;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;

import java.net.InetSocketAddress;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link QueryParameterData}.
 */
public final class QueryParameterDataTest {

    private ServerWebExchange exchange;

    private QueryParameterData queryParameterData;

    @BeforeEach
    public void setUp() {
        this.exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/uri/path")
                .queryParam("key", "value")
                .remoteAddress(new InetSocketAddress("localhost", 8080))
                .build());
        this.queryParameterData = new QueryParameterData();
    }

    @Test
    public void testBuilder() {
        assertEquals("value", this.queryParameterData.builder("key", this.exchange));
    }

    @Test
    public void testBuilderMissingParameterReturnsEmptyStringLikeHeaderAndCookie() {
        // a missing query parameter must behave like a missing header or cookie:
        // empty string, so downstream string judges never see null
        assertEquals("", this.queryParameterData.builder("missing", this.exchange));
    }

    @Test
    public void testMissingQueryParameterEvaluatesThroughTheJudgeFactory() {
        // Production matching routes through PredicateJudgeFactory.judge, which already
        // short-circuits a blank realData to false; the empty-string mapping here aligns
        // this builder with its header and cookie siblings so the judge path and a direct
        // call agree on the value shape.
        ConditionData startsWith = new ConditionData();
        startsWith.setParamType("query");
        startsWith.setParamName("missing");
        startsWith.setOperator("startsWith");
        startsWith.setParamValue("value");
        ConditionData endsWith = new ConditionData();
        endsWith.setParamType("query");
        endsWith.setParamName("missing");
        endsWith.setOperator("endsWith");
        endsWith.setParamValue("value");
        ConditionData regex = new ConditionData();
        regex.setParamType("query");
        regex.setParamName("missing");
        regex.setOperator("regex");
        regex.setParamValue("val.*");
        ConditionData contains = new ConditionData();
        contains.setParamType("query");
        contains.setParamName("missing");
        contains.setOperator("contains");
        contains.setParamValue("value");
        ConditionData equals = new ConditionData();
        equals.setParamType("query");
        equals.setParamName("missing");
        equals.setOperator("equals");
        equals.setParamValue("value");
        ConditionData blank = new ConditionData();
        blank.setParamType("query");
        blank.setParamName("missing");
        blank.setOperator("isBlank");
        blank.setParamValue("value");

        final String realData = this.queryParameterData.builder("missing", this.exchange);
        assertEquals("", realData);
        assertFalse(PredicateJudgeFactory.judge(startsWith, realData));
        assertFalse(PredicateJudgeFactory.judge(endsWith, realData));
        assertFalse(PredicateJudgeFactory.judge(regex, realData));
        assertFalse(PredicateJudgeFactory.judge(contains, realData));
        assertFalse(PredicateJudgeFactory.judge(equals, realData));
        assertTrue(PredicateJudgeFactory.judge(blank, realData));
    }
}

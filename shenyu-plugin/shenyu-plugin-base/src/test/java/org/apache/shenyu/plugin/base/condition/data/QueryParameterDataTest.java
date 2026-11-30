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
import org.apache.shenyu.plugin.base.condition.judge.BlankPredicateJudge;
import org.apache.shenyu.plugin.base.condition.judge.ContainsPredicateJudge;
import org.apache.shenyu.plugin.base.condition.judge.EqualsPredicateJudge;
import org.apache.shenyu.plugin.base.condition.judge.StartsWithPredicateJudge;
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
    public void testMissingQueryParameterFeedsStringJudgesSafely() {
        ConditionData conditionData = new ConditionData();
        conditionData.setParamType("query");
        conditionData.setParamName("missing");
        conditionData.setParamValue("value");

        // before the fix the null realData threw NullPointerException inside the judges
        assertFalse(new StartsWithPredicateJudge().judge(conditionData,
                this.queryParameterData.builder("missing", this.exchange)));
        assertFalse(new ContainsPredicateJudge().judge(conditionData,
                this.queryParameterData.builder("missing", this.exchange)));
        assertFalse(new EqualsPredicateJudge().judge(conditionData,
                this.queryParameterData.builder("missing", this.exchange)));
        assertTrue(new BlankPredicateJudge().judge(conditionData,
                this.queryParameterData.builder("missing", this.exchange)));
    }
}

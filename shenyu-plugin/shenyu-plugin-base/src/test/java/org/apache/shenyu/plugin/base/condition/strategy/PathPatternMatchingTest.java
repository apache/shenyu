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

package org.apache.shenyu.plugin.base.condition.strategy;

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.plugin.api.context.ShenyuContext;
import org.apache.shenyu.plugin.base.condition.judge.PathPatternPredicateJudge;
import org.apache.shenyu.plugin.base.condition.judge.PredicateJudgeFactory;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.springframework.http.HttpMethod;
import org.springframework.http.server.PathContainer;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;

import java.net.URI;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;

final class PathPatternMatchingTest {

    private static final int AND = MatchModeEnum.AND.getCode();

    private static final int OR = MatchModeEnum.OR.getCode();

    @Test
    void reusesTheFullRequestPathAcrossCandidatesAndStrategies() {
        final String raw = "/app/orders/a%2Fb;color=red";
        final ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.method(HttpMethod.GET, URI.create(raw))
                .contextPath("/app").build());
        // Spring already parsed this path before the gateway started matching.
        exchange.getRequest().getPath();
        try (MockedStatic<PathContainer> paths = mockStatic(PathContainer.class, CALLS_REAL_METHODS)) {
            assertTrue(MatchStrategyFactory.match(AND, List.of(uri(" /app/orders/{id} "), uri("/app/**")), exchange));
            assertTrue(MatchStrategyFactory.match(OR, List.of(uri("/missing/**"), uri("/app/orders/*")), exchange));
            assertFalse(MatchStrategyFactory.match(OR, List.of(uri("/orders/{id}"), uri("/app/orders/a/b")), exchange));
            paths.verify(() -> PathContainer.parsePath(raw), never());
        }
    }

    @Test
    void cachesOnlyTheCurrentRewrittenPathOnEachExchange() {
        final ServerWebExchange first = rewrittenExchange();
        final ServerWebExchange second = rewrittenExchange();
        final List<ConditionData> oneSegment = List.of(uri("/v2/orders/{id}"));
        final List<ConditionData> twoSegments = List.of(uri("/v2/orders/a/b"));
        try (MockedStatic<PathContainer> paths = mockStatic(PathContainer.class, CALLS_REAL_METHODS)) {
            assertTrue(MatchStrategyFactory.match(AND, oneSegment, first));
            assertFalse(MatchStrategyFactory.match(OR, twoSegments, first));
            assertTrue(MatchStrategyFactory.match(OR, oneSegment, second));
            paths.verify(() -> PathContainer.parsePath("/v2/orders/a%2Fb;v=1"), times(2));

            first.getAttributes().put(Constants.REWRITE_URI, "/orders/a/b");
            assertFalse(MatchStrategyFactory.match(AND, oneSegment, first));
            assertTrue(MatchStrategyFactory.match(OR, twoSegments, first));
            paths.verify(() -> PathContainer.parsePath("/v2/orders/a/b"), times(1));

            first.getAttributes().remove(Constants.REWRITE_URI);
            assertTrue(MatchStrategyFactory.match(AND, List.of(uri("/v2/fallback")), first));
            first.getAttributes().remove(Constants.REWRITE_CONTEXT_PATH);
            assertTrue(MatchStrategyFactory.match(AND, List.of(uri("/original")), first));
            assertTrue(MatchStrategyFactory.match(AND, oneSegment, second));
            paths.verify(() -> PathContainer.parsePath("/v2/orders/a%2Fb;v=1"), times(2));
        }
    }

    @Test
    void skipsParsingForOtherOperatorsAndNonUriConditions() {
        final ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/orders")
                .header("X-Route", "prefix-api/*-suffix"));
        final ConditionData header = uri(" api/* ");
        header.setParamType(ParamTypeEnum.HEADER.getName());
        header.setParamName("X-Route");
        final ConditionData equal = uri("/orders");
        equal.setOperator(OperatorEnum.EQ.getAlias());
        try (MockedStatic<PathContainer> paths = mockStatic(PathContainer.class, CALLS_REAL_METHODS)) {
            assertTrue(MatchStrategyFactory.match(AND, List.of(equal, header), exchange));
            assertTrue(MatchStrategyFactory.match(OR, List.of(equal, uri("/unused/**")), exchange));
            paths.verifyNoInteractions();
        }
    }

    @Test
    void honorsCustomPredicateEvenWhenItExtendsTheBuiltInJudge() {
        final ServerWebExchange exchange = rewrittenExchange();
        final PathPatternPredicateJudge custom = new PathPatternPredicateJudge() {
            @Override
            public Boolean judge(final ConditionData conditionData, final String realData) {
                return "/v2/orders/a%2Fb;v=1".equals(realData);
            }
        };
        try (MockedStatic<PredicateJudgeFactory> predicates = mockStatic(PredicateJudgeFactory.class, CALLS_REAL_METHODS)) {
            predicates.when(() -> PredicateJudgeFactory.newInstance(OperatorEnum.PATH_PATTERN.getAlias())).thenReturn(custom);
            assertTrue(MatchStrategyFactory.match(AND, List.of(uri("/different")), exchange));
            assertTrue(MatchStrategyFactory.match(OR, List.of(uri("/different")), exchange));
        }
    }

    private ServerWebExchange rewrittenExchange() {
        final ServerWebExchange exchange = MockServerWebExchange.from(MockServerHttpRequest.get("/original"));
        final ShenyuContext context = new ShenyuContext();
        context.setRealUrl("/fallback");
        exchange.getAttributes().put(Constants.CONTEXT, context);
        exchange.getAttributes().put(Constants.REWRITE_CONTEXT_PATH, "/v2");
        exchange.getAttributes().put(Constants.REWRITE_URI, "/orders/a%2Fb;v=1");
        return exchange;
    }

    private ConditionData uri(final String pattern) {
        final ConditionData condition = new ConditionData();
        condition.setParamType(ParamTypeEnum.URI.getName());
        condition.setParamName("/");
        condition.setOperator(OperatorEnum.PATH_PATTERN.getAlias());
        condition.setParamValue(pattern);
        return condition;
    }
}

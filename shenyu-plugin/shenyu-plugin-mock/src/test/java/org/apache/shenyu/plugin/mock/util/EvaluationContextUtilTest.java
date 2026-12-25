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

package org.apache.shenyu.plugin.mock.util;

import org.junit.jupiter.api.Test;
import org.springframework.expression.EvaluationContext;
import org.springframework.expression.spel.standard.SpelExpressionParser;
import org.springframework.expression.spel.support.SimpleEvaluationContext;
import org.springframework.expression.spel.support.StandardEvaluationContext;

import java.time.LocalDateTime;

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertNull;

class EvaluationContextUtilTest {

    @Test
    void registersFunctionsOnlyInTheSuppliedContextAndPreservesRequestVariables() {
        EvaluationContext simple = SimpleEvaluationContext.forReadOnlyDataBinding().build();
        EvaluationContext standard = new StandardEvaluationContext();
        simple.setVariable("requestId", "first");
        standard.setVariable("requestId", "second");
        SpelExpressionParser parser = new SpelExpressionParser();

        EvaluationContextUtil.init(simple);

        assertNull(standard.lookupVariable("array"));
        assertArrayEquals(new Object[]{"first", "first"}, parser.parseExpression("#array(#requestId, 2)").getValue(simple, Object[].class));

        EvaluationContextUtil.init(standard);

        assertArrayEquals(new Object[]{"second", "second"}, parser.parseExpression("#array(#requestId, 2)").getValue(standard, Object[].class));
        assertDoesNotThrow(() -> LocalDateTime.parse(parser.parseExpression("#nowTime()").getValue(standard, String.class)));
    }
}

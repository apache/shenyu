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

package org.apache.shenyu.plugin.base.condition.judge;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.spi.ExtensionLoader;
import org.springframework.web.server.ServerWebExchange;

import java.util.Objects;

/**
 * Predicate judge factory.
 */
public final class PredicateJudgeFactory {

    private PredicateJudgeFactory() {
    }

    /**
     * New instance predicate judge.
     *
     * @param operator the operator
     * @return the predicate judge
     */
    public static PredicateJudge newInstance(final String operator) {
        return ExtensionLoader.getExtensionLoader(PredicateJudge.class).getJoin(processSpecialOperator(operator));
    }

    /**
     * judge request realData has by pass.
     *
     * @param conditionData condition data
     * @param realData realData
     * @return is true pass   is false not pass
     */
    public static Boolean judge(final ConditionData conditionData, final String realData) {
        return judge(conditionData, realData, null);
    }

    /**
     * Evaluate a condition with access to the current request's parsed path.
     *
     * @param conditionData condition data
     * @param realData value extracted for this condition
     * @param exchange current exchange, or null for string-only callers
     * @return whether the condition matches
     */
    public static Boolean judge(final ConditionData conditionData, final String realData, final ServerWebExchange exchange) {
        if (Objects.isNull(conditionData) || StringUtils.isBlank(conditionData.getOperator())) {
            return false;
        }
        PredicateJudge predicateJudge = newInstance(conditionData.getOperator());
        if (StringUtils.isBlank(realData) && !(predicateJudge instanceof BlankPredicateJudge)
                && !usesCurrentTime(conditionData, predicateJudge)) {
            return false;
        }
        // Subclasses may override the two-argument SPI method.
        if (predicateJudge.getClass() == PathPatternPredicateJudge.class) {
            return PathPatternPredicateJudge.judge(conditionData, realData, exchange);
        }
        return predicateJudge.judge(conditionData, realData);
    }

    private static boolean usesCurrentTime(final ConditionData conditionData, final PredicateJudge predicateJudge) {
        return StringUtils.isEmpty(conditionData.getParamName())
                && (predicateJudge instanceof TimerBeforePredicateJudge || predicateJudge instanceof TimerAfterPredicateJudge);
    }

    /**
     * process special operator, like = need to change to equals.
     *
     * @param operator {@linkplain OperatorEnum} alias
     * @return alias
     */
    private static String processSpecialOperator(final String operator) {
        return "=".equals(operator) ? "equals" : operator;
    }
}

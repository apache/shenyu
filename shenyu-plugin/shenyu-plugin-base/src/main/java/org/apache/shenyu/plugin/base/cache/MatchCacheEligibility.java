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

package org.apache.shenyu.plugin.base.cache;

import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;

import java.util.List;
import java.util.Objects;
import java.util.Set;

/**
 * Path-only cache eligibility for complete selector and rule buckets.
 */
public final class MatchCacheEligibility {

    private static final Set<String> PATH_ONLY_OPERATORS = Set.of("=", "equals", "contains", "startsWith", "endsWith",
            "match", "regex", "exclude", "pathPattern", "isBlank");

    private MatchCacheEligibility() {
    }

    private static boolean pathOnlyConditions(final List<ConditionData> conditions) {
        // A path cache hit skips the entire candidate set, including candidates that did not
        // match the warming request but could win for different request attributes.
        // Time predicates and unknown SPI operators can depend on state outside the URI.
        if (CollectionUtils.isEmpty(conditions)) {
            return false;
        }
        return conditions.stream().allMatch(condition -> Objects.nonNull(condition) && Constants.URI.equals(condition.getParamType())
                && Objects.nonNull(condition.getOperator()) && PATH_ONLY_OPERATORS.contains(condition.getOperator()));
    }

    static boolean pathOnlySelectorSet(final List<SelectorData> selectors) {
        for (SelectorData selector : selectors) {
            if (!Boolean.TRUE.equals(selector.getEnabled())) {
                continue;
            }
            if (Boolean.TRUE.equals(selector.getMatchRestful()) || !pathOnlyConditions(selector.getConditionList())) {
                return false;
            }
        }
        return true;
    }

    /**
     * Check all enabled rules, including those skipped by the current request.
     * @param rules the complete rule bucket
     * @return whether a path-only cache key is safe for this bucket
     */
    public static boolean pathOnlyRuleSet(final List<RuleData> rules) {
        for (RuleData rule : rules) {
            if (!Boolean.TRUE.equals(rule.getEnabled())) {
                continue;
            }
            if (Boolean.TRUE.equals(rule.getMatchRestful()) || !pathOnlyConditions(rule.getConditionDataList())) {
                return false;
            }
        }
        return true;
    }
}

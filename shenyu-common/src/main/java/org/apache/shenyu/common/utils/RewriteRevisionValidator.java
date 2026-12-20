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

package org.apache.shenyu.common.utils;

import com.google.re2j.Pattern;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.dto.BaseData;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.NamespaceConfigRevision;
import org.apache.shenyu.common.dto.RewriteRevisionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.RewriteHandle;
import org.apache.shenyu.common.enums.OperatorEnum;
import org.apache.shenyu.common.enums.ParamTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;

import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;

/** Shared admission contract for a complete namespace Rewrite snapshot. */
public final class RewriteRevisionValidator {

    public static final int MAX_ROWS = 4096;

    private RewriteRevisionValidator() {
    }

    /**
     * Verify envelope integrity, scope, activation inputs and all rule dependencies.
     *
     * @param revision snapshot from Admin or the sync channel
     * @param namespaceId namespace this consumer is allowed to serve
     * @return validated selector and rule content
     */
    public static RewriteRevisionData validate(final NamespaceConfigRevision revision, final String namespaceId) {
        revision.validate(namespaceId);
        RewriteRevisionData content = GsonUtils.getInstance().fromJson(revision.getPayload(), RewriteRevisionData.class);
        require(Objects.nonNull(content) && Objects.nonNull(content.getSelectors()) && Objects.nonNull(content.getRules()), "Incomplete Rewrite snapshot");
        require((long) content.getSelectors().size() + content.getRules().size() <= MAX_ROWS, "Too many Rewrite rows");
        Set<String> selectors = new HashSet<>();
        Set<String> rules = new HashSet<>();
        for (SelectorData selector : content.getSelectors()) {
            validateSelector(namespaceId, selector);
            require(selectors.add(selector.getId()), "Duplicate Rewrite selector");
        }
        for (RuleData rule : content.getRules()) {
            validateRule(namespaceId, rule);
            require(rules.add(rule.getId()) && selectors.contains(rule.getSelectorId()), "Duplicate rule or missing Rewrite selector");
        }
        return content;
    }

    private static void validateSelector(final String namespaceId, final SelectorData selector) {
        require(Objects.nonNull(selector), "Missing Rewrite selector");
        validateRow(namespaceId, selector, selector.getPluginName(), selector.getMatchMode());
        require(binary(selector.getType()), "Invalid Rewrite selector type");
        require(Objects.nonNull(selector.getLogged()) && Objects.nonNull(selector.getContinued()), "Incomplete Rewrite selector flags");
        validateConditions(selector.getConditionList());
    }

    private static void validateRule(final String namespaceId, final RuleData rule) {
        require(Objects.nonNull(rule), "Missing Rewrite rule");
        validateRow(namespaceId, rule, rule.getPluginName(), rule.getMatchMode());
        require(Objects.nonNull(rule.getLogged()), "Incomplete Rewrite rule flags");
        validateConditions(rule.getConditionDataList());
        if (StringUtils.isNotBlank(rule.getHandle())) {
            RewriteHandle handle = GsonUtils.getInstance().fromJson(rule.getHandle(), RewriteHandle.class);
            require(Objects.nonNull(handle) && Objects.isNull(RewriteHandleUtils.applicabilityProblem(handle.getRegex(), handle.getReplace())), "Invalid Rewrite rule handle");
        }
    }

    private static void validateRow(final String namespaceId, final BaseData row, final String plugin, final Integer matchMode) {
        require(namespaceId.equals(row.getNamespaceId()) && PluginEnum.REWRITE.getName().equals(plugin), "Foreign Rewrite row");
        require(StringUtils.isNotBlank(row.getId()) && Objects.nonNull(row.getEnabled()) && Objects.nonNull(row.getSort()), "Incomplete Rewrite row");
        require(binary(matchMode), "Invalid Rewrite matching mode");
    }

    private static boolean binary(final Integer value) {
        return Objects.nonNull(value) && (value == 0 || value == 1);
    }

    private static void validateConditions(final List<ConditionData> conditions) {
        require(Objects.nonNull(conditions), "Missing Rewrite conditions");
        for (ConditionData condition : conditions) {
            require(Objects.nonNull(condition) && Objects.nonNull(condition.getParamValue()), "Incomplete Rewrite condition");
            require(Objects.nonNull(ParamTypeEnum.getParamTypeEnumByName(condition.getParamType())), "Unsupported Rewrite condition type");
            require(Objects.nonNull(OperatorEnum.getOperatorEnumByAlias(condition.getOperator())), "Unsupported Rewrite condition operator");
            if (OperatorEnum.REGEX.getAlias().equals(condition.getOperator())) {
                Pattern.compile(condition.getParamValue());
            }
        }
    }

    private static void require(final boolean valid, final String message) {
        if (!valid) {
            throw new IllegalArgumentException(message);
        }
    }
}

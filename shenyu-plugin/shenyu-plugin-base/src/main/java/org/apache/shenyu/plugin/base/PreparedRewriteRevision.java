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

package org.apache.shenyu.plugin.base;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.NamespaceConfigRevision;
import org.apache.shenyu.common.dto.RewriteRevisionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.RewriteHandle;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.RewriteRevisionValidator;
import org.apache.shenyu.plugin.base.condition.data.ParameterDataFactory;
import org.apache.shenyu.plugin.base.condition.judge.PredicateJudgeFactory;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;

/**
 * A detached, fully prepared selector/rule set. Only the gateway's matcher and Rewrite consume it.
 */
public final class PreparedRewriteRevision {

    private final List<SelectorData> selectors;

    private final Map<String, List<RuleData>> rules = new HashMap<>();

    private final Map<String, RewriteHandle> handles = new HashMap<>();

    private final Map<String, RewriteHandle> handleValues = new HashMap<>();

    private PreparedRewriteRevision(final RewriteRevisionData content, final PreparedRewriteRevision previous) {
        selectors = content.getSelectors().stream().sorted(Comparator.comparing(SelectorData::getSort)).collect(Collectors.toUnmodifiableList());
        for (SelectorData selector : selectors) {
            validateAdapters(selector.getConditionList());
            rules.put(selector.getId(), new ArrayList<>());
        }
        for (RuleData rule : content.getRules()) {
            validateAdapters(rule.getConditionDataList());
            rules.get(rule.getSelectorId()).add(rule);
            handles.put(rule.getId(), prepareHandle(rule.getHandle(), previous));
        }
        rules.values().forEach(list -> list.sort(Comparator.comparing(RuleData::getSort)));
        rules.replaceAll((key, list) -> List.copyOf(list));
    }

    /**
     * Prepare a detached view without exposing mutable matching rows to other plugins.
     * @param revision complete publication
     * @param namespaceId expected namespace
     * @param previous last active view to reuse unchanged prepared handles
     * @return validated, ordered configuration for request matching
     */
    public static PreparedRewriteRevision prepare(final NamespaceConfigRevision revision, final String namespaceId, final PreparedRewriteRevision previous) {
        return new PreparedRewriteRevision(RewriteRevisionValidator.validate(revision, namespaceId), previous);
    }

    private static void validateAdapters(final List<ConditionData> conditions) {
        for (ConditionData condition : conditions) {
            ParameterDataFactory.newInstance(condition.getParamType());
            PredicateJudgeFactory.newInstance(condition.getOperator());
        }
    }

    private RewriteHandle prepareHandle(final String value, final PreparedRewriteRevision previous) {
        if (StringUtils.isBlank(value)) {
            return null;
        }
        RewriteHandle handle = Objects.isNull(previous) ? null : previous.handleValues.get(value);
        if (Objects.nonNull(handle)) {
            handleValues.put(value, handle);
            return handle;
        }
        return handleValues.computeIfAbsent(value, key -> GsonUtils.getInstance().fromJson(key, RewriteHandle.class));
    }

    /**
     * Return the admitted selector list in normal matching order.
     * @return ordered selectors
     */
    List<SelectorData> selectors() {
        return selectors;
    }

    /**
     * Return this revision's rules for a matched selector.
     * @param selector selector identity
     * @return ordered rules
     */
    List<RuleData> rules(final String selector) {
        return rules.getOrDefault(selector, List.of());
    }

    /**
     * Copy the four prepared fields for a consumer of the mutable legacy Rewrite handle type.
     * @param rule rule identity
     * @return parsed handle, or null for a rule without a handle
     */
    public RewriteHandle handle(final String rule) {
        RewriteHandle prepared = handles.get(rule);
        if (Objects.isNull(prepared)) {
            return null;
        }
        RewriteHandle result = new RewriteHandle();
        result.setRegex(prepared.getRegex());
        result.setReplace(prepared.getReplace());
        result.setPercentage(prepared.getPercentage());
        result.setRewriteMetaData(prepared.getRewriteMetaData());
        return result;
    }
}

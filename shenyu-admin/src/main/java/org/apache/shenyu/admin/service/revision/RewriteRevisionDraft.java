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

package org.apache.shenyu.admin.service.revision;

import org.apache.shenyu.admin.mapper.NamespaceRevisionMapper;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.model.entity.PluginDO;
import org.apache.shenyu.admin.model.entity.RuleConditionDO;
import org.apache.shenyu.admin.model.entity.RuleDO;
import org.apache.shenyu.admin.model.entity.SelectorConditionDO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.transfer.ConditionTransfer;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.NamespaceConfigRevision;
import org.apache.shenyu.common.dto.RewriteRevisionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.RewriteRevisionValidator;
import org.springframework.stereotype.Component;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;

/** Reads one complete draft inside the publisher's consistent database transaction. */
@Component
public class RewriteRevisionDraft {

    private final NamespaceRevisionMapper revisions;

    private final PluginMapper plugins;

    public RewriteRevisionDraft(final NamespaceRevisionMapper revisions, final PluginMapper plugins) {
        this.revisions = revisions;
        this.plugins = plugins;
    }

    /**
     * Read the selected namespace using the existing Admin-to-gateway DTO conversions.
     * @param namespaceId authorized namespace
     * @return detached, complete draft
     */
    public RewriteRevisionData read(final String namespaceId) {
        PluginDO rewrite = plugins.selectByName(PluginEnum.REWRITE.getName());
        if (Objects.isNull(rewrite)) {
            throw new IllegalArgumentException("Missing Rewrite plugin");
        }
        String pluginId = rewrite.getId();
        if (revisions.draftRowCount(namespaceId, pluginId) > RewriteRevisionValidator.MAX_ROWS
                || revisions.draftHandleLength(namespaceId, pluginId) > NamespaceConfigRevision.MAX_PAYLOAD_BYTES) {
            throw new IllegalArgumentException("Oversized Rewrite namespace revision");
        }
        Map<String, List<ConditionData>> selectorConditions = revisions.draftSelectorConditions(namespaceId, pluginId).stream()
                .collect(Collectors.groupingBy(SelectorConditionDO::getSelectorId, Collectors.mapping(ConditionTransfer.INSTANCE::mapToSelectorDO, Collectors.toList())));
        List<SelectorData> draftSelectors = revisions.draftSelectors(namespaceId, pluginId).stream()
                .map(row -> SelectorDO.transFrom(row, rewrite.getName(), selectorConditions.getOrDefault(row.getId(), List.of()))).toList();
        Map<String, List<ConditionData>> ruleConditions = revisions.draftRuleConditions(namespaceId, pluginId).stream()
                .collect(Collectors.groupingBy(RuleConditionDO::getRuleId, Collectors.mapping(ConditionTransfer.INSTANCE::mapToRuleDO, Collectors.toList())));
        List<RuleData> draftRules = revisions.draftRules(namespaceId, pluginId).stream()
                .map(row -> RuleDO.transFrom(row, rewrite.getName(), ruleConditions.getOrDefault(row.getId(), List.of()))).toList();
        return new RewriteRevisionData(draftSelectors, draftRules);
    }
}

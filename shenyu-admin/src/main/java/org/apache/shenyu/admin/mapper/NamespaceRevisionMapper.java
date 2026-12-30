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

package org.apache.shenyu.admin.mapper;

import org.apache.ibatis.annotations.Mapper;
import org.apache.ibatis.annotations.Param;
import org.apache.shenyu.admin.model.entity.RuleConditionDO;
import org.apache.shenyu.admin.model.entity.RuleDO;
import org.apache.shenyu.admin.model.entity.SelectorConditionDO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.common.dto.NamespaceConfigRevision;

import java.util.List;

/**
 * Persistence for explicitly published Rewrite configuration and gateway assignments.
 */
@Mapper
public interface NamespaceRevisionMapper {

    /**
     * Find and lock an existing namespace before enrollment.
     *
     * @param namespaceId namespace
     * @return canonical namespace identifier
     */
    String lockNamespace(@Param("namespaceId") String namespaceId);

    /**
     * Count enrolled scopes when checking a changed sync topology on startup.
     * @return number of enrolled scopes
     */
    int scopeCount();

    /**
     * Bound the rows and conditions a complete managed draft may load.
     * @param namespaceId namespace
     * @param pluginId Rewrite plugin ID
     * @return total rows in the scope
     */
    long draftRowCount(@Param("namespaceId") String namespaceId, @Param("pluginId") String pluginId);

    /**
     * Bound rule handle characters before loading potentially large database values.
     * @param namespaceId namespace
     * @param pluginId Rewrite plugin ID
     * @return combined character count in the selected scope
     */
    long draftHandleLength(@Param("namespaceId") String namespaceId, @Param("pluginId") String pluginId);

    /**
     * Read scoped selectors in stable identifier order.
     * @param namespaceId namespace
     * @param pluginId Rewrite plugin ID
     * @return matching rows
     */
    List<SelectorDO> draftSelectors(@Param("namespaceId") String namespaceId, @Param("pluginId") String pluginId);

    /**
     * Read scoped selector conditions in stable identifier order.
     * @param namespaceId namespace
     * @param pluginId Rewrite plugin ID
     * @return matching rows
     */
    List<SelectorConditionDO> draftSelectorConditions(@Param("namespaceId") String namespaceId, @Param("pluginId") String pluginId);

    /**
     * Read scoped rules in stable identifier order.
     * @param namespaceId namespace
     * @param pluginId Rewrite plugin ID
     * @return matching rows
     */
    List<RuleDO> draftRules(@Param("namespaceId") String namespaceId, @Param("pluginId") String pluginId);

    /**
     * Read scoped rule conditions in stable identifier order.
     * @param namespaceId namespace
     * @param pluginId Rewrite plugin ID
     * @return matching rows
     */
    List<RuleConditionDO> draftRuleConditions(@Param("namespaceId") String namespaceId, @Param("pluginId") String pluginId);

    /**
     * Find the latest committed revision.
     *
     * @param namespaceId namespace
     * @return latest version, or null if not enrolled
     */
    Long latest(@Param("namespaceId") String namespaceId);

    /**
     * Serialize changes to publications and target assignments within this namespace.
     *
     * @param namespaceId namespace
     * @return latest version, or null if not enrolled
     */
    Long lockScope(@Param("namespaceId") String namespaceId);

    /**
     * Create a managed scope with an empty publishing history.
     *
     * @param namespaceId namespace
     * @return rows inserted
     */
    int enroll(@Param("namespaceId") String namespaceId);

    /**
     * Advance the published head only if the expected revision still matches.
     *
     * @param namespaceId namespace
     * @param baseRevision expected previous version
     * @param revision new version
     * @return rows changed
     */
    int advance(@Param("namespaceId") String namespaceId, @Param("baseRevision") long baseRevision, @Param("revision") long revision);

    /**
     * Persist one immutable candidate.
     *
     * @param snapshot validated complete snapshot
     * @return rows inserted
     */
    int insertRevision(@Param("snapshot") NamespaceConfigRevision snapshot);

    /**
     * Read one historical publication.
     *
     * @param namespaceId namespace
     * @param revision committed version
     * @return snapshot, or null if absent
     */
    NamespaceConfigRevision getRevision(@Param("namespaceId") String namespaceId, @Param("revision") long revision);

    /**
     * Read the snapshot pointed to by a target assignment.
     *
     * @param namespaceId namespace
     * @param targetId gateway identity
     * @return snapshot, or null if unassigned
     */
    NamespaceConfigRevision getAssigned(@Param("namespaceId") String namespaceId, @Param("targetId") String targetId);

    /**
     * Read the target’s current assignment.
     *
     * @param namespaceId namespace
     * @param targetId gateway identity
     * @return assigned revision, or null
     */
    Long targetRevision(@Param("namespaceId") String namespaceId, @Param("targetId") String targetId);

    /**
     * Count persistent assignments in a scope.
     *
     * @param namespaceId namespace
     * @return target count
     */
    int targetCount(@Param("namespaceId") String namespaceId);

    /**
     * Create the first assignment for a target.
     *
     * @param namespaceId namespace
     * @param targetId gateway identity
     * @param revision assigned revision
     * @return rows inserted
     */
    int insertTarget(@Param("namespaceId") String namespaceId, @Param("targetId") String targetId, @Param("revision") long revision);

    /**
     * Replace an expected assignment.
     *
     * @param namespaceId namespace
     * @param targetId gateway identity
     * @param baseRevision expected assignment
     * @param revision new assignment
     * @return rows changed
     */
    int updateTarget(@Param("namespaceId") String namespaceId, @Param("targetId") String targetId, @Param("baseRevision") long baseRevision, @Param("revision") long revision);

    /**
     * Remove old publications that no target holds.
     *
     * @param namespaceId namespace
     * @param oldestRetained smallest revision in the guaranteed recovery window
     * @return rows removed
     */
    int pruneHistory(@Param("namespaceId") String namespaceId, @Param("oldestRetained") long oldestRetained);

    /**
     * Delete namespace assignments.
     *
     * @param namespaceId namespace
     * @return rows removed
     */
    int deleteTargets(@Param("namespaceId") String namespaceId);

    /**
     * Delete namespace revision history.
     *
     * @param namespaceId namespace
     * @return rows removed
     */
    int deleteHistory(@Param("namespaceId") String namespaceId);

    /**
     * Delete namespace enrollment.
     *
     * @param namespaceId namespace
     * @return rows removed
     */
    int deleteScope(@Param("namespaceId") String namespaceId);
}

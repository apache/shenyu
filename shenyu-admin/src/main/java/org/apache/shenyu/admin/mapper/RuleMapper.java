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
import org.apache.shenyu.admin.model.entity.RuleDO;
import org.apache.shenyu.admin.model.query.RuleQuery;
import org.apache.shenyu.admin.model.query.RuleQueryCondition;
import org.apache.shenyu.admin.validation.ExistProvider;

import java.io.Serializable;
import java.util.List;

/**
 * Rule mapper.
 */
@Mapper
public interface RuleMapper extends ExistProvider {

    /**
     * rule existed.
     *
     * @param id id
     * @return existed
     */
    @Override
    Boolean existed(@Param("id") Serializable id);

    /**
     * select rule by id.
     *
     * @param id primary key.
     * @return {@linkplain RuleDO}
     */
    RuleDO selectById(String id);

    /**
     * select rule by id and lock the row for the enclosing transaction.
     *
     * @param id primary key.
     * @return {@linkplain RuleDO}
     */
    RuleDO selectByIdForUpdate(String id);

    /**
     * select rule namespace id by id.
     *
     * @param id primary key.
     * @return namespace id, or null when the rule does not exist
     */
    String selectNamespaceIdById(String id);

    /**
     * select rule by query.
     *
     * @param ruleQuery {@linkplain RuleQuery}
     * @return {@linkplain List}
     */
    List<RuleDO> selectByQuery(RuleQuery ruleQuery);

    /**
     * Find by selector id list.
     *
     * @param selectorId the selector id
     * @return the list
     */
    List<RuleDO> findBySelectorId(String selectorId);

    /**
     * Find by selector id list.
     *
     * @param selectorIds the selector ids
     * @return the list
     */
    List<RuleDO> findBySelectorIds(List<String> selectorIds);

    /**
     * Read current handles under the namespace plugin write lock, including concurrently committed changes.
     * @param selectorIds selected service IDs
     * @return stored rule handles
     */
    List<String> findHandlesBySelectorIdsForUpdate(@Param("selectorIds") List<String> selectorIds);

    /**
     * select rule by name.
     *
     * @param name the name
     * @return rule do
     */
    RuleDO findByName(String name);

    /**
     * Find by selector id and name rule do.
     *
     * @param selectorId the selector id
     * @param name       the name
     * @return the rule do
     */
    RuleDO findBySelectorIdAndName(@Param("selectorId") String selectorId, @Param("name") String name);

    /**
     * Find all rules with this name under a selector, including duplicate registrations.
     *
     * @param selectorId selector ID
     * @param name rule name
     * @return matching rules
     */
    List<RuleDO> listBySelectorIdAndName(@Param("selectorId") String selectorId, @Param("name") String name);

    /**
     * count rule by query.
     *
     * @param ruleQuery {@linkplain RuleQuery}
     * @return {@linkplain Integer}
     */
    Integer countByQuery(RuleQuery ruleQuery);

    /**
     * insert rule.
     *
     * @param ruleDO {@linkplain RuleDO}
     * @return rows int
     */
    int insert(RuleDO ruleDO);

    /**
     * insert selective rule.
     *
     * @param ruleDO {@linkplain RuleDO}
     * @return rows int
     */
    int insertSelective(RuleDO ruleDO);

    /**
     * update rule.
     *
     * @param ruleDO {@linkplain RuleDO}
     * @return rows int
     */
    int update(RuleDO ruleDO);

    /**
     * update selective rule.
     *
     * @param ruleDO {@linkplain RuleDO}
     * @return rows int
     */
    int updateSelective(RuleDO ruleDO);

    /**
     * delete rule.
     *
     * @param id primary key.
     * @return rows int
     */
    int delete(String id);

    /**
     * delete rule.
     *
     * @param ids primary keys.
     * @return rows int
     */
    int deleteByIds(List<String> ids);

    /**
     * Select rules by ids and namespace id.
     *
     * @param ids primary keys
     * @param namespaceId namespace id
     * @return rule list
     */
    List<RuleDO> selectByIdsAndNamespaceId(@Param("ids") List<String> ids, @Param("namespaceId") String namespaceId);

    /**
     * Delete rules by ids and namespace id.
     *
     * @param ids primary keys
     * @param namespaceId namespace id
     * @return rows int
     */
    int deleteByIdsAndNamespaceId(@Param("ids") List<String> ids, @Param("namespaceId") String namespaceId);

    /**
     * list all.
     *
     * @return {@linkplain List}
     */
    List<RuleDO> selectAll();

    /**
     * list all.
     *
     * @param namespaceId the namespaceId
     * @return {@linkplain List}
     */
    List<RuleDO> selectAllByNamespaceId(String namespaceId);

    /**
     * list all.
     *
     * @param namespaceIds the namespaceIds
     * @return {@linkplain List}
     */
    List<RuleDO> selectAllByNamespaceIds(List<String> namespaceIds);

    /**
     * search by condition.
     *
     * @param condition condition
     * @return list
     */
    List<RuleDO> selectByCondition(@Param("condition") RuleQueryCondition condition);

    /**
     * get plugin name by selectorId.
     *
     * @param selectorId selectorId
     * @return plugin name
     */
    String getPluginNameBySelectorId(@Param("selectorId") String selectorId);

    /**
     * select by rule ids.
     *
     * @param ids ids
     * @return rules
     */
    List<RuleDO> selectByIds(@Param("ids") List<String> ids);

    /**
     * update status.
     *
     * @param id id
     * @param enabled enabled
     * @return result
     */
    int updateEnable(@Param("id") String id, @Param("enabled") Boolean enabled);
}

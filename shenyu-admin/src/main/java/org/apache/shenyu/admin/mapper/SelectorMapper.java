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
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.model.query.SelectorQuery;
import org.apache.shenyu.admin.model.query.SelectorQueryCondition;
import org.apache.shenyu.admin.validation.ExistProvider;

import java.io.Serializable;
import java.util.List;
import java.util.Set;

/**
 * SelectorMapper.
 */
@Mapper
public interface SelectorMapper extends ExistProvider {

    /**
     * selector existed.
     *
     * @param id id
     * @return existed
     */
    @Override
    Boolean existed(@Param("id") Serializable id);

    /**
     * select selector by id.
     *
     * @param id primary key.
     * @return {@linkplain SelectorDO}
     */
    SelectorDO selectById(String id);

    /**
     * Select a selector while holding the database row lock.
     *
     * @param id selector id
     * @return selector
     */
    SelectorDO selectByIdForUpdate(String id);

    /**
     * select selector namespace id by id.
     *
     * @param id primary key.
     * @return namespace id, or null when the selector does not exist
     */
    String selectNamespaceIdById(String id);

    /**
     * Lock a selector without locking other selectors of the same plugin.
     *
     * @param name selector name
     * @param pluginName plugin name
     * @param namespaceId namespace id
     * @return selector
     */
    SelectorDO findByNameAndPluginNameAndNamespaceIdForUpdate(@Param("name") String name,
            @Param("pluginName") String pluginName, @Param("namespaceId") String namespaceId);

    /**
     * Select selector by a list of ids.
     *
     * @param idSet a list of ids
     * @return a list of {@linkplain SelectorDO}
     */
    List<SelectorDO> selectByIdSet(@Param("idSet") Set<String> idSet);

    /**
     * Select selectors by a list of ids within a namespace.
     *
     * @param idSet a list of ids
     * @param namespaceId namespace id
     * @return a list of {@linkplain SelectorDO}
     */
    List<SelectorDO> selectByIdSetAndNamespaceId(@Param("idSet") Set<String> idSet, @Param("namespaceId") String namespaceId);

    /**
     * select selector by query.
     *
     * @param selectorQuery {@linkplain SelectorQuery}
     * @return {@linkplain List}
     */
    List<SelectorDO> selectByQuery(SelectorQuery selectorQuery);

    /**
     * Find list by plugin id and namespaceId.
     *
     * @param pluginId    the plugin id
     * @param namespaceId namespaceId.
     * @return the list
     */
    List<SelectorDO> findByPluginIdAndNamespaceId(String pluginId, String namespaceId);

    /**
     * Find list by plugin id and namespaceId.
     *
     * @param pluginIds   the plugin ids
     * @param namespaceId namespaceId.
     * @return the list
     */
    List<SelectorDO> findByPluginIdsAndNamespaceId(@Param("list") List<String> pluginIds, String namespaceId);

    /**
     * Read the current selectors while validating related AI policy changes.
     *
     * @param pluginIds plugin ids
     * @param namespaceId namespace
     * @return locked selectors
     */
    List<SelectorDO> findByPluginIdsAndNamespaceIdForUpdate(@Param("list") List<String> pluginIds, @Param("namespaceId") String namespaceId);

    /**
     * Find list by plugin id.
     *
     * @param pluginIds   the plugin ids
     * @return the list
     */
    List<SelectorDO> findByPluginIds(@Param("list") List<String> pluginIds);

    /**
     * select list by name and namespaceId.
     *
     * @param name        the name
     * @param namespaceId namespaceId.
     * @return selector do list
     */
    List<SelectorDO> selectByNameAndNamespaceId(String name, String namespaceId);

    /**
     * Find selector entity by name and plugin id and namespaceId.
     *
     * @param name        the name
     * @param pluginId    the plugin id
     * @param namespaceId namespaceId.
     * @return the selector do
     */
    SelectorDO findByNameAndPluginIdAndNamespaceId(@Param("name") String name,
                                                   @Param("pluginId") String pluginId,
                                                   @Param("namespaceId") String namespaceId);

    /**
     * Read the current selector while holding the registration transaction's plugin lock.
     * FOR UPDATE forces a current read rather than an older REPEATABLE READ snapshot.
     *
     * @param name selector name
     * @param pluginId plugin identifier
     * @param namespaceId namespace identifier
     * @return existing selector, or null
     */
    SelectorDO findByNameAndPluginIdAndNamespaceIdForUpdate(@Param("name") String name,
                                                          @Param("pluginId") String pluginId,
                                                          @Param("namespaceId") String namespaceId);

    /**
     * count selector by query.
     *
     * @param selectorQuery {@linkplain SelectorQuery}
     * @return {@linkplain Integer}
     */
    Integer countByQuery(SelectorQuery selectorQuery);

    /**
     * insert selector.
     *
     * @param selectorDO {@linkplain SelectorDO}
     * @return rows int
     */
    int insert(SelectorDO selectorDO);

    /**
     * insert selective selector.
     *
     * @param selectorDO {@linkplain SelectorDO}
     * @return rows int
     */
    int insertSelective(SelectorDO selectorDO);

    /**
     * update selector.
     *
     * @param selectorDO {@linkplain SelectorDO}
     * @return rows int
     */
    int update(SelectorDO selectorDO);

    /**
     * update selective selector.
     *
     * @param selectorDO {@linkplain SelectorDO}
     * @return rows int
     */
    int updateSelective(SelectorDO selectorDO);

    /**
     * delete selector.
     *
     * @param id primary key.
     * @return rows int
     */
    int delete(String id);

    /**
     * delete selector.
     *
     * @param ids primary keys.
     * @return rows int
     */
    int deleteByIds(List<String> ids);

    /**
     * Delete selectors by ids within a namespace.
     *
     * @param ids primary keys
     * @param namespaceId namespace id
     * @return rows int
     */
    int deleteByIdsAndNamespaceId(@Param("ids") List<String> ids, @Param("namespaceId") String namespaceId);

    /**
     * Delete by plugin id int.
     *
     * @param pluginId the plugin id
     * @return the int
     */
    int deleteByPluginId(String pluginId);

    /**
     * list all.
     *
     * @return {@linkplain List}
     */
    List<SelectorDO> selectAll();

    /**
     * list all by namespaceId.
     *
     * @param namespaceId the namespaceId
     * @return {@linkplain List}
     */
    List<SelectorDO> selectAllByNamespaceId(String namespaceId);

    /**
     * list all by namespaceId list.
     *
     * @param namespaceIds the namespaceIds
     * @return {@linkplain List}
     */
    List<SelectorDO> selectAllByNamespaceIds(List<String> namespaceIds);

    /**
     * select by condition.
     *
     * @param condition condition
     * @return view data list
     */
    List<SelectorDO> selectByCondition(@Param("condition") SelectorQueryCondition condition);

    /**
     * selectByDiscoveryHandlerId.
     *
     * @param discoveryHandlerId discoveryHandlerId
     * @return SelectorDO
     */
    SelectorDO selectByDiscoveryHandlerId(@Param("discoveryHandlerId") String discoveryHandlerId);

    /**
     * selectByDiscoveryId.
     *
     * @param discoveryId discoveryId
     * @return SelectorDOs
     */
    List<SelectorDO> selectByDiscoveryId(@Param("discoveryId") String discoveryId);

    /**
     * update status.
     *
     * @param id id
     * @param enabled enabled
     * @return result
     */
    int updateEnable(@Param("id") String id, @Param("enabled") Boolean enabled);
}

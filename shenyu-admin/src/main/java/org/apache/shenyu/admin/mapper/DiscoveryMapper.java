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
import org.apache.shenyu.admin.model.entity.DiscoveryDO;
import org.apache.shenyu.admin.validation.ExistProvider;

import java.io.Serializable;
import java.util.List;

/**
 * DiscoveryMapper.
 */
@Mapper
public interface DiscoveryMapper extends ExistProvider {

    /**
     * existed.
     *
     * @param id id
     * @return existed
     */
    @Override
    Boolean existed(@Param("id") Serializable id);

    /**
     * select discovery by id.
     *
     * @param id primary key.
     * @return {@linkplain DiscoveryDO}
     */
    DiscoveryDO selectById(String id);

    /**
     * Read the current discovery while registering a selector.
     *
     * @param id discovery id
     * @return current discovery
     */
    DiscoveryDO selectByIdForUpdate(String id);

    /**
     * Read the current shared discovery after acquiring its plugin lock.
     *
     * @param pluginName plugin name
     * @param level discovery level
     * @param namespaceId namespace id
     * @param discoveryType discovery type
     * @return current discovery
     */
    DiscoveryDO selectByPluginNameAndLevelAndNamespaceIdAndTypeForUpdate(@Param("pluginName") String pluginName,
            @Param("level") String level, @Param("namespaceId") String namespaceId, @Param("discoveryType") String discoveryType);


    /**
     * selectAll.
     *
     * @return discoveryDOList
     */
    List<DiscoveryDO> selectAll();

    /**
     * Select related rows for one page in a single query.
     *
     * @param ids identifiers to match
     * @return matching rows
     */
    List<DiscoveryDO> selectByIds(@Param("ids") List<String> ids);

    /**
     * selectAllByNamespaceId.
     *
     * @param namespaceId the namespaceId
     * @return discoveryDOList
     */
    List<DiscoveryDO> selectAllByNamespaceId(String namespaceId);

    /**
     * selectAllByNamespaceIds.
     *
     * @param namespaceIds the namespaceIds
     * @return discoveryDOList
     */
    List<DiscoveryDO> selectAllByNamespaceIds(List<String> namespaceIds);

    /**
     * Select discovery definitions matching the lookup scope.
     *
     * @param pluginName    plugin name
     * @param level         level
     * @param namespaceId   namespaceId
     * @param selectorId optional regular selector ID
     * @param discoveryType optional plugin discovery type
     * @return at most two matching discoveries for ambiguity detection
     */
    List<DiscoveryDO> selectByPluginNameAndLevelAndNamespaceId(@Param("pluginName") String pluginName, @Param("level") String level,
                                                              @Param("namespaceId") String namespaceId, @Param("selectorId") String selectorId,
                                                              @Param("discoveryType") String discoveryType);

    /**
     * select discovery by plugin name and level.
     *
     * @param pluginName    plugin name
     * @param level         level
     * @param namespaceId   namespaceId
     * @param discoveryType discoveryType
     * @return {@linkplain DiscoveryDO}
     */
    DiscoveryDO selectByPluginNameAndLevelAndNamespaceIdAndType(@Param("pluginName") String pluginName, @Param("level") String level, @Param("namespaceId") String namespaceId,
                                                         @Param("discoveryType") String discoveryType);

    /**
     * insert discovery.
     *
     * @param discovery discovery.
     * @return rows
     */
    int insert(DiscoveryDO discovery);

    /**
     * insert discovery.
     *
     * @param discoveryDO discovery.
     * @return rows
     */
    int insertSelective(DiscoveryDO discoveryDO);

    /**
     * update discovery.
     *
     * @param discoveryDO {@linkplain DiscoveryDO}
     * @return rows
     */
    int update(DiscoveryDO discoveryDO);

    /**
     * update discovery.
     *
     * @param discoveryDO {@linkplain DiscoveryDO}
     * @return rows
     */
    int updateSelective(DiscoveryDO discoveryDO);

    /**
     * delete discovery by id and namespace id.
     *
     * @param id primary key.
     * @param namespaceId namespace id.
     * @return rows.
     */
    int delete(@Param("id") String id, @Param("namespaceId") String namespaceId);

    /**
     * selectBySelectorNameAndPluginName.
     *
     * @param selectorName selectorName
     * @param pluginName   pluginName
     * @return DiscoveryDO
     */
    DiscoveryDO selectBySelectorNameAndPluginName(String selectorName, String pluginName);

}

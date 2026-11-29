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
import org.apache.shenyu.admin.model.entity.NamespaceUserRoleDO;

import java.util.List;

/**
 * this is Namespace User Role Mapper.
 */
@Mapper
public interface NamespaceUserRoleMapper {

    /**
     * find the role bindings of a user in a namespace.
     *
     * @param userId user id
     * @param namespaceId namespace id
     * @return {@linkplain List}
     */
    List<NamespaceUserRoleDO> findByUserIdAndNamespaceId(@Param("userId") String userId, @Param("namespaceId") String namespaceId);

    /**
     * insert namespace user role.
     *
     * @param namespaceUserRoleDO {@linkplain NamespaceUserRoleDO}
     * @return rows int
     */
    int insert(NamespaceUserRoleDO namespaceUserRoleDO);

    /**
     * delete namespace user role.
     *
     * @param id primary key
     * @return rows int
     */
    int delete(String id);

    /**
     * delete the role bindings in the namespaces.
     *
     * @param namespaceIdList namespace ids
     * @return the count of deleted rows
     */
    int deleteByNamespaceIdList(@Param("namespaceIdList") List<String> namespaceIdList);

    /**
     * delete the namespace role bindings of the users.
     *
     * @param userIdList user ids
     * @return the count of deleted rows
     */
    int deleteByUserIdList(@Param("userIdList") List<String> userIdList);

    /**
     * delete the namespace bindings of the roles.
     *
     * @param roleIdList role ids
     * @return the count of deleted rows
     */
    int deleteByRoleIdList(@Param("roleIdList") List<String> roleIdList);
}

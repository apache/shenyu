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

import org.apache.shenyu.admin.AbstractSpringIntegrationTest;
import org.apache.shenyu.admin.model.entity.NamespaceUserRoleDO;
import org.apache.shenyu.admin.model.entity.PermissionDO;
import org.apache.shenyu.admin.model.entity.ResourceDO;
import org.apache.shenyu.common.utils.UUIDUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.dao.DuplicateKeyException;

import jakarta.annotation.Resource;
import java.sql.Timestamp;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for NamespaceUserRoleMapper.
 */
public class NamespaceUserRoleMapperTest extends AbstractSpringIntegrationTest {

    private static final String ADMIN_ROLE_ID = "1346358560427216896";

    private static final String DEFAULT_ROLE_ID = "1385482862971723776";

    private static final String ADMIN_USER_ID = "1";

    private static final String ADMIN_USER_NAME = "admin";

    private static final String NAMESPACE_ID = "namespace-user-role-test-a";

    private static final String OTHER_NAMESPACE_ID = "namespace-user-role-test-b";

    @Resource
    private NamespaceUserRoleMapper namespaceUserRoleMapper;

    @Resource
    private ResourceMapper resourceMapper;

    @Resource
    private PermissionMapper permissionMapper;

    private final NamespaceUserRoleDO namespaceUserRoleDO = buildNamespaceUserRoleDO(NAMESPACE_ID, ADMIN_USER_ID, ADMIN_ROLE_ID);

    @BeforeEach
    public void before() {
        namespaceUserRoleMapper.insert(namespaceUserRoleDO);
    }

    @Test
    public void testFindByUserIdAndNamespaceId() {
        List<NamespaceUserRoleDO> bindings = namespaceUserRoleMapper.findByUserIdAndNamespaceId(ADMIN_USER_ID, NAMESPACE_ID);
        assertEquals(1, bindings.size());
        assertEquals(namespaceUserRoleDO.getId(), bindings.get(0).getId());
        assertEquals(NAMESPACE_ID, bindings.get(0).getNamespaceId());
        assertEquals(ADMIN_USER_ID, bindings.get(0).getUserId());
        assertEquals(ADMIN_ROLE_ID, bindings.get(0).getRoleId());
        assertTrue(namespaceUserRoleMapper.findByUserIdAndNamespaceId(ADMIN_USER_ID, OTHER_NAMESPACE_ID).isEmpty());
        assertTrue(namespaceUserRoleMapper.findByUserIdAndNamespaceId("2", NAMESPACE_ID).isEmpty());
    }

    @Test
    public void testInsertAndDelete() {
        NamespaceUserRoleDO newNamespaceUserRoleDO = buildNamespaceUserRoleDO(OTHER_NAMESPACE_ID, "2", DEFAULT_ROLE_ID);
        assertEquals(1, namespaceUserRoleMapper.insert(newNamespaceUserRoleDO));
        assertEquals(1, namespaceUserRoleMapper.delete(newNamespaceUserRoleDO.getId()));
        assertTrue(namespaceUserRoleMapper.findByUserIdAndNamespaceId("2", OTHER_NAMESPACE_ID).isEmpty());
    }

    @Test
    public void testDeleteByNamespaceUserAndRoleIdList() {
        final NamespaceUserRoleDO otherNamespace = buildNamespaceUserRoleDO(OTHER_NAMESPACE_ID, ADMIN_USER_ID, ADMIN_ROLE_ID);
        final NamespaceUserRoleDO otherUser = buildNamespaceUserRoleDO(OTHER_NAMESPACE_ID, "2", ADMIN_ROLE_ID);
        final NamespaceUserRoleDO otherRole = buildNamespaceUserRoleDO(OTHER_NAMESPACE_ID, "2", DEFAULT_ROLE_ID);
        namespaceUserRoleMapper.insert(otherNamespace);
        namespaceUserRoleMapper.insert(otherUser);
        namespaceUserRoleMapper.insert(otherRole);

        assertEquals(1, namespaceUserRoleMapper.deleteByNamespaceIdList(List.of(NAMESPACE_ID)));
        assertTrue(namespaceUserRoleMapper.findByUserIdAndNamespaceId(ADMIN_USER_ID, NAMESPACE_ID).isEmpty());
        assertEquals(1, namespaceUserRoleMapper.deleteByUserIdList(List.of(ADMIN_USER_ID)));
        assertTrue(namespaceUserRoleMapper.findByUserIdAndNamespaceId(ADMIN_USER_ID, OTHER_NAMESPACE_ID).isEmpty());
        assertEquals(1, namespaceUserRoleMapper.deleteByRoleIdList(List.of(DEFAULT_ROLE_ID)));
        final List<NamespaceUserRoleDO> remaining = namespaceUserRoleMapper.findByUserIdAndNamespaceId("2", OTHER_NAMESPACE_ID);
        assertEquals(1, remaining.size());
        assertEquals(otherUser.getId(), remaining.get(0).getId());
        namespaceUserRoleMapper.delete(otherUser.getId());
    }

    @Test
    public void testInsertDuplicateBinding() {
        NamespaceUserRoleDO duplicate = buildNamespaceUserRoleDO(NAMESPACE_ID, ADMIN_USER_ID, ADMIN_ROLE_ID);
        assertThrows(DuplicateKeyException.class, () -> namespaceUserRoleMapper.insert(duplicate));
    }

    @Test
    public void testSelectResourceByUserNameAndNamespaceId() {
        Set<String> roleResourceIds = permissionMapper.findByObjectId(ADMIN_ROLE_ID).stream()
                .map(PermissionDO::getResourceId)
                .collect(Collectors.toSet());
        List<ResourceDO> resources = resourceMapper.selectByUserNameAndNamespaceId(ADMIN_USER_NAME, NAMESPACE_ID);
        assertFalse(resources.isEmpty());
        assertTrue(resources.stream().allMatch(resource -> roleResourceIds.contains(resource.getId())));
        assertTrue(resourceMapper.selectByUserNameAndNamespaceId(ADMIN_USER_NAME, OTHER_NAMESPACE_ID).isEmpty());
        assertTrue(resourceMapper.selectByUserNameAndNamespaceId("unknown", NAMESPACE_ID).isEmpty());
    }

    @AfterEach
    public void after() {
        namespaceUserRoleMapper.delete(namespaceUserRoleDO.getId());
    }

    private NamespaceUserRoleDO buildNamespaceUserRoleDO(final String namespaceId, final String userId, final String roleId) {
        Timestamp now = new Timestamp(System.currentTimeMillis());
        return NamespaceUserRoleDO.builder()
                .id(UUIDUtils.getInstance().generateShortUuid())
                .namespaceId(namespaceId)
                .userId(userId)
                .roleId(roleId)
                .dateCreated(now)
                .dateUpdated(now)
                .build();
    }
}

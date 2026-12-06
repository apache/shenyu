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

package org.apache.shenyu.admin.service.permission;

import org.apache.shenyu.admin.config.properties.DashboardProperties;
import org.apache.shenyu.admin.mapper.ResourceMapper;
import org.apache.shenyu.admin.model.custom.UserInfo;
import org.apache.shenyu.admin.model.entity.AppAuthDO;
import org.apache.shenyu.admin.model.entity.ResourceDO;
import org.apache.shenyu.admin.service.PermissionService;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shenyu.common.constant.ResourceTypeConstants;
import org.apache.shiro.authz.UnauthorizedException;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;

import java.util.Arrays;
import java.util.Collections;
import java.util.HashSet;
import java.util.Set;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link NamespacePermissionResolver}.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class NamespacePermissionResolverTest {

    private static final String USER = "operator";

    private static final String NAMESPACE_A = "namespace-a";

    private static final String NAMESPACE_B = "namespace-b";

    private static final String GLOBAL_PERMISSION = "system:plugin:list";

    private static final String NAMESPACE_PERMISSION = "system:plugin:edit";

    private static final String SUPER_ADMIN_PERMISSION = "system:manager:add";

    private static final Integer MENU_RESOURCE_TYPE = 1;

    private NamespacePermissionResolver resolver;

    @Mock
    private PermissionService permissionService;

    @Mock
    private ResourceMapper resourceMapper;

    @BeforeEach
    public void setUp() {
        final DashboardProperties dashboardProperties = new DashboardProperties();
        dashboardProperties.setOnlySuperAdminPermission(Collections.singletonList(SUPER_ADMIN_PERMISSION));
        resolver = new NamespacePermissionResolver(permissionService, resourceMapper, dashboardProperties);
        when(permissionService.getAuthPermByUserName(anyString())).thenReturn(Collections.emptySet());
        when(resourceMapper.selectByUserNameAndNamespaceId(anyString(), anyString())).thenReturn(Collections.emptyList());
        loginAs(USER);
    }

    @AfterEach
    public void tearDown() {
        SessionUtil.clean();
    }

    @Test
    public void legacyGlobalRoleKeepsItsPermissionsWithoutNamespaceBinding() {
        grantGlobally(USER, GLOBAL_PERMISSION);
        assertEquals(setOf(GLOBAL_PERMISSION), resolver.getEffectivePermissions(NAMESPACE_A));
        assertTrue(resolver.hasPermission(NAMESPACE_A, GLOBAL_PERMISSION));
        assertFalse(resolver.hasPermission(NAMESPACE_A, NAMESPACE_PERMISSION));
    }

    @Test
    public void adminIsPermittedWithoutLookup() {
        loginAs(AdminConstants.ADMIN_NAME);
        assertTrue(resolver.hasPermission(NAMESPACE_A, SUPER_ADMIN_PERMISSION));
        assertDoesNotThrow(() -> resolver.requirePermission(NAMESPACE_A, SUPER_ADMIN_PERMISSION));
        verifyNoInteractions(permissionService, resourceMapper);
    }

    @Test
    public void namespaceBindingGrantsItsPermissionsInThatNamespace() {
        bindInNamespace(USER, NAMESPACE_A, button(NAMESPACE_PERMISSION));
        assertEquals(setOf(NAMESPACE_PERMISSION), resolver.getEffectivePermissions(NAMESPACE_A));
        assertTrue(resolver.hasPermission(NAMESPACE_A, NAMESPACE_PERMISSION));
        assertDoesNotThrow(() -> resolver.requirePermission(NAMESPACE_A, NAMESPACE_PERMISSION));
    }

    @Test
    public void effectivePermissionsAreTheUnionOfGlobalAndNamespaceBindings() {
        grantGlobally(USER, GLOBAL_PERMISSION);
        bindInNamespace(USER, NAMESPACE_A, button(NAMESPACE_PERMISSION));
        assertEquals(setOf(GLOBAL_PERMISSION, NAMESPACE_PERMISSION), resolver.getEffectivePermissions(NAMESPACE_A));
        assertTrue(resolver.hasPermission(NAMESPACE_A, GLOBAL_PERMISSION));
        assertTrue(resolver.hasPermission(NAMESPACE_A, NAMESPACE_PERMISSION));
    }

    @Test
    public void namespaceWithoutBindingKeepsOnlyGlobalPermissions() {
        grantGlobally(USER, GLOBAL_PERMISSION);
        bindInNamespace(USER, NAMESPACE_A, button(NAMESPACE_PERMISSION));
        assertEquals(setOf(GLOBAL_PERMISSION), resolver.getEffectivePermissions(NAMESPACE_B));
        assertTrue(resolver.hasPermission(NAMESPACE_B, GLOBAL_PERMISSION));
        assertFalse(resolver.hasPermission(NAMESPACE_B, NAMESPACE_PERMISSION));
    }

    @Test
    public void superAdminOnlyPermissionIsFilteredForNonAdmin() {
        bindInNamespace(USER, NAMESPACE_A, button(SUPER_ADMIN_PERMISSION), button(NAMESPACE_PERMISSION));
        assertEquals(setOf(NAMESPACE_PERMISSION), resolver.getEffectivePermissions(NAMESPACE_A));
        assertFalse(resolver.hasPermission(NAMESPACE_A, SUPER_ADMIN_PERMISSION));
    }

    @Test
    public void superAdminOnlyPermissionIsKeptForAdmin() {
        bindInNamespace(AdminConstants.ADMIN_NAME, NAMESPACE_A, button(SUPER_ADMIN_PERMISSION));
        loginAs(AdminConstants.ADMIN_NAME);
        assertEquals(setOf(SUPER_ADMIN_PERMISSION), resolver.getEffectivePermissions(NAMESPACE_A));
    }

    @Test
    public void onlyButtonResourcesOfTheNamespaceBindingGrantPermissions() {
        final ResourceDO menu = ResourceDO.builder().resourceType(MENU_RESOURCE_TYPE).perms(GLOBAL_PERMISSION).build();
        bindInNamespace(USER, NAMESPACE_A, menu, button(NAMESPACE_PERMISSION));
        assertEquals(setOf(NAMESPACE_PERMISSION), resolver.getEffectivePermissions(NAMESPACE_A));
    }

    @Test
    public void grantsAreMatchedLikeShiroPermissions() {
        bindInNamespace(USER, NAMESPACE_A, button("system:plugin:*"));
        assertTrue(resolver.hasPermission(NAMESPACE_A, NAMESPACE_PERMISSION));
        assertFalse(resolver.hasPermission(NAMESPACE_A, SUPER_ADMIN_PERMISSION));
    }

    @Test
    public void requirePermissionThrowsUnauthorizedExceptionWhenDenied() {
        grantGlobally(USER, GLOBAL_PERMISSION);
        assertThrows(UnauthorizedException.class, () -> resolver.requirePermission(NAMESPACE_A, NAMESPACE_PERMISSION));
    }

    @Test
    public void persistedNamespaceIsTheStoredNamespaceOrNoneForAMissingObject() {
        final AppAuthDO stored = new AppAuthDO();
        stored.setNamespaceId(NAMESPACE_A);
        assertEquals(NAMESPACE_A, NamespacePermissionResolver.persistedNamespaceOf(stored, AppAuthDO::getNamespaceId));
        assertNull(NamespacePermissionResolver.persistedNamespaceOf(null, AppAuthDO::getNamespaceId));
    }

    private void loginAs(final String userName) {
        SessionUtil.setLocalVisitor(UserInfo.builder().userId(userName).userName(userName).build());
    }

    private void grantGlobally(final String userName, final String... permissions) {
        when(permissionService.getAuthPermByUserName(userName)).thenReturn(setOf(permissions));
    }

    private void bindInNamespace(final String userName, final String namespaceId, final ResourceDO... resources) {
        when(resourceMapper.selectByUserNameAndNamespaceId(userName, namespaceId)).thenReturn(Arrays.asList(resources));
    }

    private ResourceDO button(final String permission) {
        return ResourceDO.builder().resourceType(ResourceTypeConstants.MENU_TYPE_2).perms(permission).build();
    }

    private Set<String> setOf(final String... permissions) {
        return Arrays.stream(permissions).collect(Collectors.toCollection(HashSet::new));
    }
}

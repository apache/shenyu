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

import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shiro.authz.UnauthorizedException;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.Arrays;
import java.util.Collections;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test cases for {@link NamespacePermissionResolver#requirePermission(java.util.Collection, String)}.
 */
public final class NamespacePermissionResolverBatchTest {

    private static final String USER = "operator";

    private static final String NAMESPACE_A = "namespace-a";

    private static final String NAMESPACE_B = "namespace-b";

    private static final String PERMISSION = "system:authen:delete";

    private static final String SUPER_ADMIN_PERMISSION = "system:manager:add";

    private NamespaceGrantsFixture grants;

    private NamespacePermissionResolver resolver;

    @BeforeEach
    public void setUp() {
        grants = new NamespaceGrantsFixture();
        resolver = grants.resolver();
        grants.loginAs(USER);
    }

    @AfterEach
    public void tearDown() {
        grants.logout();
    }

    @Test
    public void everyNamespaceHasToGrantThePermission() {
        grants.grantInNamespace(USER, NAMESPACE_A, PERMISSION);
        assertDoesNotThrow(() -> resolver.requirePermission(Collections.singletonList(NAMESPACE_A), PERMISSION));
        assertThrows(UnauthorizedException.class, () -> resolver.requirePermission(Arrays.asList(NAMESPACE_A, NAMESPACE_B), PERMISSION));

        grants.grantInNamespace(USER, NAMESPACE_B, PERMISSION);
        assertDoesNotThrow(() -> resolver.requirePermission(Arrays.asList(NAMESPACE_A, NAMESPACE_B), PERMISSION));
    }

    @Test
    public void eachDistinctNamespaceIsResolvedOnce() {
        grants.grantInNamespace(USER, NAMESPACE_A, PERMISSION);
        grants.grantInNamespace(USER, NAMESPACE_B, PERMISSION);
        resolver.requirePermission(Arrays.asList(NAMESPACE_A, NAMESPACE_B, NAMESPACE_A, NAMESPACE_A), PERMISSION);
        grants.verifyNamespaceLookups(USER, NAMESPACE_A, 1);
        grants.verifyNamespaceLookups(USER, NAMESPACE_B, 1);
    }

    @Test
    public void globalGrantCoversEveryNamespaceWithoutLookingIntoThem() {
        grants.grantGlobally(USER, PERMISSION);
        assertDoesNotThrow(() -> resolver.requirePermission(Arrays.asList(NAMESPACE_A, NAMESPACE_B), PERMISSION));
        assertDoesNotThrow(() -> resolver.requirePermission(Collections.emptyList(), PERMISSION));
        assertDoesNotThrow(() -> resolver.requirePermission(Collections.singletonList(null), PERMISSION));
        grants.verifyNamespaceLookups(USER, NAMESPACE_A, 0);
        grants.verifyNamespaceLookups(USER, NAMESPACE_B, 0);
    }

    @Test
    public void unresolvedNamespaceIsOnlyCoveredByAGlobalGrant() {
        grants.grantInNamespace(USER, NAMESPACE_A, PERMISSION);
        assertThrows(UnauthorizedException.class, () -> resolver.requirePermission(Collections.emptyList(), PERMISSION));
        assertThrows(UnauthorizedException.class, () -> resolver.requirePermission(Arrays.asList(NAMESPACE_A, null), PERMISSION));
        assertThrows(UnauthorizedException.class, () -> resolver.requirePermission(Arrays.asList(NAMESPACE_A, " "), PERMISSION));
    }

    @Test
    public void userWithoutGrantsIsRefused() {
        assertThrows(UnauthorizedException.class, () -> resolver.requirePermission(Collections.singletonList(NAMESPACE_A), PERMISSION));
    }

    @Test
    public void superAdminOnlyPermissionOfANamespaceRoleIsNotAGrant() {
        grants.grantInNamespace(USER, NAMESPACE_A, SUPER_ADMIN_PERMISSION);
        assertThrows(UnauthorizedException.class, () -> resolver.requirePermission(Collections.singletonList(NAMESPACE_A), SUPER_ADMIN_PERMISSION));
    }

    @Test
    public void adminIsPermittedEverywhere() {
        grants.loginAs(AdminConstants.ADMIN_NAME);
        assertDoesNotThrow(() -> resolver.requirePermission(Arrays.asList(NAMESPACE_A, NAMESPACE_B), PERMISSION));
        assertDoesNotThrow(() -> resolver.requirePermission(Collections.emptyList(), PERMISSION));
    }
}

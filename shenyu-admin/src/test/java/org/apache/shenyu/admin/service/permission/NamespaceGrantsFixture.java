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
import org.apache.shenyu.admin.model.entity.ResourceDO;
import org.apache.shenyu.admin.service.PermissionService;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.apache.shenyu.common.constant.ResourceTypeConstants;

import java.util.Arrays;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.stream.Collectors;

import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * A real {@link NamespacePermissionResolver} over grants a test declares, so that a service under test
 * is refused or permitted by the resolver itself and not by a stubbed answer.
 */
public final class NamespaceGrantsFixture {

    private final PermissionService permissionService = mock(PermissionService.class);

    private final ResourceMapper resourceMapper = mock(ResourceMapper.class);

    private final NamespacePermissionResolver resolver;

    public NamespaceGrantsFixture() {
        final DashboardProperties dashboardProperties = new DashboardProperties();
        dashboardProperties.setOnlySuperAdminPermission(Collections.singletonList("system:manager:add"));
        resolver = new NamespacePermissionResolver(permissionService, resourceMapper, dashboardProperties);
        when(permissionService.getAuthPermByUserName(anyString())).thenReturn(Collections.emptySet());
        when(resourceMapper.selectByUserNameAndNamespaceId(anyString(), anyString())).thenReturn(Collections.emptyList());
    }

    /**
     * The resolver to hand to the service under test.
     *
     * @return resolver
     */
    public NamespacePermissionResolver resolver() {
        return resolver;
    }

    /**
     * Make the user the visitor of the current thread.
     *
     * @param userName user name
     */
    public void loginAs(final String userName) {
        SessionUtil.setLocalVisitor(UserInfo.builder().userId(userName).userName(userName).build());
    }

    /**
     * Remove the visitor of the current thread.
     */
    public void logout() {
        SessionUtil.clean();
    }

    /**
     * Grant the permissions through a global role of the user.
     *
     * @param userName user name
     * @param permissions permissions
     */
    public void grantGlobally(final String userName, final String... permissions) {
        when(permissionService.getAuthPermByUserName(userName)).thenReturn(new HashSet<>(Arrays.asList(permissions)));
    }

    /**
     * Grant the permissions through a role bound to the user in the namespace.
     *
     * @param userName user name
     * @param namespaceId namespace id
     * @param permissions permissions
     */
    public void grantInNamespace(final String userName, final String namespaceId, final String... permissions) {
        final List<ResourceDO> buttons = Arrays.stream(permissions)
                .map(permission -> ResourceDO.builder().resourceType(ResourceTypeConstants.MENU_TYPE_2).perms(permission).build())
                .collect(Collectors.toList());
        when(resourceMapper.selectByUserNameAndNamespaceId(userName, namespaceId)).thenReturn(buttons);
    }

    /**
     * Verify how many times the grants of the user in the namespace were looked up.
     *
     * @param userName user name
     * @param namespaceId namespace id
     * @param expected expected number of lookups
     */
    public void verifyNamespaceLookups(final String userName, final String namespaceId, final int expected) {
        verify(resourceMapper, times(expected)).selectByUserNameAndNamespaceId(userName, namespaceId);
    }
}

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

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.config.properties.DashboardProperties;
import org.apache.shenyu.admin.mapper.ResourceMapper;
import org.apache.shenyu.admin.model.entity.ResourceDO;
import org.apache.shenyu.admin.service.PermissionService;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.apache.shenyu.common.constant.ResourceTypeConstants;
import org.apache.shiro.authz.Permission;
import org.apache.shiro.authz.UnauthorizedException;
import org.apache.shiro.authz.permission.WildcardPermission;
import org.springframework.stereotype.Service;

import java.util.Collection;
import java.util.HashSet;
import java.util.Objects;
import java.util.Set;
import java.util.function.Function;
import java.util.stream.Collectors;

/**
 * Resolves the permissions of the current user in a namespace.
 *
 * <p>The effective permissions are the permissions of the global roles bound in {@code user_role},
 * united with the permissions of the roles bound to the user in that namespace in {@code namespace_user_role}.
 * The global administrator is always permitted.
 */
@Service
public class NamespacePermissionResolver {

    private final PermissionService permissionService;

    private final ResourceMapper resourceMapper;

    private final DashboardProperties dashboardProperties;

    public NamespacePermissionResolver(final PermissionService permissionService,
                                       final ResourceMapper resourceMapper,
                                       final DashboardProperties dashboardProperties) {
        this.permissionService = permissionService;
        this.resourceMapper = resourceMapper;
        this.dashboardProperties = dashboardProperties;
    }

    /**
     * Get the effective permissions of the current user in the namespace.
     *
     * @param namespaceId namespace id
     * @return permissions of the global roles and of the roles bound in the namespace
     */
    public Set<String> getEffectivePermissions(final String namespaceId) {
        final String userName = SessionUtil.visitorName();
        final Set<String> permissions = new HashSet<>(permissionService.getAuthPermByUserName(userName));
        permissions.addAll(getNamespacePermissions(userName, namespaceId));
        return permissions;
    }

    /**
     * Whether the current user holds the permission in the namespace.
     *
     * @param namespaceId namespace id
     * @param permission permission
     * @return true if permitted
     */
    public boolean hasPermission(final String namespaceId, final String permission) {
        if (SessionUtil.isAdmin()) {
            return true;
        }
        return implies(getEffectivePermissions(namespaceId), permission);
    }

    /**
     * Whether the granted permissions imply the permission.
     *
     * @param grantedPermissions granted permissions
     * @param permission permission
     * @return true if implied
     */
    public static boolean implies(final Collection<String> grantedPermissions, final String permission) {
        // match as Shiro does for @RequiresPermissions, so a grant means the same in both checks
        final Permission required = new WildcardPermission(permission);
        return grantedPermissions.stream()
                .filter(StringUtils::isNotBlank)
                .anyMatch(granted -> new WildcardPermission(granted).implies(required));
    }

    /**
     * Require the current user to hold the permission in the namespace.
     *
     * @param namespaceId namespace id
     * @param permission permission
     * @throws UnauthorizedException if the user does not hold the permission
     */
    public void requirePermission(final String namespaceId, final String permission) {
        if (!hasPermission(namespaceId, permission)) {
            throw new UnauthorizedException("Subject does not have permission [" + permission + "] in namespace [" + namespaceId + "]");
        }
    }

    /**
     * Require the current user to hold the permission in every namespace the objects of one call belong to.
     *
     * <p>The grant of a global role covers every namespace, so it is looked at first, and each distinct
     * namespace is then resolved once. No namespace, or a blank one, stands for an object that could not
     * be resolved, which only the grant of a global role covers.
     *
     * @param namespaceIds namespace ids of the objects of the call
     * @param permission permission
     * @throws UnauthorizedException if the user does not hold the permission in one of the namespaces
     */
    public void requirePermission(final Collection<String> namespaceIds, final String permission) {
        if (SessionUtil.isAdmin()) {
            return;
        }
        final String userName = SessionUtil.visitorName();
        if (implies(permissionService.getAuthPermByUserName(userName), permission)) {
            return;
        }
        final Set<String> distinctNamespaceIds = new HashSet<>(namespaceIds);
        final boolean permitted = !distinctNamespaceIds.isEmpty() && distinctNamespaceIds.stream()
                .allMatch(namespaceId -> StringUtils.isNotBlank(namespaceId) && implies(getNamespacePermissions(userName, namespaceId), permission));
        if (!permitted) {
            throw new UnauthorizedException("Subject does not have permission [" + permission + "] in namespaces " + distinctNamespaceIds);
        }
    }

    /**
     * The namespace a stored object belongs to, for a permission check on it.
     *
     * <p>An object that does not exist has none, which leaves only the grant of a global role to permit the request.
     *
     * @param <T> the type of the stored object
     * @param stored the stored object, or none if it does not exist
     * @param namespaceOf reads the namespace of the stored object
     * @return the namespace id, or none for an object that does not exist
     */
    public static <T> String persistedNamespaceOf(final T stored, final Function<? super T, String> namespaceOf) {
        return Objects.isNull(stored) ? null : namespaceOf.apply(stored);
    }

    private Set<String> getNamespacePermissions(final String userName, final String namespaceId) {
        final boolean admin = SessionUtil.isAdmin();
        return resourceMapper.selectByUserNameAndNamespaceId(userName, namespaceId)
                .stream()
                // filter [Only the super administrator root user has the privileges]
                .filter(resource -> admin || !dashboardProperties.getOnlySuperAdminPermission().contains(resource.getPerms()))
                .filter(resource -> ResourceTypeConstants.MENU_TYPE_2.equals(resource.getResourceType()))
                .map(ResourceDO::getPerms)
                .collect(Collectors.toSet());
    }
}

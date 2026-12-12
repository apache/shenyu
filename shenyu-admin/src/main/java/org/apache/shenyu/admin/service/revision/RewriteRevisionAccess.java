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

package org.apache.shenyu.admin.service.revision;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.service.DataPermissionChecker;
import org.apache.shenyu.admin.service.NamespaceUserService;
import org.apache.shenyu.admin.service.permission.NamespacePermissionResolver;
import org.apache.shenyu.admin.utils.ResourceUtil;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shenyu.common.dto.RewriteRevisionData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shiro.authz.UnauthorizedException;
import org.springframework.stereotype.Component;

import java.util.Set;

/** Namespace and full-dataset authorization for an explicit Rewrite publication. */
@Component
public class RewriteRevisionAccess {

    private static final String ANONYMOUS_USER_ID = "-1";

    private final NamespaceUserService users;

    private final NamespacePermissionResolver permissions;

    private final DataPermissionChecker rows;

    public RewriteRevisionAccess(final NamespaceUserService users, final NamespacePermissionResolver permissions, final DataPermissionChecker rows) {
        this.users = users;
        this.permissions = permissions;
        this.rows = rows;
    }

    /**
     * Require namespace membership and permission to edit both sides of a Rewrite configuration.
     * @param namespaceId namespace being managed
     */
    public void requireOperator(final String namespaceId) {
        if (SessionUtil.isAdmin()) {
            return;
        }
        String userId = SessionUtil.visitorId();
        if (StringUtils.isBlank(userId) || ANONYMOUS_USER_ID.equals(userId) || !users.listNamespaceIdByUserId(userId).contains(namespaceId)) {
            throw new UnauthorizedException("Revision requires membership in this namespace");
        }
        Set<String> grants = permissions.getEffectivePermissions(namespaceId);
        if (NamespacePermissionResolver.implies(grants, "system:plugin:edit")) {
            return;
        }
        String rewrite = PluginEnum.REWRITE.getName();
        if (!NamespacePermissionResolver.implies(grants, ResourceUtil.buildPluginPermission(rewrite, AdminConstants.PLUGIN_TYPE_SELECTOR_EDIT))
                || !NamespacePermissionResolver.implies(grants, ResourceUtil.buildPluginPermission(rewrite, AdminConstants.PLUGIN_TYPE_RULE_EDIT))) {
            throw new UnauthorizedException("Revision requires edit permission on both Rewrite selectors and rules");
        }
    }

    /**
     * Require access to every affected selector and rule, including rows removed or restored by publication.
     * @param namespaceId namespace being managed
     * @param snapshot complete affected content
     */
    public void requireRows(final String namespaceId, final RewriteRevisionData snapshot) {
        if (!SessionUtil.isAdmin()) {
            snapshot.getSelectors().forEach(selector -> rows.requireSelectorReadable(selector.getId(), namespaceId));
            snapshot.getRules().forEach(rule -> rows.requireRuleReadable(rule.getId(), namespaceId));
        }
    }
}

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

package org.apache.shenyu.admin.service;

import org.apache.shenyu.admin.model.custom.UserInfo;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shiro.SecurityUtils;
import org.apache.shiro.authz.UnauthenticatedException;
import org.apache.shiro.authz.UnauthorizedException;
import org.apache.shiro.subject.Subject;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Isolation;
import org.springframework.transaction.annotation.Transactional;

import java.util.Collections;
import java.util.Set;
import java.util.function.Supplier;

/**
 * Applies dashboard and namespace permissions to graph operations.
 */
@Service
public class GraphAccessService {

    /** Permission required by graph mutations and the dashboard password policy. */
    public static final String EDIT = "system:graph:edit";

    private static final String VIEW = "system:graph:view";

    private final NamespaceUserService namespaceUsers;

    public GraphAccessService(final NamespaceUserService namespaceUsers) {
        this.namespaceUsers = namespaceUsers;
    }

    /**
     * Read a graph while the caller has a continuous membership grant.
     *
     * @param namespaceId graph namespace
     * @param query graph read
     * @param <T> result type
     * @return the authorized result
     */
    public <T> T read(final String namespaceId, final Supplier<T> query) {
        UserInfo user = requirePermission(VIEW);
        if (AdminConstants.ADMIN_NAME.equals(user.getUserName())) {
            return query.get();
        }
        Set<String> grants = namespaceUsers.findMembershipIds(namespaceId, user.getUserId());
        if (grants.isEmpty()) {
            throw new UnauthorizedException();
        }
        try {
            return query.get();
        } finally {
            // A fresh lookup also detects deletion and recreation under the same namespace ID.
            if (Collections.disjoint(grants, namespaceUsers.findMembershipIds(namespaceId, user.getUserId()))) {
                throw new UnauthorizedException();
            }
        }
    }

    /**
     * Hold the caller's membership lock until the graph write commits.
     * Graph reads must see commits made while the permission check waited for that lock.
     *
     * @param namespaceId graph namespace
     * @param command graph mutation
     * @param <T> result type
     * @return the committed result
     */
    @Transactional(isolation = Isolation.READ_COMMITTED, rollbackFor = Exception.class)
    public <T> T write(final String namespaceId, final Supplier<T> command) {
        UserInfo user = requirePermission(EDIT);
        if (!AdminConstants.ADMIN_NAME.equals(user.getUserName()) && !namespaceUsers.lockMembership(namespaceId, user.getUserId())) {
            throw new UnauthorizedException();
        }
        return command.get();
    }

    private UserInfo requirePermission(final String permission) {
        Subject subject = SecurityUtils.getSubject();
        if (!subject.isAuthenticated() || !(subject.getPrincipal() instanceof UserInfo user)) {
            throw new UnauthenticatedException("An authenticated dashboard user is required");
        }
        if (!subject.isPermitted(permission) && !(VIEW.equals(permission) && subject.isPermitted(EDIT))) {
            throw new UnauthorizedException();
        }
        return user;
    }
}

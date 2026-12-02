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

package org.apache.shenyu.admin.service.impl;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.config.AppAuthLifecycleProperties;
import org.apache.shenyu.admin.config.properties.JwtProperties;
import org.apache.shenyu.admin.config.properties.MachineAuthProperties;
import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.admin.model.vo.DashboardUserVO;
import org.apache.shenyu.admin.service.AppAuthAccessPolicy;
import org.apache.shenyu.admin.service.DashboardUserService;
import org.apache.shenyu.admin.service.MachineAccessPolicy;
import org.apache.shenyu.admin.service.PermissionService;
import org.apache.shenyu.admin.utils.JwtUtils;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shenyu.common.exception.ShenyuException;
import org.springframework.stereotype.Service;

import java.util.Objects;
import java.util.Optional;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;

/**
 * MachineAccessPolicy impl. Triple check on every machine-facing call: service identity
 * (whitelist of immutable userIds), machine capability permission and namespace membership.
 * Denies by default: unknown callers, missing permissions, non-members and any backend
 * failure on the membership index are rejections. Token validity itself is never cached
 * (the JWT signature and version are verified live per request), only the namespace
 * membership index is cached behind a bounded short TTL.
 */
@Service
public class MachineAccessPolicyImpl implements MachineAccessPolicy {

    private final MachineAuthProperties properties;

    private final AppAuthLifecycleProperties lifecycleProperties;

    private final AppAuthAccessPolicy appAuthAccessPolicy;

    private final MachineMembershipCache membershipCache;

    private final DashboardUserService dashboardUserService;

    private final PermissionService permissionService;

    private final JwtProperties jwtProperties;

    public MachineAccessPolicyImpl(final MachineAuthProperties properties,
                                   final AppAuthLifecycleProperties lifecycleProperties,
                                   final AppAuthAccessPolicy appAuthAccessPolicy,
                                   final MachineMembershipCache membershipCache,
                                   final DashboardUserService dashboardUserService,
                                   final PermissionService permissionService,
                                   final JwtProperties jwtProperties) {
        this.properties = properties;
        this.lifecycleProperties = lifecycleProperties;
        this.appAuthAccessPolicy = appAuthAccessPolicy;
        this.membershipCache = membershipCache;
        this.dashboardUserService = dashboardUserService;
        this.permissionService = permissionService;
        this.jwtProperties = jwtProperties;
    }

    @Override
    public void requireRegister(final String namespaceId) {
        requireContextScoped(PERMISSION_REGISTER, namespaceId);
    }

    @Override
    public void requireHeartbeat(final String namespaceId) {
        requireContextScoped(PERMISSION_HEARTBEAT, namespaceId);
    }

    @Override
    public void requireSync(final String namespaceId) {
        requireContextScoped(PERMISSION_SYNC, namespaceId);
    }

    @Override
    public boolean tryScopedHandshake(final String accessToken, final String namespaceId) {
        if (!properties.isEnabled() || StringUtils.isBlank(accessToken)) {
            return false;
        }
        final String userName;
        try {
            userName = JwtUtils.getIssuer(accessToken);
        } catch (Exception e) {
            throw new ShenyuException("machine auth handshake failed: token is invalid");
        }
        final DashboardUserVO user = dashboardUserService.findByUserName(userName);
        if (Objects.isNull(user)) {
            throw new ShenyuException("machine auth handshake failed: caller can not be found");
        }
        if (!Boolean.TRUE.equals(user.getEnabled())) {
            throw new ShenyuException("machine auth handshake failed: caller is disabled");
        }
        final String clientIdFromToken = JwtUtils.getClientId(accessToken);
        if (StringUtils.isNotEmpty(clientIdFromToken)
                && StringUtils.isNotEmpty(user.getClientId())
                && !StringUtils.equals(user.getClientId(), clientIdFromToken)) {
            throw new ShenyuException("machine auth handshake failed: clientId is invalid or does not match");
        }
        if (!JwtUtils.verifyToken(accessToken, jwtProperties.getSecretKey())) {
            throw new ShenyuException("machine auth handshake failed: token is error");
        }
        final long tokenVersion = JwtUtils.getTokenVersion(accessToken);
        final long currentTokenVersion = Optional.ofNullable(user.getTokenVersion()).orElse(JwtUtils.LEGACY_TOKEN_VERSION);
        if (tokenVersion != currentTokenVersion) {
            throw new ShenyuException("machine auth handshake failed: token has been revoked");
        }
        if (!hasCapability(user.getId(), userName, PERMISSION_SYNC)) {
            throw new ShenyuException("machine auth handshake failed: missing sync capability " + PERMISSION_SYNC);
        }
        requireMembership(user.getId(), namespaceId);
        return true;
    }

    private void requireContextScoped(final String permission, final String namespaceId) {
        if (!properties.isEnabled()) {
            return;
        }
        final String callerKey = appAuthAccessPolicy.requireServiceCaller(permission);
        requireMembership(callerKey, namespaceId);
    }

    private boolean hasCapability(final String userId, final String userName, final String permission) {
        if (AdminConstants.ADMIN_NAME.equals(userName)) {
            return true;
        }
        return lifecycleProperties.getServiceUserIds().contains(userId)
                && permissionService.getAuthPermByUserName(userName).contains(permission);
    }

    private void requireMembership(final String callerKey, final String namespaceId) {
        final String resolved = StringUtils.isBlank(namespaceId) ? SYS_DEFAULT_NAMESPACE_ID : namespaceId;
        if (!membershipCache.namespacesOf(callerKey).contains(resolved)) {
            throw new ShenyuAdminException("Machine auth check failed: caller is not a member of namespace " + resolved);
        }
    }
}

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

import org.apache.shenyu.admin.config.AppAuthLifecycleProperties;
import org.apache.shenyu.admin.config.properties.JwtProperties;
import org.apache.shenyu.admin.config.properties.MachineAuthProperties;
import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.admin.model.custom.UserInfo;
import org.apache.shenyu.admin.model.vo.DashboardUserVO;
import org.apache.shenyu.admin.service.AppAuthAccessPolicy;
import org.apache.shenyu.admin.service.DashboardUserService;
import org.apache.shenyu.admin.service.MachineAccessPolicy;
import org.apache.shenyu.admin.service.NamespaceUserService;
import org.apache.shenyu.admin.service.PermissionService;
import org.apache.shenyu.admin.utils.JwtUtils;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shiro.subject.Subject;
import org.apache.shiro.util.ThreadContext;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.util.Collections;
import java.util.HashSet;
import java.util.Set;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Deny matrix of the machine access policy: disabled flag is a no-op, otherwise service identity,
 * capability and namespace membership must all pass; the WebSocket handshake path validates the
 * dashboard token live (identity, enabled, clientId, signature, version) and never caches validity.
 */
class MachineAccessPolicyImplTest {

    private static final String SVC_USER_ID = "10001";

    private static final String SVC_USER_NAME = "svc-register";

    private static final String SECRET_KEY = "machine-auth-test-secret";

    private MachineAuthProperties properties;

    private AppAuthLifecycleProperties lifecycleProperties;

    private AppAuthAccessPolicy appAuthAccessPolicy;

    private DashboardUserService dashboardUserService;

    private PermissionService permissionService;

    private MachineMembershipCache membershipCache;

    private NamespaceUserService namespaceUserService;

    private MachineAccessPolicyImpl policy;

    private Subject subject;

    @BeforeEach
    void setUp() {
        properties = new MachineAuthProperties();
        properties.setEnabled(true);
        lifecycleProperties = new AppAuthLifecycleProperties();
        lifecycleProperties.setServiceUserIds(Collections.singletonList(SVC_USER_ID));
        appAuthAccessPolicy = mock(AppAuthAccessPolicy.class);
        dashboardUserService = mock(DashboardUserService.class);
        permissionService = mock(PermissionService.class);
        namespaceUserService = mock(NamespaceUserService.class);
        final org.springframework.beans.factory.ObjectProvider<NamespaceUserService> membershipProvider =
                mock(org.springframework.beans.factory.ObjectProvider.class);
        when(membershipProvider.getObject()).thenReturn(namespaceUserService);
        membershipCache = new MachineMembershipCache(new MachineAuthProperties(), membershipProvider);
        final JwtProperties jwtProperties = new JwtProperties();
        jwtProperties.setSecretKey(SECRET_KEY);
        policy = new MachineAccessPolicyImpl(properties, lifecycleProperties, appAuthAccessPolicy,
                membershipCache, dashboardUserService, permissionService, jwtProperties);

        subject = mock(Subject.class);
        ThreadContext.bind(subject);
    }

    @AfterEach
    void tearDown() {
        ThreadContext.unbindSubject();
        SessionUtil.setLocalVisitor(null);
    }

    private void loginAs(final String userId) {
        SessionUtil.setLocalVisitor(UserInfo.builder().userId(userId).userName("name-" + userId).build());
    }

    private void whitelistCaller() {
        when(appAuthAccessPolicy.requireServiceCaller(anyString())).thenReturn(SVC_USER_ID);
    }

    @Test
    void disabledFlagIsANoOp() {
        properties.setEnabled(false);
        // no whitelist, no Shiro subject, no membership: everything passes while disabled
        ThreadContext.unbindSubject();
        SessionUtil.setLocalVisitor(null);
        policy.requireRegister(null);
        policy.requireHeartbeat("any-ns");
        policy.requireSync("any-ns");
    }

    @Test
    void unknownServiceCallerIsRejected() {
        when(appAuthAccessPolicy.requireServiceCaller(anyString()))
                .thenThrow(new ShenyuAdminException("Service identity check failed"));
        assertThrows(ShenyuAdminException.class, () -> policy.requireRegister("ns-owned"));
    }

    @Test
    void nonMemberCallerIsRejected() {
        whitelistCaller();
        when(namespaceUserService.listNamespaceIdByUserId(SVC_USER_ID)).thenReturn(Collections.singletonList("ns-owned"));
        assertThrows(ShenyuAdminException.class, () -> policy.requireRegister("ns-other"));
    }

    @Test
    void blankNamespaceResolvesToTheDefaultNamespace() {
        whitelistCaller();
        when(namespaceUserService.listNamespaceIdByUserId(SVC_USER_ID))
                .thenReturn(Collections.singletonList(SYS_DEFAULT_NAMESPACE_ID));
        policy.requireRegister(null);
        policy.requireSync("");
    }

    @Test
    void memberCallerPassesEveryCapability() {
        whitelistCaller();
        when(namespaceUserService.listNamespaceIdByUserId(SVC_USER_ID))
                .thenReturn(Collections.singletonList("ns-owned"));
        policy.requireRegister("ns-owned");
        policy.requireHeartbeat("ns-owned");
        policy.requireSync("ns-owned");
    }

    @Test
    void membershipChangeIsVisibleImmediatelyAfterEviction() {
        whitelistCaller();
        when(namespaceUserService.listNamespaceIdByUserId(SVC_USER_ID)).thenReturn(Collections.emptyList());
        assertThrows(ShenyuAdminException.class, () -> policy.requireRegister("ns-granted"));
        when(namespaceUserService.listNamespaceIdByUserId(SVC_USER_ID)).thenReturn(Collections.singletonList("ns-granted"));
        membershipCache.evict(SVC_USER_ID);
        policy.requireRegister("ns-granted");
    }

    @Test
    void membershipLoadFailureDeniesInsteadOfAdmitting() {
        whitelistCaller();
        when(namespaceUserService.listNamespaceIdByUserId(anyString())).thenThrow(new RuntimeException("db down"));
        assertThrows(ShenyuAdminException.class, () -> policy.requireRegister("ns-owned"));
    }

    private String handshakeToken(final Long tokenVersion) {
        return JwtUtils.generateToken(SVC_USER_NAME, SECRET_KEY, "shenyu-sync", tokenVersion, 3600L);
    }

    private DashboardUserVO serviceUser(final Long tokenVersion) {
        DashboardUserVO user = new DashboardUserVO();
        user.setId(SVC_USER_ID);
        user.setUserName(SVC_USER_NAME);
        user.setEnabled(true);
        user.setClientId("shenyu-sync");
        user.setTokenVersion(tokenVersion);
        return user;
    }

    private Set<String> syncPermissions() {
        return new HashSet<>(Collections.singletonList(MachineAccessPolicy.PERMISSION_SYNC));
    }

    @Test
    void disabledHandshakeFallsBackToTheLegacyPath() {
        properties.setEnabled(false);
        assertEquals(false, policy.tryScopedHandshake("any-token", "ns-owned"));
    }

    @Test
    void handshakeWithoutTokenFallsBackToTheLegacyPath() {
        assertEquals(false, policy.tryScopedHandshake(null, "ns-owned"));
    }

    @Test
    void handshakeRejectsGarbageToken() {
        assertThrows(ShenyuException.class, () -> policy.tryScopedHandshake("garbage", "ns-owned"));
    }

    @Test
    void handshakeRejectsUnknownOrDisabledCaller() {
        when(dashboardUserService.findByUserName(SVC_USER_NAME)).thenReturn(null);
        assertThrows(ShenyuException.class, () -> policy.tryScopedHandshake(handshakeToken(0L), "ns-owned"));
        when(dashboardUserService.findByUserName(SVC_USER_NAME)).thenReturn(serviceUser(0L));
        when(dashboardUserService.findByUserName(SVC_USER_NAME)).thenAnswer(inv -> {
            DashboardUserVO user = serviceUser(0L);
            user.setEnabled(false);
            return user;
        });
        assertThrows(ShenyuException.class, () -> policy.tryScopedHandshake(handshakeToken(0L), "ns-owned"));
    }

    @Test
    void handshakeRejectsRevokedTokenVersion() {
        when(dashboardUserService.findByUserName(SVC_USER_NAME)).thenReturn(serviceUser(3L));
        assertThrows(ShenyuException.class, () -> policy.tryScopedHandshake(handshakeToken(0L), "ns-owned"));
    }

    @Test
    void handshakeRejectsMissingWhitelistOrCapability() {
        when(dashboardUserService.findByUserName(SVC_USER_NAME)).thenReturn(serviceUser(0L));
        lifecycleProperties.setServiceUserIds(Collections.emptyList());
        assertThrows(ShenyuException.class, () -> policy.tryScopedHandshake(handshakeToken(0L), "ns-owned"));
        lifecycleProperties.setServiceUserIds(Collections.singletonList(SVC_USER_ID));
        when(permissionService.getAuthPermByUserName(SVC_USER_NAME)).thenReturn(new HashSet<>());
        assertThrows(ShenyuException.class, () -> policy.tryScopedHandshake(handshakeToken(0L), "ns-owned"));
    }

    @Test
    void handshakeAcceptsWhitelistedCapableMember() {
        when(dashboardUserService.findByUserName(SVC_USER_NAME)).thenReturn(serviceUser(0L));
        when(permissionService.getAuthPermByUserName(SVC_USER_NAME)).thenReturn(syncPermissions());
        when(namespaceUserService.listNamespaceIdByUserId(SVC_USER_ID)).thenReturn(Collections.singletonList("ns-owned"));
        assertTrue(policy.tryScopedHandshake(handshakeToken(0L), "ns-owned"));
    }

    @Test
    void handshakeDeniesNonMemberNamespace() {
        when(dashboardUserService.findByUserName(SVC_USER_NAME)).thenReturn(serviceUser(0L));
        when(permissionService.getAuthPermByUserName(SVC_USER_NAME)).thenReturn(syncPermissions());
        when(namespaceUserService.listNamespaceIdByUserId(SVC_USER_ID)).thenReturn(Collections.singletonList("ns-owned"));
        assertThrows(ShenyuException.class, () -> policy.tryScopedHandshake(handshakeToken(0L), "ns-other"));
    }
}

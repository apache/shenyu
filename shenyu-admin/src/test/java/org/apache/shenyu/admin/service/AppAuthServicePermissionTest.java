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

import org.apache.shenyu.admin.exception.ValidFailException;
import org.apache.shenyu.admin.mapper.AppAuthMapper;
import org.apache.shenyu.admin.mapper.AppAuthRequestMapper;
import org.apache.shenyu.admin.mapper.AuthParamMapper;
import org.apache.shenyu.admin.mapper.AuthPathMapper;
import org.apache.shenyu.admin.model.dto.AppAuthDTO;
import org.apache.shenyu.admin.model.dto.AuthApplyDTO;
import org.apache.shenyu.admin.model.dto.AuthPathWarpDTO;
import org.apache.shenyu.admin.model.entity.AppAuthDO;
import org.apache.shenyu.admin.model.page.PageCondition;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.model.query.AppAuthQuery;
import org.apache.shenyu.admin.service.impl.AppAuthServiceImpl;
import org.apache.shenyu.admin.service.permission.NamespaceGrantsFixture;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shiro.authz.UnauthorizedException;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.api.function.Executable;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;
import org.springframework.context.ApplicationEventPublisher;

import java.util.Arrays;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * The namespace authorization of {@link AppAuthServiceImpl}.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class AppAuthServicePermissionTest {

    private static final String USER = "operator";

    private static final String NAMESPACE_A = "namespace-a";

    private static final String NAMESPACE_B = "namespace-b";

    private static final String AUTH_IN_A = "auth-a";

    private static final String OTHER_AUTH_IN_A = "auth-a2";

    private static final String AUTH_IN_B = "auth-b";

    private static final String MISSING_AUTH = "auth-missing";

    private static final String DELETE = "system:authen:delete";

    private static final String[] ALL_PERMISSIONS = {"system:authen:add", "system:authen:edit", "system:authen:editResourceDetails",
        "system:authen:list", DELETE, "system:authen:disable", "system:authen:open"};

    private final Map<String, AppAuthDO> stored = new HashMap<>();

    @Mock
    private AppAuthMapper appAuthMapper;

    @Mock
    private ApplicationEventPublisher eventPublisher;

    @Mock
    private AuthParamMapper authParamMapper;

    @Mock
    private AuthPathMapper authPathMapper;

    @Mock
    private AppAuthRequestMapper appAuthRequestMapper;

    private NamespaceGrantsFixture grants;

    private AppAuthServiceImpl appAuthService;

    @BeforeEach
    public void setUp() {
        grants = new NamespaceGrantsFixture();
        appAuthService = new AppAuthServiceImpl(appAuthMapper, eventPublisher, authParamMapper, authPathMapper, appAuthRequestMapper, grants.resolver());
        store(AUTH_IN_A, NAMESPACE_A);
        store(OTHER_AUTH_IN_A, NAMESPACE_A);
        store(AUTH_IN_B, NAMESPACE_B);
        when(appAuthMapper.selectById(anyString())).thenAnswer(invocation -> stored.get(invocation.<String>getArgument(0)));
        when(appAuthMapper.findByAppKey(anyString())).thenAnswer(invocation -> stored.get(idOf(invocation.getArgument(0))));
        when(appAuthMapper.selectByIds(anyList())).thenAnswer(invocation -> invocation.<List<String>>getArgument(0).stream()
                .distinct().map(stored::get).filter(Objects::nonNull).collect(Collectors.toList()));
        when(appAuthMapper.deleteByIds(anyList())).thenReturn(1);
        when(appAuthMapper.updateAppSecretByAppKey(anyString(), anyString())).thenReturn(1);
        grants.loginAs(USER);
    }

    @AfterEach
    public void tearDown() {
        grants.logout();
    }

    @Test
    public void userWithoutAnyGrantIsRefusedByEveryMigratedOperation() {
        assertAllRefused(AUTH_IN_A, NAMESPACE_A);
        assertAllRefused(AUTH_IN_B, NAMESPACE_B);
        assertAllRefused(MISSING_AUTH, null);
        assertThrows(UnauthorizedException.class, () -> appAuthService.delete(Collections.emptyList()));
        assertNothingWritten();
    }

    @Test
    public void grantOfAnotherPermissionIsRefused() {
        grants.grantGlobally(USER, "system:authen:modify", "system:meta:edit");
        grants.grantInNamespace(USER, NAMESPACE_A, "system:plugin:edit", "system:authen:modify");
        assertAllRefused(AUTH_IN_A, NAMESPACE_A);
        assertNothingWritten();
    }

    @Test
    public void namespaceGrantPermitsOnlyThatNamespace() {
        grants.grantInNamespace(USER, NAMESPACE_A, ALL_PERMISSIONS);

        assertAllPermitted(AUTH_IN_A, NAMESPACE_A);
        assertAllRefused(AUTH_IN_B, NAMESPACE_B);
        assertAllRefused(MISSING_AUTH, null);
        verify(appAuthMapper, never()).deleteByIds(ids(AUTH_IN_B));
    }

    @Test
    public void requestIsAuthorizedAgainstThePersistedNamespace() {
        grants.grantInNamespace(USER, NAMESPACE_A, ALL_PERMISSIONS);

        // the auth is stored in namespace B, whatever the request claims
        assertThrows(UnauthorizedException.class, () -> appAuthService.updateDetail(detail(AUTH_IN_B, NAMESPACE_A)));
        assertThrows(UnauthorizedException.class, () -> appAuthService.applyUpdate(apply(AUTH_IN_B, NAMESPACE_A)));
        verify(appAuthMapper, never()).updateSelective(any());
        // permitted by the grant of the persisted namespace, an update naming another namespace is rejected before anything is written
        assertThrows(ValidFailException.class, () -> appAuthService.updateDetail(detail(AUTH_IN_A, NAMESPACE_B)));
        assertThrows(ValidFailException.class, () -> appAuthService.applyUpdate(apply(AUTH_IN_A, NAMESPACE_B)));
        verify(appAuthMapper, never()).updateSelective(any());
        verify(authParamMapper, never()).save(any());
        verify(authPathMapper, never()).batchSave(any());
        verify(eventPublisher, never()).publishEvent(any());
    }

    @Test
    public void batchIsRefusedAsAWholeWhenOneAuthIsNotCovered() {
        grants.grantInNamespace(USER, NAMESPACE_A, ALL_PERMISSIONS);

        for (String uncovered : new String[] {AUTH_IN_B, MISSING_AUTH}) {
            assertThrows(UnauthorizedException.class, () -> appAuthService.delete(ids(AUTH_IN_A, uncovered)));
            assertThrows(UnauthorizedException.class, () -> appAuthService.enabled(ids(AUTH_IN_A, uncovered), false));
            assertThrows(UnauthorizedException.class, () -> appAuthService.opened(ids(AUTH_IN_A, uncovered), false));
        }
        // nothing is written for the auth the user is permitted on, not even the lifecycle marks of the delete
        verify(appAuthMapper, never()).deleteByIds(anyList());
        verify(appAuthMapper, never()).updateEnableBatch(anyList(), anyBoolean());
        verify(appAuthMapper, never()).batchUpdateAppAuth(anyList(), anyBoolean());
        verifyNoInteractions(appAuthRequestMapper, eventPublisher);
    }

    @Test
    public void batchResolvesEachNamespaceOnce() {
        grants.grantInNamespace(USER, NAMESPACE_A, ALL_PERMISSIONS);
        grants.grantInNamespace(USER, NAMESPACE_B, ALL_PERMISSIONS);

        assertEquals(1, appAuthService.delete(ids(AUTH_IN_A, OTHER_AUTH_IN_A, AUTH_IN_B, AUTH_IN_A)));

        grants.verifyNamespaceLookups(USER, NAMESPACE_A, 1);
        grants.verifyNamespaceLookups(USER, NAMESPACE_B, 1);
    }

    @Test
    public void globalGrantAndAdminAreNotLimitedToANamespace() {
        grants.grantGlobally(USER, ALL_PERMISSIONS);
        assertAllPermitted(AUTH_IN_A, NAMESPACE_A);
        assertAllPermitted(AUTH_IN_B, NAMESPACE_B);
        // a batch with an id that does not exist keeps the result it had under the global annotation
        assertDoesNotThrow(() -> appAuthService.delete(ids(AUTH_IN_A, MISSING_AUTH)));
        assertEquals(AdminConstants.ID_NOT_EXIST, appAuthService.enabled(ids(MISSING_AUTH), false));
        // an update of an auth that does not exist publishes nothing to the gateway
        clearInvocations(eventPublisher);
        assertEquals(AdminConstants.ID_NOT_EXIST, appAuthService.updateDetail(detail(MISSING_AUTH, NAMESPACE_A)).getMessage());
        verify(eventPublisher, never()).publishEvent(any());
        assertEquals(0, appAuthService.delete(Collections.emptyList()));

        grants.loginAs(AdminConstants.ADMIN_NAME);
        assertAllPermitted(AUTH_IN_A, NAMESPACE_A);
        assertAllPermitted(AUTH_IN_B, NAMESPACE_B);
    }

    private void assertAllPermitted(final String id, final String namespaceId) {
        operations(id, namespaceId).forEach(operation -> assertDoesNotThrow(operation));
    }

    private void assertAllRefused(final String id, final String namespaceId) {
        operations(id, namespaceId).forEach(operation -> assertThrows(UnauthorizedException.class, operation));
    }

    /**
     * One call of every service method behind a migrated endpoint.
     */
    private List<Executable> operations(final String id, final String namespaceId) {
        return Arrays.asList(
            () -> appAuthService.applyCreate(apply(null, namespaceId)),
            () -> appAuthService.applyUpdate(apply(id, namespaceId)),
            () -> appAuthService.updateAppSecretByAppKey(keyOf(id), "secret"),
            () -> appAuthService.listByPage(query(namespaceId)),
            () -> appAuthService.searchByCondition(query(namespaceId)),
            () -> appAuthService.searchByPage(new PageCondition<>(1, 10, query(namespaceId))),
            () -> appAuthService.searchByPageToPager(new PageCondition<>(1, 10, query(namespaceId))),
            () -> appAuthService.findById(id),
            () -> appAuthService.updateDetail(detail(id, namespaceId)),
            () -> appAuthService.detailPath(id),
            () -> appAuthService.updateDetailPath(paths(id)),
            () -> appAuthService.enabled(ids(id), false),
            () -> appAuthService.opened(ids(id), false),
            () -> appAuthService.delete(ids(id)));
    }

    private void assertNothingWritten() {
        verify(appAuthMapper, never()).insert(any());
        verify(appAuthMapper, never()).updateSelective(any());
        verify(appAuthMapper, never()).updateAppSecretByAppKey(anyString(), anyString());
        verify(appAuthMapper, never()).deleteByIds(anyList());
        verify(appAuthMapper, never()).updateEnableBatch(anyList(), anyBoolean());
        verify(appAuthMapper, never()).batchUpdateAppAuth(anyList(), anyBoolean());
        verify(appAuthMapper, never()).selectByQuery(any());
        verify(appAuthMapper, never()).selectByCondition(any());
        verifyNoInteractions(authParamMapper, authPathMapper, appAuthRequestMapper, eventPublisher);
    }

    private void store(final String id, final String namespaceId) {
        stored.put(id, AppAuthDO.builder().id(id).appKey(keyOf(id)).appSecret("secret").namespaceId(namespaceId).enabled(true).open(false).build());
    }

    private String keyOf(final String id) {
        return "key-of-" + id;
    }

    private String idOf(final String appKey) {
        return appKey.substring("key-of-".length());
    }

    private AuthApplyDTO apply(final String id, final String namespaceId) {
        final AuthApplyDTO apply = new AuthApplyDTO();
        apply.setAppKey(Objects.isNull(id) ? null : keyOf(id));
        apply.setAppName("orders");
        apply.setUserId("user");
        apply.setNamespaceId(namespaceId);
        return apply;
    }

    private AppAuthDTO detail(final String id, final String namespaceId) {
        final AppAuthDTO detail = new AppAuthDTO();
        detail.setId(id);
        detail.setAppKey(keyOf(id));
        detail.setAppSecret("secret");
        detail.setNamespaceId(namespaceId);
        return detail;
    }

    private AuthPathWarpDTO paths(final String id) {
        final AuthPathWarpDTO paths = new AuthPathWarpDTO();
        paths.setId(id);
        return paths;
    }

    private AppAuthQuery query(final String namespaceId) {
        final AppAuthQuery query = new AppAuthQuery();
        query.setNamespaceId(namespaceId);
        query.setPageParameter(new PageParameter(1, 10));
        return query;
    }

    private List<String> ids(final String... ids) {
        return Arrays.asList(ids);
    }
}

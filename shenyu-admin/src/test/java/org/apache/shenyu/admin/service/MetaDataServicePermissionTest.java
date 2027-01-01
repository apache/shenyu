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

import org.apache.shenyu.admin.mapper.MetaDataMapper;
import org.apache.shenyu.admin.model.dto.MetaDataDTO;
import org.apache.shenyu.admin.model.entity.MetaDataDO;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.model.query.MetaDataQuery;
import org.apache.shenyu.admin.model.vo.MetaDataVO;
import org.apache.shenyu.admin.service.impl.MetaDataServiceImpl;
import org.apache.shenyu.admin.service.permission.NamespaceGrantsFixture;
import org.apache.shenyu.admin.service.publish.MetaDataEventPublisher;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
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
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * The namespace authorization of {@link MetaDataServiceImpl}.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class MetaDataServicePermissionTest {

    private static final String USER = "operator";

    private static final String NAMESPACE_A = "namespace-a";

    private static final String NAMESPACE_B = "namespace-b";

    private static final String META_IN_A = "meta-a";

    private static final String META_IN_B = "meta-b";

    private static final String MISSING_META = "meta-missing";

    private static final String ADD = "system:meta:add";

    private static final String EDIT = "system:meta:edit";

    private static final String[] ALL_PERMISSIONS = {ADD, EDIT, "system:meta:delete", "system:meta:disable", "system:meta:list"};

    @Mock
    private MetaDataMapper metaDataMapper;

    @Mock
    private ApplicationEventPublisher eventPublisher;

    @Mock
    private MetaDataEventPublisher publisher;

    private NamespaceGrantsFixture grants;

    private MetaDataServiceImpl metaDataService;

    @BeforeEach
    public void setUp() {
        grants = new NamespaceGrantsFixture();
        metaDataService = new MetaDataServiceImpl(metaDataMapper, eventPublisher, publisher, grants.resolver());
        final MetaDataDO metaInA = MetaDataDO.builder().id(META_IN_A).namespaceId(NAMESPACE_A).enabled(true).build();
        final MetaDataDO metaInB = MetaDataDO.builder().id(META_IN_B).namespaceId(NAMESPACE_B).enabled(true).build();
        when(metaDataMapper.selectById(META_IN_A)).thenReturn(metaInA);
        when(metaDataMapper.selectById(META_IN_B)).thenReturn(metaInB);
        when(metaDataMapper.selectByIdListAndNamespaceId(anyList(), eq(NAMESPACE_A))).thenReturn(Collections.singletonList(metaInA));
        when(metaDataMapper.selectByIdListAndNamespaceId(anyList(), eq(NAMESPACE_B))).thenReturn(Collections.singletonList(metaInB));
        // an unstubbed Boolean answers false, which the service reads as a path that is taken
        when(metaDataMapper.pathExisted(any(), any())).thenReturn(null);
        when(metaDataMapper.pathExistedExclude(any(), any(), anyList())).thenReturn(null);
        when(metaDataMapper.insert(any())).thenReturn(1);
        when(metaDataMapper.update(any())).thenReturn(1);
        when(metaDataMapper.deleteByIdListAndNamespaceId(anyList(), any())).thenReturn(1);
        when(metaDataMapper.updateEnableBatch(anyList(), anyBoolean())).thenReturn(1);
        grants.loginAs(USER);
    }

    @AfterEach
    public void tearDown() {
        grants.logout();
    }

    @Test
    public void userWithoutAnyGrantIsRefusedByEveryMigratedOperation() {
        for (String namespaceId : new String[] {NAMESPACE_A, NAMESPACE_B, null}) {
            assertAllRefused(namespaceId);
        }
        assertNothingWritten();
    }

    @Test
    public void grantOfAnotherPermissionIsRefused() {
        grants.grantGlobally(USER, "system:plugin:edit");
        grants.grantInNamespace(USER, NAMESPACE_A, "system:authen:edit", "system:plugin:delete");
        assertAllRefused(NAMESPACE_A);
        assertNothingWritten();
    }

    @Test
    public void namespaceGrantPermitsOnlyThatNamespace() {
        grants.grantInNamespace(USER, NAMESPACE_A, ALL_PERMISSIONS);

        assertAllPermitted(NAMESPACE_A, META_IN_A);
        assertAllRefused(NAMESPACE_B);
        verify(metaDataMapper).deleteByIdListAndNamespaceId(ids(META_IN_A), NAMESPACE_A);
        verify(metaDataMapper, never()).deleteByIdListAndNamespaceId(anyList(), eq(NAMESPACE_B));
    }

    @Test
    public void createAndUpdateNeedTheirOwnGrant() {
        grants.grantInNamespace(USER, NAMESPACE_A, ADD);
        assertEquals(ShenyuResultMessage.CREATE_SUCCESS, metaDataService.createOrUpdate(dto(null, NAMESPACE_A)));
        assertThrows(UnauthorizedException.class, () -> metaDataService.createOrUpdate(dto(META_IN_A, NAMESPACE_A)));

        grants.grantInNamespace(USER, NAMESPACE_A, EDIT);
        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, metaDataService.createOrUpdate(dto(META_IN_A, NAMESPACE_A)));
        assertThrows(UnauthorizedException.class, () -> metaDataService.createOrUpdate(dto(" ", NAMESPACE_A)));
    }

    @Test
    public void updateAndDetailAreAuthorizedAgainstThePersistedNamespace() {
        grants.grantInNamespace(USER, NAMESPACE_A, ALL_PERMISSIONS);

        // the metadata is stored in namespace B, whatever the request claims
        assertThrows(UnauthorizedException.class, () -> metaDataService.createOrUpdate(dto(META_IN_B, NAMESPACE_A)));
        assertThrows(UnauthorizedException.class, () -> metaDataService.findById(META_IN_B));
        verify(metaDataMapper, never()).update(any());
        // permitted by the grant of the persisted namespace, an update naming another namespace is rejected before anything is read there
        assertEquals(ShenyuResultMessage.METADATA_NAMESPACE_MISMATCH, metaDataService.createOrUpdate(dto(META_IN_A, NAMESPACE_B)));
        verify(metaDataMapper, never()).pathExistedExclude(any(), any(), any());
        assertNothingWritten();
    }

    @Test
    public void missingMetadataIsOnlyReachedThroughAGlobalGrant() {
        grants.grantInNamespace(USER, NAMESPACE_A, ALL_PERMISSIONS);
        assertThrows(UnauthorizedException.class, () -> metaDataService.findById(MISSING_META));
        assertThrows(UnauthorizedException.class, () -> metaDataService.createOrUpdate(dto(MISSING_META, NAMESPACE_A)));

        grants.grantGlobally(USER, ALL_PERMISSIONS);
        assertEquals(new MetaDataVO(), metaDataService.findById(MISSING_META));
        assertEquals(AdminConstants.ID_NOT_EXIST, metaDataService.createOrUpdate(dto(MISSING_META, NAMESPACE_A)));
        verify(metaDataMapper, never()).pathExistedExclude(any(), any(), any());
        assertNothingWritten();
    }

    @Test
    public void listWithoutNamespaceIsOnlyPermittedByAGlobalGrant() {
        grants.grantInNamespace(USER, NAMESPACE_A, ALL_PERMISSIONS);
        assertDoesNotThrow(() -> metaDataService.listByPage(query(NAMESPACE_A)));
        assertThrows(UnauthorizedException.class, () -> metaDataService.listByPage(query(null)));
        assertThrows(UnauthorizedException.class, () -> metaDataService.listByPage(query("")));

        grants.grantGlobally(USER, "system:meta:list");
        assertDoesNotThrow(() -> metaDataService.listByPage(query(null)));
    }

    @Test
    public void globalGrantAndAdminAreNotLimitedToANamespace() {
        grants.grantGlobally(USER, ALL_PERMISSIONS);
        assertAllPermitted(NAMESPACE_A, META_IN_A);
        assertAllPermitted(NAMESPACE_B, META_IN_B);
        grants.loginAs(AdminConstants.ADMIN_NAME);
        assertAllPermitted(NAMESPACE_A, META_IN_A);
        assertAllPermitted(NAMESPACE_B, META_IN_B);
    }

    @Test
    public void apiDocCleanupIsNotAuthorized() {
        assertEquals(1, metaDataService.deleteForApiDoc(ids(META_IN_A), NAMESPACE_A));
        verify(metaDataMapper).deleteByIdListAndNamespaceId(ids(META_IN_A), NAMESPACE_A);
    }

    private void assertAllPermitted(final String namespaceId, final String id) {
        assertDoesNotThrow(() -> metaDataService.createOrUpdate(dto(null, namespaceId)));
        assertDoesNotThrow(() -> metaDataService.createOrUpdate(dto(id, namespaceId)));
        assertDoesNotThrow(() -> metaDataService.findById(id));
        assertDoesNotThrow(() -> metaDataService.listByPage(query(namespaceId)));
        assertDoesNotThrow(() -> metaDataService.enabledByIdsAndNamespaceId(ids(id), false, namespaceId));
        assertDoesNotThrow(() -> metaDataService.deleteByIdsAndNamespaceId(ids(id), namespaceId));
    }

    private void assertAllRefused(final String namespaceId) {
        final String id = NAMESPACE_A.equals(namespaceId) ? META_IN_A : META_IN_B;
        final List<Executable> operations = Arrays.asList(
            () -> metaDataService.createOrUpdate(dto(null, namespaceId)),
            () -> metaDataService.createOrUpdate(dto(id, namespaceId)),
            () -> metaDataService.findById(id),
            () -> metaDataService.listByPage(query(namespaceId)),
            () -> metaDataService.enabledByIdsAndNamespaceId(ids(META_IN_A, META_IN_B), false, namespaceId),
            () -> metaDataService.deleteByIdsAndNamespaceId(ids(META_IN_A, META_IN_B), namespaceId));
        operations.forEach(operation -> assertThrows(UnauthorizedException.class, operation));
    }

    private void assertNothingWritten() {
        verify(metaDataMapper, never()).insert(any());
        verify(metaDataMapper, never()).update(any());
        verify(metaDataMapper, never()).updateEnableBatch(anyList(), anyBoolean());
        verify(metaDataMapper, never()).deleteByIdListAndNamespaceId(anyList(), any());
        verify(metaDataMapper, never()).selectByQuery(any());
        verifyNoInteractions(eventPublisher, publisher);
    }

    private MetaDataDTO dto(final String id, final String namespaceId) {
        final MetaDataDTO dto = new MetaDataDTO();
        dto.setId(id);
        dto.setPath("/path");
        dto.setServiceName("service");
        dto.setMethodName("method");
        dto.setNamespaceId(namespaceId);
        return dto;
    }

    private MetaDataQuery query(final String namespaceId) {
        return new MetaDataQuery("/path", new PageParameter(1, 10), namespaceId);
    }

    private List<String> ids(final String... ids) {
        return Arrays.asList(ids);
    }
}

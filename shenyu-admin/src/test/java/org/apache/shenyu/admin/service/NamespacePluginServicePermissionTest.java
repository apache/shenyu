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

import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.admin.mapper.NamespacePluginRelMapper;
import org.apache.shenyu.admin.mapper.PluginHandleMapper;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.mapper.SelectorMapper;
import org.apache.shenyu.admin.model.dto.NamespacePluginDTO;
import org.apache.shenyu.admin.model.entity.PluginDO;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.model.query.NamespacePluginQuery;
import org.apache.shenyu.admin.model.vo.NamespacePluginVO;
import org.apache.shenyu.admin.service.impl.NamespacePluginServiceImpl;
import org.apache.shenyu.admin.service.permission.NamespaceGrantsFixture;
import org.apache.shenyu.admin.validation.validator.DivideProfileValidator;
import org.apache.shenyu.admin.service.publish.NamespacePluginEventPublisher;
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

import java.util.Arrays;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * The namespace authorization of {@link NamespacePluginServiceImpl}.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class NamespacePluginServicePermissionTest {

    private static final String USER = "operator";

    private static final String NAMESPACE_A = "namespace-a";

    private static final String NAMESPACE_B = "namespace-b";

    private static final String RELATION_IN_A = "relation-a";

    private static final String RELATION_IN_B = "relation-b";

    private static final String MISSING_RELATION = "relation-missing";

    private static final String PLUGIN_ID = "plugin-id";

    private static final String LIST = "system:plugin:list";

    private static final String[] WRITE_PERMISSIONS = {"system:plugin:edit", "system:plugin:delete", "system:plugin:disable"};

    @Mock
    private NamespacePluginRelMapper namespacePluginRelMapper;

    @Mock
    private NamespacePluginEventPublisher namespacePluginEventPublisher;

    @Mock
    private PluginMapper pluginMapper;

    @Mock
    private SelectorMapper selectorMapper;

    @Mock
    private PluginHandleMapper pluginHandleMapper;

    @Mock
    private DivideProfileValidator divideProfiles;

    private NamespaceGrantsFixture grants;

    private NamespacePluginServiceImpl namespacePluginService;

    @BeforeEach
    public void setUp() {
        grants = new NamespaceGrantsFixture();
        namespacePluginService = new NamespacePluginServiceImpl(namespacePluginRelMapper, namespacePluginEventPublisher,
                pluginMapper, selectorMapper, pluginHandleMapper, divideProfiles, grants.resolver());
        final NamespacePluginVO relationInA = relation(RELATION_IN_A, NAMESPACE_A);
        final NamespacePluginVO relationInB = relation(RELATION_IN_B, NAMESPACE_B);
        when(namespacePluginRelMapper.selectById(RELATION_IN_A)).thenReturn(relationInA);
        when(namespacePluginRelMapper.selectById(RELATION_IN_B)).thenReturn(relationInB);
        when(namespacePluginRelMapper.selectByIds(anyList())).thenReturn(Arrays.asList(relationInA, relationInB));
        for (NamespacePluginVO relation : List.of(relationInA, relationInB)) {
            final String namespaceId = relation.getNamespaceId();
            when(namespacePluginRelMapper.selectByNamespaceId(namespaceId)).thenReturn(List.of(relation));
            when(namespacePluginRelMapper.selectAllByNamespaceId(namespaceId)).thenReturn(List.of(relation));
            when(namespacePluginRelMapper.selectByQuery(query(namespaceId))).thenReturn(List.of(relation));
        }
        when(namespacePluginRelMapper.insertSelective(any())).thenReturn(1);
        when(namespacePluginRelMapper.updateSelective(any())).thenReturn(1);
        when(namespacePluginRelMapper.deleteByIds(anyList())).thenReturn(1);
        final PluginDO plugin = new PluginDO();
        plugin.setId(PLUGIN_ID);
        plugin.setName("divide");
        when(pluginMapper.selectById(PLUGIN_ID)).thenReturn(plugin);
        when(pluginMapper.selectByIds(ids(PLUGIN_ID))).thenReturn(List.of(plugin));
        grants.loginAs(USER);
    }

    @AfterEach
    public void tearDown() {
        grants.logout();
    }

    @Test
    public void namespaceListGrantAllowsOnlyReadsInThatNamespace() {
        grants.grantInNamespace(USER, NAMESPACE_A, LIST);
        assertReadsRefused(NAMESPACE_B);
        assertReadsPermitted(NAMESPACE_A);
        assertAllRefused(NAMESPACE_A);
        assertNothingWritten();
    }

    @Test
    public void readsWithoutListPermissionAreRefusedBeforeQueryingPlugins() {
        assertReadsRefused(NAMESPACE_A);
        grants.grantInNamespace(USER, NAMESPACE_A, "system:plugin:edit");
        assertReadsRefused(NAMESPACE_A);
    }

    @Test
    public void globalListGrantAndAdminCanReadBothNamespaces() {
        grants.grantGlobally(USER, LIST);
        assertReadsPermitted(NAMESPACE_A);
        assertReadsPermitted(NAMESPACE_B);
        grants.loginAs(AdminConstants.ADMIN_NAME);
        assertReadsPermitted(NAMESPACE_A);
        assertReadsPermitted(NAMESPACE_B);
    }

    @Test
    public void internalListDoesNotRequireADashboardUser() {
        grants.logout();
        assertEquals(NAMESPACE_A, namespacePluginService.listAll(NAMESPACE_A).get(0).getNamespaceId());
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
        grants.grantGlobally(USER, LIST);
        grants.grantInNamespace(USER, NAMESPACE_A, LIST, "system:meta:edit");
        assertAllRefused(NAMESPACE_A);
        assertNothingWritten();
    }

    @Test
    public void namespaceGrantPermitsOnlyThatNamespace() {
        grants.grantInNamespace(USER, NAMESPACE_A, WRITE_PERMISSIONS);

        assertSame(namespacePluginRelMapper.selectById(RELATION_IN_A), namespacePluginService.findDetailById(RELATION_IN_A));
        assertDoesNotThrow(() -> namespacePluginService.create(NAMESPACE_A, PLUGIN_ID));
        assertDoesNotThrow(() -> namespacePluginService.update(dto(RELATION_IN_A, NAMESPACE_A)));
        assertDoesNotThrow(() -> namespacePluginService.delete(ids(RELATION_IN_A), NAMESPACE_A));
        assertDoesNotThrow(() -> namespacePluginService.enabled(ids(RELATION_IN_A), false, NAMESPACE_A));
        assertDoesNotThrow(() -> namespacePluginService.enabled(NAMESPACE_A, ids(PLUGIN_ID), false));

        assertAllRefused(NAMESPACE_B);
        verify(namespacePluginRelMapper).deleteByIds(ids(RELATION_IN_A));
        verify(namespacePluginRelMapper).updateEnableByIdList(ids(RELATION_IN_A), false);
    }

    @Test
    public void updateIsAuthorizedAgainstThePersistedNamespace() {
        grants.grantInNamespace(USER, NAMESPACE_A, WRITE_PERMISSIONS);

        // the relation is stored in namespace B, whatever the request claims
        assertThrows(UnauthorizedException.class, () -> namespacePluginService.update(dto(RELATION_IN_B, NAMESPACE_A)));
        assertThrows(UnauthorizedException.class, () -> namespacePluginService.findDetailById(RELATION_IN_B));
        // once authorized, a request naming another namespace is rejected as it was before
        assertThrows(ShenyuAdminException.class, () -> namespacePluginService.update(dto(RELATION_IN_A, NAMESPACE_B)));
        verify(namespacePluginRelMapper, never()).updateSelective(any());
    }

    @Test
    public void batchOnlyTouchesTheRequestedNamespaceAsBefore() {
        grants.grantInNamespace(USER, NAMESPACE_A, WRITE_PERMISSIONS);

        namespacePluginService.delete(ids(RELATION_IN_A, RELATION_IN_B), NAMESPACE_A);
        namespacePluginService.enabled(ids(RELATION_IN_A, RELATION_IN_B), false, NAMESPACE_A);

        verify(namespacePluginRelMapper).deleteByIds(ids(RELATION_IN_A));
        verify(namespacePluginRelMapper).updateEnableByIdList(ids(RELATION_IN_A), false);
        assertThrows(UnauthorizedException.class, () -> namespacePluginService.delete(ids(RELATION_IN_A, RELATION_IN_B), NAMESPACE_B));
    }

    @Test
    public void missingRelationIsOnlyReachedThroughAGlobalGrant() {
        grants.grantInNamespace(USER, NAMESPACE_A, WRITE_PERMISSIONS);
        assertThrows(UnauthorizedException.class, () -> namespacePluginService.findDetailById(MISSING_RELATION));
        assertThrows(UnauthorizedException.class, () -> namespacePluginService.update(dto(MISSING_RELATION, NAMESPACE_A)));

        grants.grantGlobally(USER, WRITE_PERMISSIONS);
        assertNull(namespacePluginService.findDetailById(MISSING_RELATION));
        assertThrows(ShenyuAdminException.class, () -> namespacePluginService.update(dto(MISSING_RELATION, NAMESPACE_A)));
    }

    @Test
    public void globalGrantAndAdminAreNotLimitedToANamespace() {
        grants.grantGlobally(USER, WRITE_PERMISSIONS);
        assertAllPermitted();
        grants.loginAs(AdminConstants.ADMIN_NAME);
        assertAllPermitted();
    }

    @Test
    public void internalLookupIsNotAuthorized() {
        assertSame(namespacePluginRelMapper.selectById(RELATION_IN_A), namespacePluginService.findById(RELATION_IN_A));
    }

    private NamespacePluginQuery query(final String namespaceId) {
        return new NamespacePluginQuery(null, null, new PageParameter(1, 1), namespaceId);
    }

    private void assertReadsPermitted(final String namespaceId) {
        assertEquals(namespaceId, namespacePluginService.listByPage(query(namespaceId)).getDataList().get(0).getNamespaceId());
        assertEquals(namespaceId, namespacePluginService.listAllForUser(namespaceId).get(0).getNamespaceId());
        assertEquals(PLUGIN_ID, namespacePluginService.activePluginSnapshot(namespaceId).get(0).getId());
        assertEquals(PLUGIN_ID, namespacePluginService.listByNamespace(namespaceId).get(0).getId());
    }

    private void assertReadsRefused(final String namespaceId) {
        assertThrows(UnauthorizedException.class, () -> namespacePluginService.listByPage(query(namespaceId)));
        assertThrows(UnauthorizedException.class, () -> namespacePluginService.listAllForUser(namespaceId));
        assertThrows(UnauthorizedException.class, () -> namespacePluginService.activePluginSnapshot(namespaceId));
        assertThrows(UnauthorizedException.class, () -> namespacePluginService.listByNamespace(namespaceId));
        verifyNoInteractions(namespacePluginRelMapper, pluginMapper, selectorMapper, pluginHandleMapper);
    }

    private void assertAllPermitted() {
        for (String relationId : new String[] {RELATION_IN_A, RELATION_IN_B}) {
            final String namespaceId = namespacePluginRelMapper.selectById(relationId).getNamespaceId();
            assertDoesNotThrow(() -> namespacePluginService.findDetailById(relationId));
            assertDoesNotThrow(() -> namespacePluginService.create(namespaceId, PLUGIN_ID));
            assertDoesNotThrow(() -> namespacePluginService.update(dto(relationId, namespaceId)));
            assertDoesNotThrow(() -> namespacePluginService.delete(ids(relationId), namespaceId));
            assertDoesNotThrow(() -> namespacePluginService.enabled(ids(relationId), false, namespaceId));
            assertDoesNotThrow(() -> namespacePluginService.enabled(namespaceId, ids(PLUGIN_ID), false));
        }
        // a request without a namespace keeps the result it had under the global annotation
        assertDoesNotThrow(() -> namespacePluginService.enabled(ids(RELATION_IN_A), false, null));
    }

    private void assertAllRefused(final String namespaceId) {
        final String relationId = NAMESPACE_A.equals(namespaceId) ? RELATION_IN_A : RELATION_IN_B;
        final List<Executable> operations = Arrays.asList(
            () -> namespacePluginService.create(namespaceId, PLUGIN_ID),
            () -> namespacePluginService.delete(ids(RELATION_IN_A, RELATION_IN_B), namespaceId),
            () -> namespacePluginService.enabled(ids(RELATION_IN_A, RELATION_IN_B), false, namespaceId),
            () -> namespacePluginService.enabled(namespaceId, ids(PLUGIN_ID), false),
            () -> namespacePluginService.findDetailById(relationId),
            () -> namespacePluginService.update(dto(relationId, namespaceId)));
        operations.forEach(operation -> assertThrows(UnauthorizedException.class, operation));
    }

    private void assertNothingWritten() {
        verify(namespacePluginRelMapper, never()).insertSelective(any());
        verify(namespacePluginRelMapper, never()).updateSelective(any());
        verify(namespacePluginRelMapper, never()).deleteByIds(anyList());
        verify(namespacePluginRelMapper, never()).updateEnableByIdList(anyList(), anyBoolean());
        verify(namespacePluginRelMapper, never()).updateEnableByNamespaceIdAndPluginIdList(anyString(), anyList(), anyBoolean());
        verifyNoInteractions(namespacePluginEventPublisher);
    }

    private NamespacePluginVO relation(final String id, final String namespaceId) {
        final NamespacePluginVO relation = new NamespacePluginVO();
        relation.setId(id);
        relation.setPluginId(PLUGIN_ID);
        relation.setNamespaceId(namespaceId);
        relation.setName("divide");
        relation.setEnabled(true);
        return relation;
    }

    private NamespacePluginDTO dto(final String id, final String namespaceId) {
        final NamespacePluginDTO dto = new NamespacePluginDTO();
        dto.setId(id);
        dto.setPluginId(PLUGIN_ID);
        dto.setNamespaceId(namespaceId);
        dto.setName("divide");
        dto.setConfig("{}");
        return dto;
    }

    private List<String> ids(final String... ids) {
        return Arrays.asList(ids);
    }
}

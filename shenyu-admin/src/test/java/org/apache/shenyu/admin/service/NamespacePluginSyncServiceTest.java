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

import org.apache.shenyu.admin.model.vo.NamespacePluginVO;
import org.apache.shenyu.admin.service.permission.NamespaceGrantsFixture;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shiro.authz.UnauthorizedException;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link NamespacePluginSyncService}.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class NamespacePluginSyncServiceTest {

    private static final String USER = "operator";

    private static final String NAMESPACE_A = "namespace-a";

    private static final String NAMESPACE_B = "namespace-b";

    private static final String MISSING_NAMESPACE = "namespace-missing";

    private static final String RELATION_IN_A = "relation-a";

    private static final String RELATION_IN_B = "relation-b";

    private static final String MISSING_RELATION = "relation-missing";

    private static final String MODIFY = "system:plugin:modify";

    @Mock
    private SyncDataService syncDataService;

    @Mock
    private NamespacePluginService namespacePluginService;

    private NamespaceGrantsFixture grants;

    private NamespacePluginSyncService namespacePluginSyncService;

    @BeforeEach
    public void setUp() {
        grants = new NamespaceGrantsFixture();
        namespacePluginSyncService = new NamespacePluginSyncService(syncDataService, namespacePluginService, grants.resolver());
        when(namespacePluginService.findById(RELATION_IN_A)).thenReturn(relation(RELATION_IN_A, NAMESPACE_A));
        when(namespacePluginService.findById(RELATION_IN_B)).thenReturn(relation(RELATION_IN_B, NAMESPACE_B));
        when(syncDataService.syncAllByNamespaceId(DataEventTypeEnum.REFRESH, NAMESPACE_A)).thenReturn(true);
        when(syncDataService.syncPluginData(RELATION_IN_A)).thenReturn(true);
        grants.loginAs(USER);
    }

    @AfterEach
    public void tearDown() {
        grants.logout();
    }

    @Test
    public void userWithoutTheGrantIsRefused() {
        grants.grantGlobally(USER, "system:plugin:edit");
        assertThrows(UnauthorizedException.class, () -> namespacePluginSyncService.syncAll(NAMESPACE_A));
        assertThrows(UnauthorizedException.class, () -> namespacePluginSyncService.syncAll(null));
        assertThrows(UnauthorizedException.class, () -> namespacePluginSyncService.syncPluginData(RELATION_IN_A));
        assertThrows(UnauthorizedException.class, () -> namespacePluginSyncService.syncPluginData(MISSING_RELATION));
        verifyNoInteractions(syncDataService);
    }

    @Test
    public void namespaceGrantPermitsOnlyThatNamespace() {
        grants.grantInNamespace(USER, NAMESPACE_A, MODIFY);

        assertTrue(namespacePluginSyncService.syncAll(NAMESPACE_A));
        assertTrue(namespacePluginSyncService.syncPluginData(RELATION_IN_A));
        assertThrows(UnauthorizedException.class, () -> namespacePluginSyncService.syncAll(NAMESPACE_B));
        // the namespace is the one the relation is stored in
        assertThrows(UnauthorizedException.class, () -> namespacePluginSyncService.syncPluginData(RELATION_IN_B));
        assertThrows(UnauthorizedException.class, () -> namespacePluginSyncService.syncPluginData(MISSING_RELATION));
        verify(syncDataService).syncAllByNamespaceId(DataEventTypeEnum.REFRESH, NAMESPACE_A);
        verify(syncDataService).syncPluginData(RELATION_IN_A);
    }

    @Test
    public void globalGrantAndAdminKeepTheResultTheyHad() {
        grants.grantGlobally(USER, MODIFY);
        assertTrue(namespacePluginSyncService.syncAll(NAMESPACE_A));
        assertFalse(namespacePluginSyncService.syncAll(NAMESPACE_B));
        assertFalse(namespacePluginSyncService.syncPluginData(MISSING_RELATION));

        grants.loginAs(AdminConstants.ADMIN_NAME);
        assertTrue(namespacePluginSyncService.syncPluginData(RELATION_IN_A));
        assertFalse(namespacePluginSyncService.syncPluginData(RELATION_IN_B));
    }

    /**
     * A namespace that does not exist has no namespace grant, so only a global grant reaches the sync,
     * which keeps the result the sync gives for that namespace.
     */
    @Test
    public void syncOfAMissingNamespaceIsPermittedOnlyByAGlobalGrant() {
        grants.grantInNamespace(USER, NAMESPACE_A, MODIFY);
        assertThrows(UnauthorizedException.class, () -> namespacePluginSyncService.syncAll(MISSING_NAMESPACE));
        verifyNoInteractions(syncDataService);

        grants.grantGlobally(USER, MODIFY);
        when(syncDataService.syncAllByNamespaceId(DataEventTypeEnum.REFRESH, MISSING_NAMESPACE)).thenReturn(true);
        assertTrue(namespacePluginSyncService.syncAll(MISSING_NAMESPACE));
        verify(syncDataService).syncAllByNamespaceId(DataEventTypeEnum.REFRESH, MISSING_NAMESPACE);
    }

    private NamespacePluginVO relation(final String id, final String namespaceId) {
        final NamespacePluginVO relation = new NamespacePluginVO();
        relation.setId(id);
        relation.setNamespaceId(namespaceId);
        return relation;
    }
}

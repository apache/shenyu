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

package org.apache.shenyu.admin.controller;

import org.apache.shenyu.admin.model.vo.NamespacePluginVO;
import org.apache.shenyu.admin.service.NamespacePluginService;
import org.apache.shenyu.admin.service.NamespacePluginSyncService;
import org.apache.shenyu.admin.service.SyncDataService;
import org.apache.shenyu.admin.service.permission.NamespacePermissionResolver;
import org.apache.shiro.authz.UnauthorizedException;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link NamespacePluginController}.
 */
public final class NamespacePluginControllerTest {

    @Test
    public void shouldRequireModifyPermissionForSyncPluginData() {
        final NamespacePluginService namespacePluginService = mock(NamespacePluginService.class);
        final SyncDataService syncDataService = mock(SyncDataService.class);
        final NamespacePermissionResolver namespacePermissionResolver = mock(NamespacePermissionResolver.class);
        final NamespacePluginVO relation = new NamespacePluginVO();
        relation.setNamespaceId("namespace-a");
        when(namespacePluginService.findById("relation-id")).thenReturn(relation);
        doThrow(new UnauthorizedException()).when(namespacePermissionResolver).requirePermission("namespace-a", "system:plugin:modify");
        final NamespacePluginController controller = new NamespacePluginController(namespacePluginService,
                new NamespacePluginSyncService(syncDataService, namespacePluginService, namespacePermissionResolver));

        // the permission the annotation named is now required in the namespace of the relation, before anything is synced
        assertThrows(UnauthorizedException.class, () -> controller.syncPluginData("relation-id"));
        verify(namespacePermissionResolver).requirePermission("namespace-a", "system:plugin:modify");
        verifyNoInteractions(syncDataService);
    }
}

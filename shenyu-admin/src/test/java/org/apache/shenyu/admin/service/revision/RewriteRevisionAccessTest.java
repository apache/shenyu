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

import org.apache.shenyu.admin.service.DataPermissionChecker;
import org.apache.shenyu.admin.service.NamespaceUserService;
import org.apache.shenyu.admin.service.permission.NamespacePermissionResolver;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.apache.shenyu.common.dto.RewriteRevisionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shiro.authz.UnauthorizedException;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;

import java.util.List;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

class RewriteRevisionAccessTest {

    @Test
    void shouldRequireMembershipBothEditPermissionsAndEveryRow() {
        NamespacePermissionResolver permissions = mock(NamespacePermissionResolver.class);
        NamespaceUserService users = mock(NamespaceUserService.class);
        DataPermissionChecker rows = mock(DataPermissionChecker.class);
        RewriteRevisionAccess access = new RewriteRevisionAccess(users, permissions, rows);
        try (MockedStatic<SessionUtil> session = mockStatic(SessionUtil.class)) {
            session.when(SessionUtil::visitorId).thenReturn("operator");
            when(users.listNamespaceIdByUserId("operator")).thenReturn(List.of("blue"));
            when(permissions.getEffectivePermissions("blue")).thenReturn(Set.of("plugin:rewriteSelector:edit"));
            assertThrows(UnauthorizedException.class, () -> access.requireOperator("red"));
            assertThrows(UnauthorizedException.class, () -> access.requireOperator("blue"));

            when(permissions.getEffectivePermissions("blue")).thenReturn(Set.of("plugin:rewriteSelector:edit", "plugin:rewriteRule:edit"));
            assertDoesNotThrow(() -> access.requireOperator("blue"));
            SelectorData selector = SelectorData.builder().id("shared").build();
            RuleData rule = RuleData.builder().id("protected").build();
            RewriteRevisionData complete = new RewriteRevisionData(List.of(selector), List.of(rule));
            doThrow(new UnauthorizedException()).when(rows).requireRuleReadable("protected", "blue");
            assertThrows(UnauthorizedException.class, () -> access.requireRows("blue", complete));
            verify(rows).requireSelectorReadable("shared", "blue");
        }
    }
}

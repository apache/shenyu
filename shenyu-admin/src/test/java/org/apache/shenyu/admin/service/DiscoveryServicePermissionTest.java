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

import org.apache.shenyu.admin.discovery.DiscoveryProcessor;
import org.apache.shenyu.admin.discovery.DiscoveryProcessorHolder;
import org.apache.shenyu.admin.exception.ValidFailException;
import org.apache.shenyu.admin.mapper.DiscoveryHandlerMapper;
import org.apache.shenyu.admin.mapper.DiscoveryMapper;
import org.apache.shenyu.admin.mapper.DiscoveryRelMapper;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.mapper.ProxySelectorMapper;
import org.apache.shenyu.admin.mapper.SelectorMapper;
import org.apache.shenyu.admin.model.dto.DiscoveryDTO;
import org.apache.shenyu.admin.model.entity.DiscoveryDO;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.admin.service.impl.DiscoveryServiceImpl;
import org.apache.shenyu.admin.service.permission.NamespaceGrantsFixture;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shenyu.common.exception.ShenyuException;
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
import org.springframework.transaction.PlatformTransactionManager;

import java.util.Arrays;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * The namespace authorization of {@link DiscoveryServiceImpl}.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class DiscoveryServicePermissionTest {

    private static final String USER = "operator";

    private static final String NAMESPACE_A = "namespace-a";

    private static final String NAMESPACE_B = "namespace-b";

    private static final String DISCOVERY_IN_A = "discovery-a";

    private static final String DISCOVERY_IN_B = "discovery-b";

    private static final String MISSING_DISCOVERY = "discovery-missing";

    private static final String EDIT = "system:plugin:edit";

    private static final String DELETE = "system:plugin:delete";

    @Mock
    private DiscoveryMapper discoveryMapper;

    @Mock
    private ProxySelectorMapper proxySelectorMapper;

    @Mock
    private DiscoveryRelMapper discoveryRelMapper;

    @Mock
    private DiscoveryHandlerMapper discoveryHandlerMapper;

    @Mock
    private PluginMapper pluginMapper;

    @Mock
    private DiscoveryUpstreamMapper discoveryUpstreamMapper;

    @Mock
    private SelectorMapper selectorMapper;

    @Mock
    private DiscoveryProcessorHolder discoveryProcessorHolder;

    @Mock
    private DiscoveryProcessor discoveryProcessor;

    @Mock
    private RegistrationFencingGuard registrationFencingGuard;

    @Mock
    private PlatformTransactionManager transactionManager;

    private NamespaceGrantsFixture grants;

    private DiscoveryServiceImpl discoveryService;

    @BeforeEach
    public void setUp() {
        grants = new NamespaceGrantsFixture();
        discoveryService = new DiscoveryServiceImpl(discoveryMapper, proxySelectorMapper, discoveryRelMapper, discoveryHandlerMapper,
                selectorMapper, discoveryProcessorHolder, registrationFencingGuard, transactionManager,
                pluginMapper, discoveryUpstreamMapper, grants.resolver());
        when(discoveryMapper.selectById(DISCOVERY_IN_A)).thenReturn(discovery(DISCOVERY_IN_A, NAMESPACE_A));
        when(discoveryMapper.selectById(DISCOVERY_IN_B)).thenReturn(discovery(DISCOVERY_IN_B, NAMESPACE_B));
        when(discoveryMapper.insert(any())).thenReturn(1);
        when(discoveryMapper.updateSelective(any())).thenReturn(1);
        when(discoveryMapper.delete(anyString(), anyString())).thenReturn(1);
        when(discoveryProcessorHolder.chooseProcessor(anyString())).thenReturn(discoveryProcessor);
        grants.loginAs(USER);
    }

    @AfterEach
    public void tearDown() {
        grants.logout();
    }

    @Test
    public void userWithoutAnyGrantIsRefusedByEveryMigratedOperation() {
        assertAllRefused(DISCOVERY_IN_A, NAMESPACE_A);
        assertAllRefused(DISCOVERY_IN_B, NAMESPACE_B);
        assertAllRefused(MISSING_DISCOVERY, null);
        assertNothingWritten();
    }

    @Test
    public void grantOfAnotherPermissionIsRefused() {
        grants.grantGlobally(USER, "system:plugin:list", "system:meta:edit");
        grants.grantInNamespace(USER, NAMESPACE_A, "system:plugin:disable", "system:authen:delete");
        assertAllRefused(DISCOVERY_IN_A, NAMESPACE_A);
        assertNothingWritten();
    }

    @Test
    public void editAndDeleteNeedTheirOwnGrant() {
        grants.grantInNamespace(USER, NAMESPACE_A, EDIT);
        assertDoesNotThrow(() -> discoveryService.createOrUpdate(dto(null, NAMESPACE_A)));
        assertDoesNotThrow(() -> discoveryService.createOrUpdate(dto(DISCOVERY_IN_A, NAMESPACE_A)));
        assertThrows(UnauthorizedException.class, () -> discoveryService.delete(DISCOVERY_IN_A, NAMESPACE_A));

        grants.grantInNamespace(USER, NAMESPACE_A, DELETE);
        assertEquals(ShenyuResultMessage.DELETE_SUCCESS, discoveryService.delete(DISCOVERY_IN_A, NAMESPACE_A));
        assertThrows(UnauthorizedException.class, () -> discoveryService.createOrUpdate(dto(null, NAMESPACE_A)));
        assertThrows(UnauthorizedException.class, () -> discoveryService.createOrUpdate(dto(DISCOVERY_IN_A, NAMESPACE_A)));
    }

    @Test
    public void namespaceGrantPermitsOnlyThatNamespace() {
        grants.grantInNamespace(USER, NAMESPACE_A, EDIT, DELETE);

        assertAllPermitted(DISCOVERY_IN_A, NAMESPACE_A);
        assertAllRefused(DISCOVERY_IN_B, NAMESPACE_B);
        assertAllRefused(MISSING_DISCOVERY, NAMESPACE_B);
        verify(discoveryMapper).delete(DISCOVERY_IN_A, NAMESPACE_A);
        verify(discoveryMapper, never()).delete(DISCOVERY_IN_B, NAMESPACE_B);
    }

    @Test
    public void requestIsAuthorizedAgainstThePersistedNamespace() {
        grants.grantInNamespace(USER, NAMESPACE_A, EDIT, DELETE);

        // the discovery is stored in namespace B, whatever the request claims
        assertThrows(UnauthorizedException.class, () -> discoveryService.createOrUpdate(dto(DISCOVERY_IN_B, NAMESPACE_A)));
        assertThrows(UnauthorizedException.class, () -> discoveryService.delete(DISCOVERY_IN_B, NAMESPACE_A));
        assertThrows(UnauthorizedException.class, () -> discoveryService.delete(MISSING_DISCOVERY, NAMESPACE_A));
        // once authorized, a delete naming another namespace is rejected as it was before, and an update now as well
        assertThrows(ShenyuException.class, () -> discoveryService.delete(DISCOVERY_IN_A, NAMESPACE_B));
        assertThrows(ValidFailException.class, () -> discoveryService.createOrUpdate(dto(DISCOVERY_IN_A, NAMESPACE_B)));
        assertNothingWritten();
    }

    @Test
    public void globalGrantAndAdminAreNotLimitedToANamespace() {
        grants.grantGlobally(USER, EDIT, DELETE);
        assertAllPermitted(DISCOVERY_IN_A, NAMESPACE_A);
        assertAllPermitted(DISCOVERY_IN_B, NAMESPACE_B);
        // a discovery that does not exist keeps the result it had under the global annotation
        assertThrows(ShenyuException.class, () -> discoveryService.delete(MISSING_DISCOVERY, NAMESPACE_A));

        grants.loginAs(AdminConstants.ADMIN_NAME);
        assertAllPermitted(DISCOVERY_IN_A, NAMESPACE_A);
        assertAllPermitted(DISCOVERY_IN_B, NAMESPACE_B);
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
            () -> discoveryService.createOrUpdate(dto(null, namespaceId)),
            () -> discoveryService.createOrUpdate(dto(id, namespaceId)),
            () -> discoveryService.delete(id, namespaceId));
    }

    private void assertNothingWritten() {
        verify(discoveryMapper, never()).insert(any());
        verify(discoveryMapper, never()).updateSelective(any());
        verify(discoveryMapper, never()).delete(any(), any());
        verifyNoInteractions(discoveryProcessor);
    }

    private DiscoveryDO discovery(final String id, final String namespaceId) {
        return DiscoveryDO.builder().id(id).discoveryName(id).discoveryType("local").discoveryLevel("1").pluginName("divide")
                .serverList("").props("{}").namespaceId(namespaceId).build();
    }

    private DiscoveryDTO dto(final String id, final String namespaceId) {
        final DiscoveryDTO dto = new DiscoveryDTO();
        dto.setId(id);
        dto.setName("discovery");
        dto.setType("local");
        dto.setLevel("1");
        dto.setPluginName("divide");
        dto.setServerList("");
        dto.setProps("{}");
        dto.setNamespaceId(namespaceId);
        return dto;
    }
}

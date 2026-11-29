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

import org.apache.shenyu.admin.mapper.DiscoveryHandlerMapper;
import org.apache.shenyu.admin.mapper.DiscoveryMapper;
import org.apache.shenyu.admin.mapper.DiscoveryRelMapper;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.mapper.RuleMapper;
import org.apache.shenyu.admin.mapper.SelectorMapper;
import org.apache.shenyu.admin.model.dto.SelectorExportDTO;
import org.apache.shenyu.admin.service.configs.ConfigsExportImportEnum;
import org.apache.shenyu.admin.service.configs.ConfigsExportImportHandler;
import org.apache.shenyu.admin.service.impl.ConfigsServiceImpl;
import org.apache.shenyu.admin.service.permission.NamespaceGrantsFixture;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shiro.authz.UnauthorizedException;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.mockito.junit.jupiter.MockitoSettings;
import org.mockito.quality.Strictness;

import java.util.Arrays;
import java.util.Collections;
import java.util.Optional;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

/**
 * The namespace authorization of the export of one namespace and of the export of selected selectors.
 */
@ExtendWith(MockitoExtension.class)
@MockitoSettings(strictness = Strictness.LENIENT)
public final class ConfigsExportPermissionTest {

    private static final String USER = "operator";

    private static final String NAMESPACE_A = "namespace-a";

    private static final String NAMESPACE_B = "namespace-b";

    private static final String SELECTOR_IN_A = "selector-a";

    private static final String OTHER_SELECTOR_IN_A = "selector-a2";

    private static final String SELECTOR_IN_B = "selector-b";

    private static final String MISSING_SELECTOR = "selector-missing";

    private static final String EXPORT = "system:manager:exportConfig";

    @Mock
    private ConfigsExportImportHandler handler;

    @Mock
    private SelectorMapper selectorMapper;

    @Mock
    private SelectorService selectorService;

    @Mock
    private RuleService ruleService;

    @Mock
    private PluginService pluginService;

    @Mock
    private NamespacePluginService namespacePluginService;

    private NamespaceGrantsFixture grants;

    private ConfigsServiceImpl configsService;

    private SelectiveConfigsExportService selectiveExport;

    @BeforeEach
    public void setUp() {
        grants = new NamespaceGrantsFixture();
        when(handler.configsEnum()).thenReturn(ConfigsExportImportEnum.values()[0]);
        when(handler.configsExport(any())).thenReturn(Optional.of("[]"));
        configsService = new ConfigsServiceImpl(mock(AppAuthService.class), pluginService, namespacePluginService, mock(PluginHandleService.class),
                selectorService, ruleService, mock(MetaDataService.class), mock(ShenyuDictService.class), mock(ProxySelectorService.class),
                mock(DiscoveryService.class), mock(DiscoveryUpstreamService.class), Collections.singletonList(handler), grants.resolver());
        selectiveExport = new SelectiveConfigsExportService(selectorMapper, mock(RuleMapper.class), selectorService, ruleService, pluginService,
                namespacePluginService, mock(PluginHandleService.class), mock(DiscoveryMapper.class), mock(DiscoveryHandlerMapper.class),
                mock(DiscoveryRelMapper.class), mock(DiscoveryUpstreamMapper.class), grants.resolver());
        when(selectorMapper.selectNamespaceIdById(SELECTOR_IN_A)).thenReturn(NAMESPACE_A);
        when(selectorMapper.selectNamespaceIdById(OTHER_SELECTOR_IN_A)).thenReturn(NAMESPACE_A);
        when(selectorMapper.selectNamespaceIdById(SELECTOR_IN_B)).thenReturn(NAMESPACE_B);
        grants.loginAs(USER);
    }

    @AfterEach
    public void tearDown() {
        grants.logout();
    }

    @Test
    public void namespaceExportIsRefusedWithoutTheGrantBeforeAnythingIsRead() {
        grants.grantGlobally(USER, "system:manager:importConfig");
        grants.grantInNamespace(USER, NAMESPACE_A, "system:plugin:edit");
        for (String namespace : new String[] {NAMESPACE_A, NAMESPACE_B, "", null}) {
            assertThrows(UnauthorizedException.class, () -> configsService.configsExport(namespace));
        }
        verify(handler, never()).configsExport(any());
    }

    @Test
    public void namespaceExportIsPermittedOnlyInTheNamespaceOfTheGrant() {
        grants.grantInNamespace(USER, NAMESPACE_A, EXPORT);

        assertEquals(CommonErrorCode.SUCCESSFUL, configsService.configsExport(NAMESPACE_A).getCode().intValue());
        assertThrows(UnauthorizedException.class, () -> configsService.configsExport(NAMESPACE_B));
        // an export that names no namespace is not limited to one
        assertThrows(UnauthorizedException.class, () -> configsService.configsExport(null));
        verify(handler).configsExport(NAMESPACE_A);
        verify(handler, never()).configsExport(NAMESPACE_B);
    }

    @Test
    public void namespaceExportOfAGlobalGrantAndOfTheAdminIsNotLimited() {
        grants.grantGlobally(USER, EXPORT);
        assertEquals(CommonErrorCode.SUCCESSFUL, configsService.configsExport(NAMESPACE_B).getCode().intValue());
        assertEquals(CommonErrorCode.SUCCESSFUL, configsService.configsExport(null).getCode().intValue());

        grants.loginAs(AdminConstants.ADMIN_NAME);
        assertEquals(CommonErrorCode.SUCCESSFUL, configsService.configsExport(NAMESPACE_A).getCode().intValue());
    }

    @Test
    public void selectorExportIsRefusedWithoutTheGrantBeforeAnythingIsLoaded() {
        grants.grantGlobally(USER, "system:manager:importConfig");
        grants.grantInNamespace(USER, NAMESPACE_A, "system:plugin:edit");
        assertThrows(UnauthorizedException.class, () -> selectiveExport.export(request(NAMESPACE_A, SELECTOR_IN_A)));
        assertThrows(UnauthorizedException.class, () -> selectiveExport.export(request(NAMESPACE_B, SELECTOR_IN_B)));
        assertThrows(UnauthorizedException.class, () -> selectiveExport.export(request(NAMESPACE_A, MISSING_SELECTOR)));
        verifyNoInteractions(selectorService, ruleService, pluginService, namespacePluginService);
    }

    @Test
    public void selectorExportIsAuthorizedInTheNamespacesTheSelectorsAreStoredIn() {
        grants.grantInNamespace(USER, NAMESPACE_A, EXPORT);

        // naming the namespace of the grant does not reach the selector of another namespace
        assertThrows(UnauthorizedException.class, () -> selectiveExport.export(request(NAMESPACE_A, SELECTOR_IN_B)));
        assertThrows(UnauthorizedException.class, () -> selectiveExport.export(request(NAMESPACE_A, SELECTOR_IN_A, SELECTOR_IN_B)));
        assertThrows(UnauthorizedException.class, () -> selectiveExport.export(request(NAMESPACE_A, SELECTOR_IN_A, MISSING_SELECTOR)));
        verifyNoInteractions(selectorService, ruleService, pluginService, namespacePluginService);

        // authorized, the export goes on to load the selector, which the mocks of this test do not provide
        assertThrows(ShenyuException.class, () -> selectiveExport.export(request(NAMESPACE_A, SELECTOR_IN_A)));
        verify(selectorService).findById(SELECTOR_IN_A);
    }

    @Test
    public void selectorExportResolvesEachNamespaceOnce() {
        grants.grantInNamespace(USER, NAMESPACE_A, EXPORT);
        grants.grantInNamespace(USER, NAMESPACE_B, EXPORT);

        // authorized in both namespaces, the request is then rejected as before for mixing them
        assertThrows(ShenyuException.class, () -> selectiveExport.export(request(NAMESPACE_A, SELECTOR_IN_A, OTHER_SELECTOR_IN_A, SELECTOR_IN_B)));
        grants.verifyNamespaceLookups(USER, NAMESPACE_A, 1);
        grants.verifyNamespaceLookups(USER, NAMESPACE_B, 1);
        verifyNoInteractions(selectorService);
    }

    @Test
    public void selectorExportOfAGlobalGrantAndOfTheAdminKeepsItsResult() {
        grants.grantGlobally(USER, EXPORT);
        assertThrows(ShenyuException.class, () -> selectiveExport.export(request(NAMESPACE_A, SELECTOR_IN_B)));
        assertThrows(ShenyuException.class, () -> selectiveExport.export(request(NAMESPACE_A, MISSING_SELECTOR)));
        assertThrows(ShenyuException.class, () -> selectiveExport.export(request(NAMESPACE_B, SELECTOR_IN_B)));
        verify(selectorService).findById(SELECTOR_IN_B);

        grants.loginAs(AdminConstants.ADMIN_NAME);
        assertThrows(ShenyuException.class, () -> selectiveExport.export(request(NAMESPACE_A, SELECTOR_IN_A)));
        verify(selectorService).findById(SELECTOR_IN_A);
    }

    private SelectorExportDTO request(final String namespace, final String... selectorIds) {
        final SelectorExportDTO request = new SelectorExportDTO();
        request.setNamespace(namespace);
        request.setSelectorIds(Arrays.asList(selectorIds));
        return request;
    }
}

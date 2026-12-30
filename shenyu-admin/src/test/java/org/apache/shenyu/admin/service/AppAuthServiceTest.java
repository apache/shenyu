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

import com.fasterxml.jackson.databind.ObjectMapper;
import com.google.common.collect.Lists;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.mapper.AppAuthMapper;
import org.apache.shenyu.admin.mapper.AppAuthRequestMapper;
import org.apache.shenyu.admin.mapper.AuthParamMapper;
import org.apache.shenyu.admin.mapper.AuthPathMapper;
import org.apache.shenyu.admin.model.dto.AppAuthDTO;
import org.apache.shenyu.admin.model.dto.AuthApplyDTO;
import org.apache.shenyu.admin.model.dto.AuthParamDTO;
import org.apache.shenyu.admin.model.dto.AuthPathDTO;
import org.apache.shenyu.admin.model.dto.AuthPathWarpDTO;
import org.apache.shenyu.admin.model.dto.BatchCommonDTO;
import org.apache.shenyu.admin.model.entity.AppAuthDO;
import org.apache.shenyu.admin.model.entity.AuthParamDO;
import org.apache.shenyu.admin.model.entity.AuthPathDO;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageParameter;
import org.apache.shenyu.admin.model.query.AppAuthQuery;
import org.apache.shenyu.admin.model.result.ConfigImportResult;
import org.apache.shenyu.admin.model.result.ShenyuAdminResult;
import org.apache.shenyu.admin.model.vo.AppAuthListVO;
import org.apache.shenyu.admin.model.vo.AppAuthVO;
import org.apache.shenyu.admin.model.vo.AuthPathVO;
import org.apache.shenyu.admin.service.impl.AppAuthServiceImpl;
import org.apache.shenyu.admin.service.permission.NamespacePermissionResolver;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shenyu.common.dto.AppAuthData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.exception.CommonErrorCode;
import org.apache.shenyu.common.utils.SignUtils;
import org.apache.shenyu.common.utils.UUIDUtils;
import org.apache.shiro.authz.UnauthorizedException;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.NullAndEmptySource;
import org.junit.jupiter.params.provider.ValueSource;
import org.mockito.ArgumentCaptor;
import org.mockito.InjectMocks;
import org.mockito.Mock;
import org.mockito.junit.jupiter.MockitoExtension;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.test.util.ReflectionTestUtils;

import java.sql.Timestamp;
import java.time.LocalDateTime;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.stream.Collectors;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.greaterThan;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyList;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.BDDMockito.given;
import static org.mockito.Mockito.doNothing;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.lenient;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;

/**
 * Test cases for AppAuthService.
 */
@ExtendWith(MockitoExtension.class)
public final class AppAuthServiceTest {

    @InjectMocks
    private AppAuthServiceImpl appAuthService;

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

    @Mock
    private NamespacePermissionResolver namespacePermissionResolver;

    private final AppAuthDO appAuthDO = buildAppAuthDO();

    @Test
    public void testApplyCreate() {
        testApplyCreateParameterError();
        testApplyCreateSuccess();
    }

    @Test
    public void testApplyCreateWritesEachPathOnce() {
        AuthApplyDTO authApplyDTO = buildAuthApplyDTO();
        authApplyDTO.setPathList(List.of("/b", "/a", "/b"));
        given(this.appAuthMapper.insert(any())).willReturn(1);
        given(this.authParamMapper.save(any())).willReturn(1);
        assertEquals(ShenyuResultMessage.CREATE_SUCCESS, this.appAuthService.applyCreate(authApplyDTO).getMessage());
        verify(authPathMapper).batchSave(argThat(paths -> List.of("/b", "/a").equals(paths.stream().map(AuthPathDO::getPath).toList())));
    }

    @Test
    public void testApplyUpdate() {
        testApplyUpdateParameterError();
        testApplyUpdateAppKeyNotExist();
        testApplyUpdateSuccess();
    }

    @Test
    public void testCreateOrUpdatePropagatesNamespace() {
        AppAuthDTO dto = buildAppAuthDTO("auth-id");
        dto.setNamespaceId(SYS_DEFAULT_NAMESPACE_ID);
        given(appAuthMapper.updateSelective(any())).willReturn(1);
        assertEquals(1, appAuthService.createOrUpdate(dto));
        verify(appAuthMapper).updateSelective(argThat(auth -> SYS_DEFAULT_NAMESPACE_ID.equals(auth.getNamespaceId())));
        verify(eventPublisher).publishEvent(any());
    }

    @Test
    public void testRejectedNamespaceUpdateDoesNotPublish() {
        AppAuthDTO dto = buildAppAuthDTO("auth-id");
        dto.setNamespaceId("other-namespace");
        given(appAuthMapper.updateSelective(any())).willReturn(0);
        assertEquals(0, appAuthService.createOrUpdate(dto));
        verifyNoInteractions(eventPublisher);
    }

    @Test
    public void testApplyUpdatePreservesOpenWhenOmitted() {
        final AuthApplyDTO authApplyDTO = buildAuthApplyDTO();
        authApplyDTO.setOpen(null);
        authApplyDTO.setPathList(null);
        appAuthDO.setOpen(true);
        given(appAuthMapper.findByAppKey(appAuthDO.getAppKey())).willReturn(appAuthDO);
        given(authParamMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName()))
                .willReturn(AuthParamDO.create(appAuthDO.getId(), authApplyDTO.getAppName(), authApplyDTO.getAppParam()));
        given(authPathMapper.findByAuthId(appAuthDO.getId())).willReturn(Collections.emptyList());
        given(authParamMapper.findByAuthId(appAuthDO.getId())).willReturn(Collections.emptyList());

        ShenyuAdminResult result = appAuthService.applyUpdate(authApplyDTO);

        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, result.getMessage());
        verify(appAuthMapper).updateSelective(argThat(updated -> Boolean.TRUE.equals(updated.getOpen())));
        ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher).publishEvent(eventCaptor.capture());
        AppAuthData publishedData = (AppAuthData) eventCaptor.getValue().getSource().get(0);
        assertEquals(Boolean.TRUE, publishedData.getOpen());
    }

    @Test
    public void testApplyUpdateUpdatesExistingAppParam() {
        final AuthApplyDTO authApplyDTO = buildAuthApplyDTO();
        authApplyDTO.setOpen(null);
        authApplyDTO.setPathList(null);
        authApplyDTO.setAppParam("{\"env\":\"updated\"}");
        authApplyDTO.setNamespaceId("request-ns");
        appAuthDO.setNamespaceId("stored-ns");
        final AuthParamDO existingParam = AuthParamDO.create(appAuthDO.getId(), authApplyDTO.getAppName(), "{\"env\":\"old\"}");
        final String existingParamId = existingParam.getId();
        given(appAuthMapper.findByAppKey(appAuthDO.getAppKey())).willReturn(appAuthDO);
        given(authParamMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName())).willReturn(existingParam);

        ShenyuAdminResult result = appAuthService.applyUpdate(authApplyDTO);

        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, result.getMessage());
        verify(authParamMapper).update(argThat(param -> existingParamId.equals(param.getId())
                && "{\"env\":\"updated\"}".equals(param.getAppParam())));
        verify(authParamMapper, never()).save(any());
        ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher).publishEvent(eventCaptor.capture());
        assertEquals(ConfigGroupEnum.APP_AUTH, eventCaptor.getValue().getGroupKey());
        assertEquals(DataEventTypeEnum.UPDATE, ReflectionTestUtils.invokeMethod(eventCaptor.getValue(), "getEventType"));
        verify(namespacePermissionResolver).requirePermission("stored-ns", "system:authen:edit");
        verify(namespacePermissionResolver, never()).requirePermission(eq("request-ns"), any());
    }

    @Test
    public void testApplyUpdateWithUnchangedAppParamNeedsNoEditPermission() {
        final AuthApplyDTO authApplyDTO = buildAuthApplyDTO();
        final AuthParamDO existingParam = AuthParamDO.create(appAuthDO.getId(), authApplyDTO.getAppName(), authApplyDTO.getAppParam());
        given(appAuthMapper.findByAppKey(appAuthDO.getAppKey())).willReturn(appAuthDO);
        given(authParamMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName())).willReturn(existingParam);
        given(authPathMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName()))
                .willReturn(List.of(storedPath("/testPath", authApplyDTO.getAppName(), true)));
        lenient().doThrow(new UnauthorizedException("no edit permission")).when(namespacePermissionResolver).requirePermission(any(), any());

        ShenyuAdminResult result = appAuthService.applyUpdate(authApplyDTO);

        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, result.getMessage());
        verifyNoInteractions(namespacePermissionResolver);
        verify(authParamMapper, never()).update(any());
        verify(authParamMapper, never()).save(any());
        verify(appAuthMapper).updateSelective(argThat(updated -> authApplyDTO.getPhone().equals(updated.getPhone())
                && Boolean.TRUE.equals(updated.getOpen())));
        verify(authPathMapper).batchSave(argThat(paths -> paths.size() == 1
                && authApplyDTO.getPathList().get(0).equals(paths.get(0).getPath())));
        verify(eventPublisher).publishEvent(any(DataChangedEvent.class));
    }

    @Test
    public void testApplyUpdateSavesFirstAppParamWithoutEditPermission() {
        final AuthApplyDTO authApplyDTO = buildAuthApplyDTO();
        authApplyDTO.setOpen(null);
        authApplyDTO.setPathList(null);
        authApplyDTO.setAppParam("{\"env\":\"first\"}");
        given(appAuthMapper.findByAppKey(appAuthDO.getAppKey())).willReturn(appAuthDO);
        given(authParamMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName())).willReturn(null);

        ShenyuAdminResult result = appAuthService.applyUpdate(authApplyDTO);

        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, result.getMessage());
        ArgumentCaptor<AuthParamDO> savedParam = ArgumentCaptor.forClass(AuthParamDO.class);
        verify(authParamMapper).save(savedParam.capture());
        assertEquals(appAuthDO.getId(), savedParam.getValue().getAuthId());
        assertEquals(authApplyDTO.getAppName(), savedParam.getValue().getAppName());
        assertEquals("{\"env\":\"first\"}", savedParam.getValue().getAppParam());
        verify(authParamMapper, never()).update(any());
        verifyNoInteractions(namespacePermissionResolver);
    }

    @Test
    public void testApplyUpdateKeepsExistingAppParamWhenOmitted() {
        final AuthApplyDTO authApplyDTO = buildAuthApplyDTO();
        authApplyDTO.setOpen(null);
        authApplyDTO.setPathList(null);
        authApplyDTO.setAppParam(null);
        final AuthParamDO existingParam = AuthParamDO.create(appAuthDO.getId(), authApplyDTO.getAppName(), "{\"env\":\"old\"}");
        given(appAuthMapper.findByAppKey(appAuthDO.getAppKey())).willReturn(appAuthDO);
        given(authParamMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName())).willReturn(existingParam);

        ShenyuAdminResult result = appAuthService.applyUpdate(authApplyDTO);

        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, result.getMessage());
        verify(authParamMapper, never()).update(any());
        verify(authParamMapper, never()).save(any());
        verifyNoInteractions(namespacePermissionResolver);
    }

    @Test
    public void testApplyUpdateRejectsAppParamReplacementWithoutEditPermission() {
        final AuthApplyDTO authApplyDTO = buildAuthApplyDTO();
        authApplyDTO.setOpen(null);
        authApplyDTO.setPathList(null);
        authApplyDTO.setAppParam("{\"env\":\"updated\"}");
        authApplyDTO.setNamespaceId("request-ns");
        appAuthDO.setNamespaceId("stored-ns");
        final AuthParamDO existingParam = AuthParamDO.create(appAuthDO.getId(), authApplyDTO.getAppName(), "{\"env\":\"old\"}");
        given(appAuthMapper.findByAppKey(appAuthDO.getAppKey())).willReturn(appAuthDO);
        given(authParamMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName())).willReturn(existingParam);
        doThrow(new UnauthorizedException("no edit permission"))
                .when(namespacePermissionResolver).requirePermission("stored-ns", "system:authen:edit");

        assertThrows(UnauthorizedException.class, () -> appAuthService.applyUpdate(authApplyDTO));

        verify(namespacePermissionResolver).requirePermission("stored-ns", "system:authen:edit");
        verify(namespacePermissionResolver, never()).requirePermission(eq("request-ns"), any());
        verify(appAuthMapper, never()).updateSelective(any());
        verify(authParamMapper, never()).update(any());
        verify(authParamMapper, never()).save(any());
        verifyNoInteractions(eventPublisher);
    }

    @ParameterizedTest
    @ValueSource(strings = {"{\"tier\":1,\"env\":\"old\"}", "{ \"env\" : \"old\", \"tier\" : 1 }"})
    public void testApplyUpdateWithReformattedAppParamNeedsNoEditPermission(final String reformatted) {
        final AuthApplyDTO authApplyDTO = buildAuthApplyDTO();
        authApplyDTO.setOpen(null);
        authApplyDTO.setPathList(null);
        authApplyDTO.setAppParam(reformatted);
        final AuthParamDO existingParam = AuthParamDO.create(appAuthDO.getId(), authApplyDTO.getAppName(), "{\"env\":\"old\",\"tier\":1}");
        given(appAuthMapper.findByAppKey(appAuthDO.getAppKey())).willReturn(appAuthDO);
        given(authParamMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName())).willReturn(existingParam);
        lenient().doThrow(new UnauthorizedException("no edit permission")).when(namespacePermissionResolver).requirePermission(any(), any());

        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, appAuthService.applyUpdate(authApplyDTO).getMessage());

        verifyNoInteractions(namespacePermissionResolver);
        verify(authParamMapper, never()).update(any());
        verify(authParamMapper, never()).save(any());
    }

    @ParameterizedTest
    @CsvSource(delimiter = '|', value = {"tenant=a | tenant=b", "{\"env\":\"old\"} | {\"env\":\"old\"}x", "{\"env\":\"old\"} | {\"env\":\"new\"}",
        "{\"env\":1} | {\"env\":1.0}", "'' | '   '"})
    public void testApplyUpdateTreatsDifferentAppParamAsReplacement(final String stored, final String requested) {
        final AuthApplyDTO authApplyDTO = buildAuthApplyDTO();
        authApplyDTO.setOpen(null);
        authApplyDTO.setPathList(null);
        authApplyDTO.setAppParam(requested);
        appAuthDO.setNamespaceId("stored-ns");
        final AuthParamDO existingParam = AuthParamDO.create(appAuthDO.getId(), authApplyDTO.getAppName(), stored);
        given(appAuthMapper.findByAppKey(appAuthDO.getAppKey())).willReturn(appAuthDO);
        given(authParamMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName())).willReturn(existingParam);
        doThrow(new UnauthorizedException("no edit permission"))
                .when(namespacePermissionResolver).requirePermission("stored-ns", "system:authen:edit");

        assertThrows(UnauthorizedException.class, () -> appAuthService.applyUpdate(authApplyDTO));

        verify(appAuthMapper, never()).updateSelective(any());
        verify(authParamMapper, never()).update(any());
        verifyNoInteractions(eventPublisher);
    }

    @Test
    public void testApplyUpdateRejectsPathReplacementWithoutEditPermission() {
        final AuthApplyDTO authApplyDTO = buildAuthApplyDTO();
        authApplyDTO.setPathList(List.of("/new"));
        authApplyDTO.setNamespaceId("request-ns");
        appAuthDO.setNamespaceId("stored-ns");
        given(appAuthMapper.findByAppKey(appAuthDO.getAppKey())).willReturn(appAuthDO);
        given(authParamMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName()))
                .willReturn(AuthParamDO.create(appAuthDO.getId(), authApplyDTO.getAppName(), authApplyDTO.getAppParam()));
        given(authPathMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName()))
                .willReturn(List.of(storedPath("/old", authApplyDTO.getAppName(), true)));
        doThrow(new UnauthorizedException("no edit permission"))
                .when(namespacePermissionResolver).requirePermission("stored-ns", "system:authen:edit");

        assertThrows(UnauthorizedException.class, () -> appAuthService.applyUpdate(authApplyDTO));

        verify(namespacePermissionResolver, never()).requirePermission(eq("request-ns"), any());
        verify(appAuthMapper, never()).updateSelective(any());
        verify(authPathMapper, never()).deleteByAuthIdAndAppName(any(), any());
        verify(authPathMapper, never()).batchSave(any());
        verifyNoInteractions(eventPublisher);
    }

    @Test
    public void testApplyUpdateReplacesPathsWithEditPermission() {
        final AuthApplyDTO authApplyDTO = buildAuthApplyDTO();
        authApplyDTO.setPathList(List.of("/new"));
        appAuthDO.setNamespaceId("stored-ns");
        given(appAuthMapper.findByAppKey(appAuthDO.getAppKey())).willReturn(appAuthDO);
        given(authParamMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName()))
                .willReturn(AuthParamDO.create(appAuthDO.getId(), authApplyDTO.getAppName(), authApplyDTO.getAppParam()));
        given(authPathMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName()))
                .willReturn(List.of(storedPath("/old", authApplyDTO.getAppName(), true)));

        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, appAuthService.applyUpdate(authApplyDTO).getMessage());

        verify(namespacePermissionResolver).requirePermission("stored-ns", "system:authen:edit");
        verify(authPathMapper).deleteByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName());
        verify(authPathMapper).batchSave(argThat(paths -> paths.size() == 1 && "/new".equals(paths.get(0).getPath())));
    }

    @Test
    public void testApplyUpdateResendsPathsInAnotherOrderWithoutEditPermission() {
        final AuthApplyDTO authApplyDTO = buildAuthApplyDTO();
        authApplyDTO.setPathList(List.of("/b", "/a", "/b"));
        given(appAuthMapper.findByAppKey(appAuthDO.getAppKey())).willReturn(appAuthDO);
        given(authParamMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName()))
                .willReturn(AuthParamDO.create(appAuthDO.getId(), authApplyDTO.getAppName(), authApplyDTO.getAppParam()));
        given(authPathMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName()))
                .willReturn(List.of(storedPath("/a", authApplyDTO.getAppName(), true), storedPath("/b", authApplyDTO.getAppName(), false)));
        lenient().doThrow(new UnauthorizedException("no edit permission")).when(namespacePermissionResolver).requirePermission(any(), any());

        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, appAuthService.applyUpdate(authApplyDTO).getMessage());

        verifyNoInteractions(namespacePermissionResolver);
        verify(authPathMapper).batchSave(argThat(paths -> List.of("/b", "/a").equals(paths.stream().map(AuthPathDO::getPath).toList())));
    }

    @ParameterizedTest
    @ValueSource(booleans = {true, false})
    public void testApplyUpdateRejectsOpenChangeWithoutEditPermission(final boolean storedOpen) {
        final AuthApplyDTO authApplyDTO = buildAuthApplyDTO();
        authApplyDTO.setOpen(!storedOpen);
        authApplyDTO.setPathList(storedOpen ? null : List.of("/testPath"));
        appAuthDO.setOpen(storedOpen);
        appAuthDO.setNamespaceId("stored-ns");
        given(appAuthMapper.findByAppKey(appAuthDO.getAppKey())).willReturn(appAuthDO);
        given(authParamMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName()))
                .willReturn(AuthParamDO.create(appAuthDO.getId(), authApplyDTO.getAppName(), authApplyDTO.getAppParam()));
        doThrow(new UnauthorizedException("no edit permission"))
                .when(namespacePermissionResolver).requirePermission("stored-ns", "system:authen:edit");

        assertThrows(UnauthorizedException.class, () -> appAuthService.applyUpdate(authApplyDTO));

        verify(appAuthMapper, never()).updateSelective(any());
        verify(authPathMapper, never()).batchSave(any());
        verifyNoInteractions(eventPublisher);
    }

    @Test
    public void testUpdateDetail() {
        AppAuthDTO appAuthDTO = buildAppAuthDTO(UUIDUtils.getInstance().generateShortUuid());
        List<AuthParamDTO> authParamDTOList = Collections.singletonList(buildAuthParamDTO());
        appAuthDTO.setAuthParamList(authParamDTOList);
        AuthPathDTO firstPath = buildAuthPathDTO();
        AuthPathDTO secondPath = buildAuthPathDTO();
        secondPath.setAppName("secondAppName");
        secondPath.setPath("/second");
        appAuthDTO.setAuthPathList(List.of(firstPath, secondPath));
        ShenyuAdminResult successResult = this.appAuthService.updateDetail(appAuthDTO);
        assertEquals(CommonErrorCode.SUCCESSFUL, successResult.getCode().intValue());
        verify(authPathMapper).batchSave(argThat(paths -> paths.size() == 2
                && "testAppName".equals(paths.get(0).getAppName())
                && "secondAppName".equals(paths.get(1).getAppName())));
        verify(appAuthMapper).updateSelective(any(AppAuthDO.class));
        verify(appAuthMapper, never()).update(any(AppAuthDO.class));
    }

    @Test
    public void testUpdateDetailPath() {
        AuthPathWarpDTO authPathWarpDTO = new AuthPathWarpDTO();
        List<AuthPathDTO> authPathDTOList = Collections.singletonList(buildAuthPathDTO());
        authPathWarpDTO.setId(UUIDUtils.getInstance().generateShortUuid());
        authPathWarpDTO.setAuthPathDTOList(authPathDTOList);
        ShenyuAdminResult idNotExistResult = this.appAuthService.updateDetailPath(authPathWarpDTO);
        assertEquals(AdminConstants.ID_NOT_EXIST, idNotExistResult.getMessage());

        given(appAuthMapper.selectById(eq(authPathWarpDTO.getId()))).willReturn(appAuthDO);
        ShenyuAdminResult successResult = this.appAuthService.updateDetailPath(authPathWarpDTO);
        assertEquals(CommonErrorCode.SUCCESSFUL, successResult.getCode().intValue());
    }

    @ParameterizedTest
    @ValueSource(strings = {"path", "detail"})
    public void testReplacementPreservesStoredStatesAndPublishesReplacement(final String endpoint) {
        List<AuthPathDO> saved = replacePaths(endpoint, List.of(
                storedPath("/disabled", "orders", false),
                storedPath("/active", "orders", true),
                storedPath("/removed", "orders", false)), List.of(
                requestedPath("/disabled", "orders", true),
                requestedPath("/active", "orders", false),
                requestedPath("/new", "orders", false)));

        assertEquals(List.of("/disabled", "/active", "/new"), saved.stream().map(AuthPathDO::getPath).collect(Collectors.toList()));
        assertEquals(List.of(false, true, true), saved.stream().map(AuthPathDO::getEnabled).collect(Collectors.toList()));
        ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher).publishEvent(eventCaptor.capture());
        AppAuthData published = (AppAuthData) eventCaptor.getValue().getSource().get(0);
        assertEquals(List.of(false, true, true), published.getPathDataList().stream().map(path -> path.getEnabled()).collect(Collectors.toList()));
    }

    @ParameterizedTest
    @ValueSource(strings = {"orders", "renamed-app"})
    public void testUpdateDetailPathDoesNotEnableDisabledPathWhenAppNameChanges(final String appName) {
        List<AuthPathDO> saved = replacePaths("path", Collections.singletonList(storedPath("/disabled", "orders", false)),
                Collections.singletonList(requestedPath("/disabled", appName, null)));

        assertEquals(Boolean.FALSE, saved.get(0).getEnabled());
        assertEquals(appName, saved.get(0).getAppName());
    }

    @ParameterizedTest
    @ValueSource(strings = {"path", "detail"})
    public void testReplacementPreservesDifferentStatesForSharedPath(final String endpoint) {
        List<AuthPathDO> saved = replacePaths(endpoint, List.of(storedPath("/shared", "first-app", true), storedPath("/shared", "second-app", false)),
                List.of(requestedPath("/shared", "first-app", false), requestedPath("/shared", "second-app", true)));

        assertEquals(List.of(true, false), saved.stream().map(AuthPathDO::getEnabled).collect(Collectors.toList()));
    }

    @ParameterizedTest
    @ValueSource(strings = {"path", "detail"})
    public void testReplacementKeepsDuplicateResourceEffectiveState(final String endpoint) {
        List<AuthPathDO> saved = replacePaths(endpoint, List.of(storedPath("/shared", "orders", false), storedPath("/shared", "orders", true)),
                List.of(requestedPath("/shared", "orders", false), requestedPath("/shared", "orders", null)));

        assertEquals(List.of(true, true), saved.stream().map(AuthPathDO::getEnabled).collect(Collectors.toList()));
    }

    @ParameterizedTest
    @ValueSource(strings = {"path", "detail"})
    public void testReplacementKeepsNewGrantsEnabledWithoutClientFlag(final String endpoint) {
        List<AuthPathDO> saved = replacePaths(endpoint, Collections.emptyList(),
                List.of(requestedPath("/new", "orders", null), requestedPath("/new-disabled-metadata", "orders", false)));

        assertEquals(List.of(true, true), saved.stream().map(AuthPathDO::getEnabled).collect(Collectors.toList()));
    }

    @ParameterizedTest
    @ValueSource(strings = {"path", "detail"})
    public void testReplacementDoesNotEnableMixedStatePathWhenApplicationIsRenamed(final String endpoint) {
        List<AuthPathDO> saved = replacePaths(endpoint,
                List.of(storedPath("/shared", "orders", false), storedPath("/shared", "billing", true)),
                List.of(requestedPath("/shared", "payments", true), requestedPath("/shared", "billing", false)));

        assertEquals(List.of(false, true), saved.stream().map(AuthPathDO::getEnabled).collect(Collectors.toList()));
        assertEquals(List.of("payments", "billing"), saved.stream().map(AuthPathDO::getAppName).collect(Collectors.toList()));
    }

    @ParameterizedTest
    @CsvSource({"path, false", "path,", "detail, false", "detail,"})
    public void testReplacementKeepsExactResourceWhenSharedApplicationIsRemoved(final String endpoint, final Boolean requestedEnabled) {
        List<AuthPathDO> saved = replacePaths(endpoint,
                List.of(storedPath("/shared", "orders", false), storedPath("/shared", "billing", true)),
                List.of(requestedPath("/shared", "billing", requestedEnabled)));

        assertEquals(1, saved.size());
        assertEquals("/shared", saved.get(0).getPath());
        assertEquals("billing", saved.get(0).getAppName());
        assertEquals(Boolean.TRUE, saved.get(0).getEnabled());
    }

    @Test
    public void testApplyUpdateRetainsScopedStatesAndLeavesOtherApplicationsUntouched() {
        final List<AuthPathDO> existing = List.of(storedPath("/disabled", "orders", false), storedPath("/active", "orders", true),
                storedPath("/duplicate", "orders", false), storedPath("/duplicate", "orders", true), storedPath("/removed", "orders", false));
        final AuthPathDO otherApplicationPath = storedPath("/new", "billing", false);
        AuthApplyDTO update = buildAuthApplyDTO();
        update.setAppName("orders");
        update.setPathList(List.of("/disabled", "/active", "/duplicate", "/new"));
        given(appAuthMapper.findByAppKey(update.getAppKey())).willReturn(appAuthDO);
        given(authPathMapper.findByAuthIdAndAppName(appAuthDO.getId(), "orders")).willReturn(existing);
        given(authPathMapper.findByAuthId(appAuthDO.getId())).willReturn(List.of(otherApplicationPath));

        assertEquals(CommonErrorCode.SUCCESSFUL, appAuthService.applyUpdate(update).getCode().intValue());

        ArgumentCaptor<List<AuthPathDO>> saved = ArgumentCaptor.forClass(List.class);
        verify(authPathMapper).batchSave(saved.capture());
        assertEquals(List.of("/disabled", "/active", "/duplicate", "/new"), saved.getValue().stream().map(AuthPathDO::getPath).collect(Collectors.toList()));
        assertEquals(List.of(false, true, true, true), saved.getValue().stream().map(AuthPathDO::getEnabled).collect(Collectors.toList()));
        verify(authPathMapper).deleteByAuthIdAndAppName(appAuthDO.getId(), "orders");
        verify(authPathMapper, never()).deleteByAuthId(any());
        assertEquals(Boolean.FALSE, otherApplicationPath.getEnabled());
    }

    @Test
    public void testCreateOrUpdate() {
        AppAuthDTO insertAppAuthDTO = buildAppAuthDTO();
        given(this.appAuthMapper.insertSelective(any())).willReturn(1);
        assertThat(this.appAuthService.createOrUpdate(insertAppAuthDTO), greaterThan(0));

        AppAuthDTO updateAppAuthDTO = buildAppAuthDTO(UUIDUtils.getInstance().generateShortUuid());
        given(this.appAuthMapper.updateSelective(any())).willReturn(1);
        assertThat(this.appAuthService.createOrUpdate(updateAppAuthDTO), greaterThan(0));
    }

    @ParameterizedTest
    @ValueSource(strings = {"ns-A", SYS_DEFAULT_NAMESPACE_ID})
    public void testDeletePreservesNamespace(final String namespaceId) {
        appAuthDO.setNamespaceId(namespaceId);
        List<String> ids = Collections.singletonList(appAuthDO.getId());
        given(appAuthMapper.selectByIds(ids)).willReturn(Collections.singletonList(appAuthDO));
        given(appAuthMapper.deleteByIds(ids)).willReturn(1);

        assertEquals(1, appAuthService.delete(ids));

        verify(authParamMapper).deleteByAuthIds(ids);
        verify(authPathMapper).deleteByAuthIds(ids);
        ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher).publishEvent(eventCaptor.capture());
        assertDeleteEvent(eventCaptor.getValue(), namespaceId, appAuthDO.getAppKey());
    }

    @Test
    public void testDeletePublishesOneEventPerNamespace() {
        AppAuthDO first = buildAppAuthDO("auth-A1", "ns-A");
        AppAuthDO second = buildAppAuthDO("auth-B", "ns-B");
        AppAuthDO third = buildAppAuthDO("auth-A2", "ns-A");
        AppAuthDO defaultAuth = buildAppAuthDO("auth-default", SYS_DEFAULT_NAMESPACE_ID);
        List<AppAuthDO> authList = List.of(first, second, third, defaultAuth);
        List<String> ids = authList.stream().map(AppAuthDO::getId).collect(Collectors.toList());
        given(appAuthMapper.selectByIds(ids)).willReturn(authList);
        given(appAuthMapper.deleteByIds(ids)).willReturn(authList.size());

        assertEquals(authList.size(), appAuthService.delete(ids));

        verify(authParamMapper).deleteByAuthIds(ids);
        verify(authPathMapper).deleteByAuthIds(ids);
        ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher, times(3)).publishEvent(eventCaptor.capture());
        Map<String, DataChangedEvent> events = eventCaptor.getAllValues().stream()
                .collect(Collectors.toMap(DataChangedEvent::getNamespaceId, event -> event));
        assertEquals(Set.of("ns-A", "ns-B", SYS_DEFAULT_NAMESPACE_ID), events.keySet());
        assertDeleteEvent(events.get("ns-A"), "ns-A", first.getAppKey(), third.getAppKey());
        assertDeleteEvent(events.get("ns-B"), "ns-B", second.getAppKey());
        assertDeleteEvent(events.get(SYS_DEFAULT_NAMESPACE_ID), SYS_DEFAULT_NAMESPACE_ID, defaultAuth.getAppKey());
    }

    @Test
    public void testDeleteFallsBackToDefaultNamespaceWhenMissing() {
        AppAuthDO legacyAuth = buildAppAuthDO("auth-legacy", null);
        AppAuthDO defaultAuth = buildAppAuthDO("auth-default", SYS_DEFAULT_NAMESPACE_ID);
        List<AppAuthDO> authList = List.of(legacyAuth, defaultAuth);
        List<String> ids = authList.stream().map(AppAuthDO::getId).collect(Collectors.toList());
        given(appAuthMapper.selectByIds(ids)).willReturn(authList);
        given(appAuthMapper.deleteByIds(ids)).willReturn(authList.size());

        assertEquals(authList.size(), appAuthService.delete(ids));

        ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher).publishEvent(eventCaptor.capture());
        assertDeleteEvent(eventCaptor.getValue(), SYS_DEFAULT_NAMESPACE_ID, legacyAuth.getAppKey(), defaultAuth.getAppKey());
    }

    @ParameterizedTest
    @NullAndEmptySource
    public void testDeleteWithoutIdsDoesNotPublish(final List<String> ids) {
        assertEquals(0, appAuthService.delete(ids));

        verifyNoInteractions(appAuthMapper, authParamMapper, authPathMapper, eventPublisher);
    }

    @Test
    public void testDeleteMissingRecordsDoesNotPublish() {
        List<String> ids = Collections.singletonList(appAuthDO.getId());
        given(appAuthMapper.selectByIds(ids)).willReturn(Collections.emptyList());

        assertEquals(0, appAuthService.delete(ids));

        verify(appAuthMapper, never()).deleteByIds(any());
        verifyNoInteractions(authParamMapper, authPathMapper, eventPublisher);
    }

    @ParameterizedTest
    @ValueSource(ints = {0, -1})
    public void testDeleteWithoutAffectedRowsDoesNotPublish(final int affectCount) {
        List<String> ids = Collections.singletonList(appAuthDO.getId());
        given(appAuthMapper.selectByIds(ids)).willReturn(Collections.singletonList(appAuthDO));
        given(appAuthMapper.deleteByIds(ids)).willReturn(affectCount);

        assertEquals(affectCount, appAuthService.delete(ids));

        verifyNoInteractions(authParamMapper, authPathMapper, eventPublisher);
    }

    private void assertDeleteEvent(final DataChangedEvent event, final String namespaceId, final String... appKeys) {
        assertEquals(ConfigGroupEnum.APP_AUTH, event.getGroupKey());
        assertEquals(DataEventTypeEnum.DELETE, ReflectionTestUtils.invokeMethod(event, "getEventType"));
        assertEquals(namespaceId, event.getNamespaceId());
        assertEquals(appKeys.length, event.getSource().size());
        List<AppAuthData> authData = event.getSource().stream().map(AppAuthData.class::cast).collect(Collectors.toList());
        authData.forEach(data -> assertEquals(namespaceId, data.getNamespaceId()));
        assertEquals(Set.of(appKeys), authData.stream().map(AppAuthData::getAppKey).collect(Collectors.toSet()));
    }

    @Test
    public void testOpened() {
        BatchCommonDTO batchCommonDTO = new BatchCommonDTO();
        batchCommonDTO.setEnabled(Boolean.TRUE);
        batchCommonDTO.setIds(Collections.singletonList(appAuthDO.getId()));
        assertEquals(AdminConstants.ID_NOT_EXIST, this.appAuthService.opened(batchCommonDTO.getIds(), batchCommonDTO.getEnabled()));

        given(this.appAuthMapper.selectById(appAuthDO.getId())).willReturn(appAuthDO);
        given(this.appAuthMapper.selectByIds(Collections.singletonList(appAuthDO.getId()))).willReturn(Collections.singletonList(appAuthDO));
        assertEquals(StringUtils.EMPTY, this.appAuthService.opened(batchCommonDTO.getIds(), batchCommonDTO.getEnabled()));
        AppAuthVO appAuthVO = this.appAuthService.findById(appAuthDO.getId());
        assertEquals(Boolean.TRUE, appAuthVO.getOpen());
    }

    @Test
    public void testEnabled() {
        BatchCommonDTO batchCommonDTO = new BatchCommonDTO();
        batchCommonDTO.setEnabled(Boolean.TRUE);
        batchCommonDTO.setIds(Collections.singletonList(appAuthDO.getId()));
        assertEquals(AdminConstants.ID_NOT_EXIST, this.appAuthService.enabled(batchCommonDTO.getIds(), batchCommonDTO.getEnabled()));

        given(this.appAuthMapper.selectById(appAuthDO.getId())).willReturn(appAuthDO);
        given(this.appAuthMapper.selectByIds(Collections.singletonList(appAuthDO.getId()))).willReturn(Collections.singletonList(appAuthDO));
        assertEquals(StringUtils.EMPTY, this.appAuthService.enabled(batchCommonDTO.getIds(), batchCommonDTO.getEnabled()));
        AppAuthVO appAuthVO = this.appAuthService.findById(appAuthDO.getId());
        assertEquals(Boolean.TRUE, appAuthVO.getEnabled());
    }

    @Test
    public void testFindById() {
        String authId = UUIDUtils.getInstance().generateShortUuid();
        String appName = "testAppName";
        String appParam = "{\"type\": \"test\"}";
        AuthParamDO authParamDO = AuthParamDO.create(authId, appName, appParam);
        List<AuthParamDO> authParamDOList = Collections.singletonList(authParamDO);
        given(this.authParamMapper.findByAuthId(eq(appAuthDO.getId()))).willReturn(authParamDOList);
        given(this.appAuthMapper.selectById(eq(appAuthDO.getId()))).willReturn(appAuthDO);
        AppAuthVO appAuthVO = this.appAuthService.findById(appAuthDO.getId());
        assertNotNull(appAuthVO);
        assertEquals(appAuthDO.getId(), appAuthVO.getId());
        assertNotNull(appAuthVO.getAuthParamList());
    }

    @Test
    public void testDetailPath() {
        AuthPathDO authPathDO = new AuthPathDO();
        String authPathDoId = UUIDUtils.getInstance().generateShortUuid();
        String authPathDOAuthId = UUIDUtils.getInstance().generateShortUuid();
        List<AuthPathVO> authPathVOListEmpty = this.appAuthService.detailPath(authPathDOAuthId);
        assertEquals(0, authPathVOListEmpty.size());
        authPathDO.setId(authPathDoId);
        authPathDO.setAuthId(authPathDOAuthId);
        given(this.authPathMapper.findByAuthId(eq(authPathDOAuthId))).willReturn(Collections.singletonList(authPathDO));
        List<AuthPathVO> authPathVOList = this.appAuthService.detailPath(authPathDOAuthId);
        assertEquals(1, authPathVOList.size());
        assertEquals(authPathDoId, authPathVOList.get(0).getId());
    }

    @Test
    public void testListByPage() throws Exception {
        given(this.appAuthMapper.selectByQuery(any())).willReturn(Collections.singletonList(appAuthDO));
        AppAuthQuery appAuthQuery = new AppAuthQuery();
        appAuthQuery.setPageParameter(new PageParameter());
        CommonPager<AppAuthListVO> appAuthListVOCommonPager = this.appAuthService.listByPage(appAuthQuery);
        assertEquals(1, appAuthListVOCommonPager.getDataList().size());
        AppAuthListVO appAuthListVO = appAuthListVOCommonPager.getDataList().get(0);
        assertEquals(AppAuthListVO.class, appAuthListVO.getClass());
        assertEquals(appAuthDO.getAppKey(), appAuthListVO.getAppKey());
        assertEquals(appAuthDO.getNamespaceId(), appAuthListVO.getNamespaceId());
        String json = new ObjectMapper().writeValueAsString(appAuthListVOCommonPager);
        Assertions.assertFalse(json.contains("appSecret"));
        Assertions.assertFalse(json.contains(appAuthDO.getAppSecret()));
    }

    @Test
    public void testSearchByCondition() throws Exception {
        given(this.appAuthMapper.selectByCondition(any())).willReturn(Collections.singletonList(appAuthDO));
        List<AppAuthListVO> appAuthListVOList = this.appAuthService.searchByCondition(new AppAuthQuery());
        assertEquals(1, appAuthListVOList.size());
        assertEquals(AppAuthListVO.class, appAuthListVOList.get(0).getClass());
        String json = new ObjectMapper().writeValueAsString(appAuthListVOList);
        Assertions.assertFalse(json.contains("appSecret"));
        Assertions.assertFalse(json.contains(appAuthDO.getAppSecret()));
    }

    @Test
    public void testUpdateAppSecretByAppKey() {
        String newAppSecret = SignUtils.generateKey();
        appAuthDO.setAppSecret(newAppSecret);
        given(this.appAuthMapper.updateAppSecretByAppKey(appAuthDO.getAppKey(), appAuthDO.getAppSecret())).willReturn(1);
        ShenyuAdminResult result = this.appAuthService.updateAppSecretByAppKey(appAuthDO.getAppKey(), appAuthDO.getAppSecret());
        assertThat((int) result.getData(), greaterThan(0));
    }

    @Test
    public void testListAll() {
        given(this.appAuthMapper.selectAll()).willReturn(Collections.singletonList(appAuthDO));
        List<AppAuthData> appAuthDataList = this.appAuthService.listAll();
        assertEquals(1, appAuthDataList.size());
        assertEquals(appAuthDO.getAppKey(), appAuthDataList.get(0).getAppKey());
    }

    @Test
    public void testListAllData() {
        given(this.appAuthMapper.selectAll()).willReturn(Collections.singletonList(appAuthDO));
        List<AppAuthVO> appAuthDataList = this.appAuthService.listAllData();
        assertEquals(1, appAuthDataList.size());
        assertEquals(appAuthDO.getAppKey(), appAuthDataList.get(0).getAppKey());
    }

    @Test
    public void testImportData() {
        List<AppAuthDO> list = Lists.newArrayList(new AppAuthDO());
        when(appAuthMapper.selectAll()).thenReturn(list);

        AppAuthDTO appAuthDTO = buildAppAuthDTO();
        final List<AppAuthDTO> appAuthDTOList = Collections.singletonList(appAuthDTO);
        given(this.appAuthMapper.insertSelective(any())).willReturn(1);

        ConfigImportResult configImportResult = this.appAuthService.importData(appAuthDTOList);

        assertNotNull(configImportResult);
        Assertions.assertEquals(configImportResult.getSuccessCount(), appAuthDTOList.size());
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testImportDataPublishesCreateEventWithPathsAndParams() {
        when(appAuthMapper.selectAll()).thenReturn(Collections.emptyList());
        when(appAuthMapper.insertSelective(any())).thenReturn(1);
        AppAuthDTO appAuthDTO = buildAppAuthDTO();
        appAuthDTO.setNamespaceId("namespace-import");
        appAuthDTO.setAuthPathList(Collections.singletonList(requestedPath("/imported", "testAppName", true)));
        appAuthDTO.setAuthParamList(Collections.singletonList(buildAuthParamDTO()));

        ConfigImportResult result = this.appAuthService.importData(Collections.singletonList(appAuthDTO));

        assertEquals(1, result.getSuccessCount());
        ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher).publishEvent(eventCaptor.capture());
        DataChangedEvent event = eventCaptor.getValue();
        assertEquals(ConfigGroupEnum.APP_AUTH, event.getGroupKey());
        assertEquals(DataEventTypeEnum.CREATE, ReflectionTestUtils.invokeMethod(event, "getEventType"));
        assertEquals("namespace-import", event.getNamespaceId());
        List<AppAuthData> dataList = (List<AppAuthData>) event.getSource();
        assertEquals(1, dataList.size());
        AppAuthData data = dataList.get(0);
        assertEquals("testAppKey", data.getAppKey());
        assertEquals("namespace-import", data.getNamespaceId());
        assertEquals(1, data.getPathDataList().size());
        assertEquals("/imported", data.getPathDataList().get(0).getPath());
        assertEquals(1, data.getParamDataList().size());
        assertEquals("testAppName", data.getParamDataList().get(0).getAppName());
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testNamespaceImportDataPublishesCreateEvent() {
        String namespace = "namespace-import";
        when(appAuthMapper.selectAllByNamespaceId(namespace)).thenReturn(Collections.emptyList());
        when(appAuthMapper.insertSelective(any())).thenReturn(1);

        ConfigImportResult result = this.appAuthService.importData(namespace, Collections.singletonList(buildAppAuthDTO()));

        assertEquals(1, result.getSuccessCount());
        ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher).publishEvent(eventCaptor.capture());
        DataChangedEvent event = eventCaptor.getValue();
        assertEquals(ConfigGroupEnum.APP_AUTH, event.getGroupKey());
        assertEquals(DataEventTypeEnum.CREATE, ReflectionTestUtils.invokeMethod(event, "getEventType"));
        assertEquals(namespace, event.getNamespaceId());
        List<AppAuthData> dataList = (List<AppAuthData>) event.getSource();
        assertEquals(1, dataList.size());
        assertEquals(namespace, dataList.get(0).getNamespaceId());
        assertEquals("testAppKey", dataList.get(0).getAppKey());
    }

    @Test
    public void testImportAllDuplicatesDoesNotPublishEvent() {
        AppAuthDO existing = new AppAuthDO();
        existing.setAppKey("testAppKey");
        when(appAuthMapper.selectAll()).thenReturn(Collections.singletonList(existing));

        ConfigImportResult result = this.appAuthService.importData(Collections.singletonList(buildAppAuthDTO()));

        assertEquals(0, result.getSuccessCount());
        verifyNoInteractions(eventPublisher);
    }

    @Test
    @SuppressWarnings("unchecked")
    public void testPartialImportPublishesOnlyInsertedRecord() {
        AppAuthDO existing = new AppAuthDO();
        existing.setAppKey("existing-key");
        when(appAuthMapper.selectAll()).thenReturn(Collections.singletonList(existing));
        when(appAuthMapper.insertSelective(any())).thenReturn(1);
        AppAuthDTO duplicate = buildAppAuthDTO();
        duplicate.setAppKey("existing-key");
        AppAuthDTO fresh = buildAppAuthDTO();
        fresh.setAppKey("fresh-key");

        ConfigImportResult result = this.appAuthService.importData(List.of(duplicate, fresh));

        assertEquals(1, result.getSuccessCount());
        ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher).publishEvent(eventCaptor.capture());
        List<AppAuthData> dataList = (List<AppAuthData>) eventCaptor.getValue().getSource();
        assertEquals(1, dataList.size());
        assertEquals("fresh-key", dataList.get(0).getAppKey());
    }

    @Test
    public void testSyncData() {
        AppAuthDO authDO = new AppAuthDO();
        authDO.setNamespaceId("test");
        ArrayList<AppAuthDO> all = Lists.newArrayList(authDO);
        when(appAuthMapper.selectAll())
                .thenReturn(null)
                .thenReturn(Lists.newArrayList())
                .thenReturn(all);
        doNothing().when(eventPublisher).publishEvent(any());
        for (int i = 0; i < 3; i++) {
            appAuthService.syncData();
        }
        verify(eventPublisher, times(1)).publishEvent(any());
    }

    @Test
    public void testSyncEmptyDataByNamespaceId() {
        String namespaceId = "namespace-id";
        when(appAuthMapper.selectAllByNamespaceId(namespaceId)).thenReturn(Collections.emptyList());

        appAuthService.syncDataByNamespaceId(namespaceId);

        ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher).publishEvent(eventCaptor.capture());
        DataChangedEvent event = eventCaptor.getValue();
        assertEquals(ConfigGroupEnum.APP_AUTH, event.getGroupKey());
        assertEquals(namespaceId, event.getNamespaceId());
        assertEquals(Collections.emptyList(), event.getSource());
    }

    private void testApplyCreateParameterError() {
        testApplyCreateAppNameBlank();
        testApplyCreateMissingPathsWhenOpen();
    }

    private void testApplyCreateAppNameBlank() {
        AuthApplyDTO authApplyDTO = new AuthApplyDTO();
        authApplyDTO.setAppName("");
        ShenyuAdminResult parameterErrorResult = this.appAuthService.applyCreate(authApplyDTO);
        assertEquals(ShenyuResultMessage.PARAMETER_ERROR, parameterErrorResult.getMessage());
    }

    private void testApplyCreateMissingPathsWhenOpen() {
        AuthApplyDTO authApplyDTO = new AuthApplyDTO();
        authApplyDTO.setAppName("appName");
        authApplyDTO.setOpen(true);
        authApplyDTO.setPathList(Collections.emptyList());
        ShenyuAdminResult parameterErrorResult = this.appAuthService.applyCreate(authApplyDTO);
        assertEquals(ShenyuResultMessage.PARAMETER_ERROR, parameterErrorResult.getMessage());
    }

    private void testApplyCreateSuccess() {
        AuthApplyDTO newAuthApplyDTO = buildAuthApplyDTO();
        given(this.appAuthMapper.insert(any())).willReturn(1);
        given(this.authParamMapper.save(any())).willReturn(1);
        ShenyuAdminResult successResult = this.appAuthService.applyCreate(newAuthApplyDTO);
        assertEquals(ShenyuResultMessage.CREATE_SUCCESS, successResult.getMessage());
    }

    private void testApplyUpdateParameterError() {
        testApplyUpdateAppNameBlank();
        testApplyUpdateMissingPathsWhenOpen();
    }

    private void testApplyUpdateAppNameBlank() {
        AuthApplyDTO authApplyDTO = new AuthApplyDTO();
        authApplyDTO.setAppName("");
        ShenyuAdminResult parameterErrorResult = this.appAuthService.applyUpdate(authApplyDTO);
        assertEquals(ShenyuResultMessage.PARAMETER_ERROR, parameterErrorResult.getMessage());
    }

    private void testApplyUpdateMissingPathsWhenOpen() {
        AuthApplyDTO authApplyDTO = new AuthApplyDTO();
        authApplyDTO.setAppName("appName");
        authApplyDTO.setOpen(true);
        authApplyDTO.setPathList(Collections.emptyList());
        ShenyuAdminResult parameterErrorResult = this.appAuthService.applyUpdate(authApplyDTO);
        assertEquals(ShenyuResultMessage.PARAMETER_ERROR, parameterErrorResult.getMessage());
    }

    private void testApplyUpdateAppKeyNotExist() {
        ShenyuAdminResult appKeyNotExistResult = this.appAuthService.applyUpdate(buildAuthApplyDTO());
        assertEquals(ShenyuResultMessage.APPKEY_NOT_EXIST_ERROR, appKeyNotExistResult.getMessage());
    }

    private void testApplyUpdateSuccess() {
        final AuthApplyDTO authApplyDTO = buildAuthApplyDTO();
        appAuthDO.setOpen(false);
        AuthPathDO authPathDO = new AuthPathDO();
        String authPathDoId = UUIDUtils.getInstance().generateShortUuid();
        String authPathDOAuthId = UUIDUtils.getInstance().generateShortUuid();
        authPathDO.setId(authPathDoId);
        authPathDO.setAuthId(authPathDOAuthId);
        String appName = "testAppName";
        String appParam = "{\"type\": \"test\"}";
        AuthParamDO authParamDO = AuthParamDO.create(appAuthDO.getId(), appName, appParam);
        List<AuthParamDO> authParamDOList = Collections.singletonList(authParamDO);
        given(this.authPathMapper.findByAuthIdAndAppName(
                eq(appAuthDO.getId()), eq(authApplyDTO.getAppName()))).willReturn(Collections.singletonList(authPathDO));
        given(this.appAuthMapper.findByAppKey(appAuthDO.getAppKey())).willReturn(appAuthDO);
        given(authPathMapper.findByAuthId(eq(appAuthDO.getId()))).willReturn(Collections.singletonList(authPathDO));
        given(authParamMapper.findByAuthId(eq(appAuthDO.getId()))).willReturn(authParamDOList);
        ShenyuAdminResult successResult = this.appAuthService.applyUpdate(authApplyDTO);
        assertEquals(ShenyuResultMessage.UPDATE_SUCCESS, successResult.getMessage());
        verify(appAuthMapper).updateSelective(argThat(updated -> authApplyDTO.getUserId().equals(updated.getUserId())
                && authApplyDTO.getPhone().equals(updated.getPhone())
                && authApplyDTO.getExtInfo().equals(updated.getExtInfo())
                && Boolean.TRUE.equals(updated.getOpen())));
        verify(authPathMapper).batchSave(argThat(paths -> paths.size() == 1
                && authApplyDTO.getPathList().get(0).equals(paths.get(0).getPath())));
        ArgumentCaptor<DataChangedEvent> eventCaptor = ArgumentCaptor.forClass(DataChangedEvent.class);
        verify(eventPublisher).publishEvent(eventCaptor.capture());
        AppAuthData publishedData = (AppAuthData) eventCaptor.getValue().getSource().get(0);
        assertEquals(Boolean.TRUE, publishedData.getOpen());
    }

    private AuthApplyDTO buildAuthApplyDTO() {
        AuthApplyDTO authApplyDTO = new AuthApplyDTO();
        authApplyDTO.setAppKey("testAppKey");
        authApplyDTO.setAppName("testAppName");
        authApplyDTO.setAppParam("{\"appParam\":\"json\"}");
        authApplyDTO.setUserId("1");
        authApplyDTO.setExtInfo("{\"extInfo\":\"json\"}");
        authApplyDTO.setOpen(true);
        authApplyDTO.setPhone("18600000000");
        authApplyDTO.setPathList(Collections.singletonList("/testPath"));
        return authApplyDTO;
    }

    private AppAuthDTO buildAppAuthDTO() {
        return buildAppAuthDTO(null);
    }

    private AppAuthDTO buildAppAuthDTO(final String id) {
        AppAuthDTO appAuthDTO = new AppAuthDTO();
        appAuthDTO.setId(id);
        appAuthDTO.setAppKey("testAppKey");
        appAuthDTO.setAppSecret("testAppSecret");
        appAuthDTO.setUserId("1");
        appAuthDTO.setPhone("18600000000");
        appAuthDTO.setExtInfo("{\"extInfo\":\"json\"}");
        appAuthDTO.setOpen(true);
        appAuthDTO.setEnabled(false);
        return appAuthDTO;
    }

    private AppAuthDO buildAppAuthDO() {
        AppAuthDO appAuthDO = AppAuthDO.create(buildAppAuthDTO());
        Timestamp now = Timestamp.valueOf(LocalDateTime.now());
        appAuthDO.setDateCreated(now);
        appAuthDO.setDateUpdated(now);
        return appAuthDO;
    }

    private AppAuthDO buildAppAuthDO(final String id, final String namespaceId) {
        AppAuthDO auth = buildAppAuthDO();
        auth.setId(id);
        auth.setAppKey(id + "-key");
        auth.setNamespaceId(namespaceId);
        return auth;
    }

    private AuthParamDTO buildAuthParamDTO() {
        AuthParamDTO authParamDTO = new AuthParamDTO();
        authParamDTO.setAppName("testAppName");
        authParamDTO.setAppParam("{\"type\":\"test\"}");
        return authParamDTO;
    }

    private AuthPathDO storedPath(final String path, final String appName, final boolean enabled) {
        AuthPathDO stored = AuthPathDO.create(path, appAuthDO.getId(), appName);
        stored.setEnabled(enabled);
        return stored;
    }

    private AuthPathDTO requestedPath(final String path, final String appName, final Boolean enabled) {
        AuthPathDTO requested = new AuthPathDTO();
        requested.setPath(path);
        requested.setAppName(appName);
        requested.setEnabled(enabled);
        return requested;
    }

    private List<AuthPathDO> replacePaths(final String endpoint, final List<AuthPathDO> existing, final List<AuthPathDTO> requested) {
        final List<AuthPathDO> stored = new ArrayList<>(existing);
        AuthPathWarpDTO update = new AuthPathWarpDTO();
        update.setId(appAuthDO.getId());
        update.setAuthPathDTOList(requested);
        if ("path".equals(endpoint)) {
            given(appAuthMapper.selectById(appAuthDO.getId())).willReturn(appAuthDO);
        }
        given(authPathMapper.findByAuthId(appAuthDO.getId())).willAnswer(invocation -> new ArrayList<>(stored));
        doAnswer(invocation -> {
            stored.clear();
            return 1;
        }).when(authPathMapper).deleteByAuthId(appAuthDO.getId());
        doAnswer(invocation -> {
            List<AuthPathDO> replacement = invocation.getArgument(0);
            stored.addAll(replacement);
            return replacement.size();
        }).when(authPathMapper).batchSave(anyList());

        ShenyuAdminResult result;
        if ("path".equals(endpoint)) {
            result = appAuthService.updateDetailPath(update);
        } else {
            AppAuthDTO detail = buildAppAuthDTO(appAuthDO.getId());
            detail.setAuthPathList(requested);
            result = appAuthService.updateDetail(detail);
        }
        assertEquals(CommonErrorCode.SUCCESSFUL, result.getCode().intValue());
        return stored;
    }

    private AuthPathDTO buildAuthPathDTO() {
        AuthPathDTO authPathDTO = new AuthPathDTO();
        authPathDTO.setAppName("testAppName");
        authPathDTO.setPath("/test");
        return authPathDTO;
    }
}

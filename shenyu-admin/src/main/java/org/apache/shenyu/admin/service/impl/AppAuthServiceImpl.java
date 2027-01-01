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

import com.fasterxml.jackson.core.JsonProcessingException;
import com.fasterxml.jackson.databind.DeserializationFeature;
import com.fasterxml.jackson.databind.JsonNode;
import com.fasterxml.jackson.databind.ObjectMapper;
import com.fasterxml.jackson.databind.ObjectReader;
import com.github.pagehelper.Page;
import com.github.pagehelper.PageHelper;
import com.github.pagehelper.PageInfo;
import com.google.common.collect.Lists;
import com.google.common.collect.Sets;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.lang3.tuple.Pair;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.mapper.AppAuthMapper;
import org.apache.shenyu.admin.mapper.AuthParamMapper;
import org.apache.shenyu.admin.mapper.AuthPathMapper;
import org.apache.shenyu.admin.mapper.AppAuthRequestMapper;
import org.apache.shenyu.admin.model.dto.AppAuthDTO;
import org.apache.shenyu.admin.model.dto.AuthApplyDTO;
import org.apache.shenyu.admin.model.dto.AuthParamDTO;
import org.apache.shenyu.admin.model.dto.AuthPathDTO;
import org.apache.shenyu.admin.model.dto.AuthPathWarpDTO;
import org.apache.shenyu.admin.model.entity.AppAuthDO;
import org.apache.shenyu.admin.model.entity.AuthParamDO;
import org.apache.shenyu.admin.model.entity.AuthPathDO;
import org.apache.shenyu.admin.model.entity.AppAuthRequestDO;
import org.apache.shenyu.admin.model.entity.BaseDO;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageCondition;
import org.apache.shenyu.admin.model.page.PageResultUtils;
import org.apache.shenyu.admin.model.query.AppAuthQuery;
import org.apache.shenyu.admin.model.result.ConfigImportResult;
import org.apache.shenyu.admin.model.result.ShenyuAdminResult;
import org.apache.shenyu.admin.model.vo.AppAuthListVO;
import org.apache.shenyu.admin.model.vo.AppAuthVO;
import org.apache.shenyu.admin.model.vo.AuthParamVO;
import org.apache.shenyu.admin.model.vo.AuthPathVO;
import org.apache.shenyu.admin.service.AppAuthService;
import org.apache.shenyu.admin.service.permission.NamespacePermissionResolver;
import org.apache.shenyu.admin.transfer.AppAuthTransfer;
import org.apache.shenyu.admin.utils.Assert;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.AppAuthData;
import org.apache.shenyu.common.dto.AuthParamData;
import org.apache.shenyu.common.dto.AuthPathData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.utils.SignUtils;
import org.apache.shenyu.common.utils.UUIDUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.stream.Collectors;

import static org.apache.shenyu.admin.service.permission.NamespacePermissionResolver.persistedNamespaceOf;

/**
 * Implementation of the {@link org.apache.shenyu.admin.service.AppAuthService}.
 */
@Service
public class AppAuthServiceImpl implements AppAuthService {

    private static final Logger LOG = LoggerFactory.getLogger(AppAuthServiceImpl.class);

    private static final String ADD_PERMISSION = "system:authen:add";

    private static final String EDIT_PERMISSION = "system:authen:edit";

    private static final String EDIT_RESOURCE_DETAILS_PERMISSION = "system:authen:editResourceDetails";

    private static final String LIST_PERMISSION = "system:authen:list";

    private static final String DELETE_PERMISSION = "system:authen:delete";

    private static final String DISABLE_PERMISSION = "system:authen:disable";

    private static final String OPEN_PERMISSION = "system:authen:open";

    private static final ObjectReader STRICT_JSON_READER = new ObjectMapper().reader()
            .with(DeserializationFeature.FAIL_ON_TRAILING_TOKENS);

    private final AppAuthMapper appAuthMapper;

    private final ApplicationEventPublisher eventPublisher;

    private final AuthParamMapper authParamMapper;

    private final AuthPathMapper authPathMapper;

    private final AppAuthRequestMapper appAuthRequestMapper;

    private final NamespacePermissionResolver namespacePermissionResolver;

    public AppAuthServiceImpl(final AppAuthMapper appAuthMapper,
                              final ApplicationEventPublisher eventPublisher,
                              final AuthParamMapper authParamMapper,
                              final AuthPathMapper authPathMapper,
                              final AppAuthRequestMapper appAuthRequestMapper,
                              final NamespacePermissionResolver namespacePermissionResolver) {
        this.appAuthMapper = appAuthMapper;
        this.eventPublisher = eventPublisher;
        this.authParamMapper = authParamMapper;
        this.authPathMapper = authPathMapper;
        this.appAuthRequestMapper = appAuthRequestMapper;
        this.namespacePermissionResolver = namespacePermissionResolver;
    }

    @Override
    public PageInfo<AppAuthListVO> searchByPage(final PageCondition<AppAuthQuery> pageCondition) {
        final AppAuthQuery condition = pageCondition.getCondition();
        // PageHelper pages the first query, so finish the permission lookups before starting the page.
        requireSearchPermission(condition);
        try (Page<AppAuthDO> page = PageHelper.startPage(pageCondition.getPageNum(), pageCondition.getPageSize())) {
            appAuthMapper.selectByCondition(condition);
            return page.toPageInfo(AppAuthTransfer.INSTANCE::mapToListVO);
        }
    }

    @Override
    public List<AppAuthListVO> searchByCondition(final AppAuthQuery condition) {
        requireSearchPermission(condition);
        final List<AppAuthDO> appAuthDOS = appAuthMapper.selectByCondition(condition);
        return appAuthDOS.stream().map(AppAuthTransfer.INSTANCE::mapToListVO).toList();
    }

    private void requireSearchPermission(final AppAuthQuery condition) {
        // The collection overload requires a global grant for a missing or blank namespace.
        namespacePermissionResolver.requirePermission(Collections.singleton(condition.getNamespaceId()), LIST_PERMISSION);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public ShenyuAdminResult applyCreate(final AuthApplyDTO authApplyDTO) {
        // nothing is stored yet, so the namespace is the one the auth is created in
        namespacePermissionResolver.requirePermission(authApplyDTO.getNamespaceId(), ADD_PERMISSION);
        if (StringUtils.isBlank(authApplyDTO.getAppName())
                || hasMissingPathsWhenOpen(authApplyDTO)) {
            return ShenyuAdminResult.error(ShenyuResultMessage.PARAMETER_ERROR);
        }
        AppAuthDO appAuthDO = AppAuthDO.create(authApplyDTO);
        appAuthMapper.insert(appAuthDO);
        // save authParam
        AuthParamDO authParamDO = AuthParamDO.create(appAuthDO.getId(), authApplyDTO.getAppName(), authApplyDTO.getAppParam());
        authParamMapper.save(authParamDO);

        AppAuthData data = AppAuthData.builder()
                .appKey(appAuthDO.getAppKey())
                .appSecret(appAuthDO.getAppSecret())
                .open(appAuthDO.getOpen())
                .enabled(appAuthDO.getEnabled())
                .namespaceId(appAuthDO.getNamespaceId())
                .paramDataList(Lists.newArrayList(new AuthParamData(authParamDO.getAppName(), authParamDO.getAppParam())))
                .build();

        // save authPath
        if (Boolean.TRUE.equals(appAuthDO.getOpen())) {
            // auth_path has no unique key, so write each requested path once
            List<AuthPathDO> collect = authApplyDTO.getPathList()
                    .stream()
                    .distinct()
                    .map(path -> AuthPathDO.create(path, appAuthDO.getId(), authApplyDTO.getAppName()))
                    .collect(Collectors.toList());
            authPathMapper.batchSave(collect);
            data.setPathDataList(collect.stream().map(authPathDO ->
                            AuthPathData.builder().appName(authPathDO.getAppName()).path(authPathDO.getPath()).enabled(authPathDO.getEnabled()).build())
                    .collect(Collectors.toList()));
        }

        eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.APP_AUTH, DataEventTypeEnum.CREATE,
                Collections.singletonList(data)));

        return ShenyuAdminResult.success(ShenyuResultMessage.CREATE_SUCCESS);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public ShenyuAdminResult applyUpdate(final AuthApplyDTO authApplyDTO) {
        AppAuthDO appAuthDO = appAuthMapper.findByAppKey(authApplyDTO.getAppKey());
        // authorized against the namespace the auth is stored in, whichever namespace the request names
        namespacePermissionResolver.requirePermission(persistedNamespaceOf(appAuthDO, AppAuthDO::getNamespaceId), ADD_PERMISSION);
        Assert.isTrue(Objects.isNull(appAuthDO) || Objects.equals(appAuthDO.getNamespaceId(), authApplyDTO.getNamespaceId()),
                "App auth does not belong to namespace: " + authApplyDTO.getNamespaceId());
        if (StringUtils.isAnyBlank(authApplyDTO.getAppKey(), authApplyDTO.getAppName())
                || hasMissingPathsWhenOpen(authApplyDTO)) {
            return ShenyuAdminResult.error(ShenyuResultMessage.PARAMETER_ERROR);
        }
        if (Objects.isNull(appAuthDO)) {
            return ShenyuAdminResult.error(ShenyuResultMessage.APPKEY_NOT_EXIST_ERROR);
        }
        AuthParamDO authParamDO = authParamMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName());
        boolean replacesAppParam = Objects.nonNull(authParamDO) && Objects.nonNull(authApplyDTO.getAppParam())
                && !sameAppParam(authParamDO.getAppParam(), authApplyDTO.getAppParam());
        boolean changesOpen = Objects.nonNull(authApplyDTO.getOpen())
                && Boolean.TRUE.equals(appAuthDO.getOpen()) != Boolean.TRUE.equals(authApplyDTO.getOpen());
        List<AuthPathDO> existList = Boolean.TRUE.equals(authApplyDTO.getOpen())
                ? authPathMapper.findByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName())
                : Collections.emptyList();
        boolean replacesPaths = CollectionUtils.isNotEmpty(existList) && !samePaths(existList, authApplyDTO.getPathList());
        if (replacesAppParam || changesOpen || replacesPaths) {
            // replacing a stored parameter, switching path authorization or replacing stored paths is an edit,
            // checked before any write in the namespace the auth is stored in; a first parameter or path set is an add
            namespacePermissionResolver.requirePermission(appAuthDO.getNamespaceId(), EDIT_PERMISSION);
        }
        appAuthDO.setUserId(authApplyDTO.getUserId());
        appAuthDO.setPhone(authApplyDTO.getPhone());
        appAuthDO.setExtInfo(authApplyDTO.getExtInfo());
        if (Objects.nonNull(authApplyDTO.getOpen())) {
            appAuthDO.setOpen(authApplyDTO.getOpen());
        }
        appAuthMapper.updateSelective(appAuthDO);

        if (Objects.isNull(authParamDO)) {
            authParamMapper.save(AuthParamDO.create(appAuthDO.getId(), authApplyDTO.getAppName(), authApplyDTO.getAppParam()));
        } else if (replacesAppParam) {
            authParamDO.setAppParam(authApplyDTO.getAppParam());
            authParamMapper.update(authParamDO);
        }

        if (Boolean.TRUE.equals(authApplyDTO.getOpen())) {
            if (CollectionUtils.isNotEmpty(existList)) {
                authPathMapper.deleteByAuthIdAndAppName(appAuthDO.getId(), authApplyDTO.getAppName());
            }
            // a resend may repeat a path; auth_path has no unique key, so write each path once
            List<AuthPathDO> collect = authApplyDTO.getPathList()
                    .stream()
                    .distinct()
                    .map(path -> AuthPathDO.create(path, appAuthDO.getId(), authApplyDTO.getAppName()))
                    .collect(Collectors.toList());
            retainPathStates(collect, existList);
            authPathMapper.batchSave(collect);
        }

        eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.APP_AUTH, DataEventTypeEnum.UPDATE,
                Collections.singletonList(buildByEntity(appAuthDO))));

        return ShenyuAdminResult.success(ShenyuResultMessage.UPDATE_SUCCESS);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public ShenyuAdminResult updateDetail(final AppAuthDTO appAuthDTO) {
        final AppAuthDO stored = appAuthMapper.selectById(appAuthDTO.getId());
        // authorized against the namespace the auth is stored in, whichever namespace the request names
        namespacePermissionResolver.requirePermission(persistedNamespaceOf(stored, AppAuthDO::getNamespaceId), EDIT_PERMISSION);
        if (Objects.isNull(stored)) {
            return ShenyuAdminResult.error(AdminConstants.ID_NOT_EXIST);
        }
        // the update and its event carry the namespace of the request, so it must be the one the auth is stored in
        Assert.isTrue(Objects.equals(stored.getNamespaceId(), appAuthDTO.getNamespaceId()),
                "App auth does not belong to namespace: " + appAuthDTO.getNamespaceId());
        AppAuthDO appAuthDO = AppAuthTransfer.INSTANCE.mapToEntity(appAuthDTO);
        appAuthMapper.updateSelective(appAuthDO);
        List<AuthParamDTO> authParamDTOList = appAuthDTO.getAuthParamList();
        if (CollectionUtils.isNotEmpty(authParamDTOList)) {
            authParamMapper.deleteByAuthId(appAuthDTO.getId());

            List<AuthParamDO> authParamDOList = authParamDTOList.stream()
                    .map(dto -> AuthParamDO.create(appAuthDTO.getId(), dto.getAppName(), dto.getAppParam()))
                    .collect(Collectors.toList());
            authParamMapper.batchSave(authParamDOList);
        }
        List<AuthPathDTO> authPathDTOList = appAuthDTO.getAuthPathList();
        if (CollectionUtils.isNotEmpty(authPathDTOList)) {
            final List<AuthPathDO> existingPaths = authPathMapper.findByAuthId(appAuthDTO.getId());
            authPathMapper.deleteByAuthId(appAuthDTO.getId());

            List<AuthPathDO> authPathDOList = authPathDTOList.stream()
                    .filter(Objects::nonNull)
                    .map(dto -> AuthPathDO.create(dto.getPath(), appAuthDTO.getId(), dto.getAppName()))
                    .collect(Collectors.toList());
            retainPathStates(authPathDOList, existingPaths);
            authPathMapper.batchSave(authPathDOList);
        }

        AppAuthData appAuthData = buildByEntity(appAuthDO);
        eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.APP_AUTH,
                DataEventTypeEnum.UPDATE,
                Lists.newArrayList(appAuthData)));
        return ShenyuAdminResult.success();
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public ShenyuAdminResult updateDetailPath(final AuthPathWarpDTO authPathWarpDTO) {
        AppAuthDO appAuthDO = appAuthMapper.selectById(authPathWarpDTO.getId());
        namespacePermissionResolver.requirePermission(persistedNamespaceOf(appAuthDO, AppAuthDO::getNamespaceId), EDIT_RESOURCE_DETAILS_PERMISSION);
        if (Objects.isNull(appAuthDO)) {
            return ShenyuAdminResult.error(AdminConstants.ID_NOT_EXIST);
        }
        List<AuthPathDTO> authPathDTOList = authPathWarpDTO.getAuthPathDTOList();
        if (CollectionUtils.isNotEmpty(authPathDTOList)) {
            final List<AuthPathDO> existingPaths = authPathMapper.findByAuthId(appAuthDO.getId());
            authPathMapper.deleteByAuthId(authPathWarpDTO.getId());

            List<AuthPathDO> collect = authPathDTOList.stream()
                    .filter(Objects::nonNull)
                    .map(authPathDTO -> AuthPathDO.create(authPathDTO.getPath(), appAuthDO.getId(), authPathDTO.getAppName()))
                    .collect(Collectors.toList());
            retainPathStates(collect, existingPaths);
            authPathMapper.batchSave(collect);
        }
        eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.APP_AUTH,
                DataEventTypeEnum.UPDATE,
                Lists.newArrayList(buildByEntity(appAuthDO))));
        return ShenyuAdminResult.success();
    }

    private void retainPathStates(final List<AuthPathDO> replacement, final List<AuthPathDO> existing) {
        final Map<Pair<String, String>, Boolean> resourceEnabled = existing.stream()
                .collect(Collectors.toMap(path -> Pair.of(path.getPath(), path.getAppName()),
                        path -> Boolean.TRUE.equals(path.getEnabled()), Boolean::logicalOr));
        // For a label without an exact resource match, preserve the conservative state of the existing path.
        final Map<String, Boolean> pathEnabled = existing.stream()
                .collect(Collectors.toMap(AuthPathDO::getPath,
                        path -> Boolean.TRUE.equals(path.getEnabled()), Boolean::logicalAnd));
        replacement.forEach(path -> {
            final Boolean enabled = resourceEnabled.getOrDefault(Pair.of(path.getPath(), path.getAppName()), pathEnabled.get(path.getPath()));
            if (Objects.nonNull(enabled)) {
                path.setEnabled(enabled);
            }
        });
    }

    @Override
    public ShenyuAdminResult syncData() {
        List<AppAuthDO> appAuthDOList = appAuthMapper.selectAll();
        return syncData(appAuthDOList);
    }

    public ShenyuAdminResult syncData(final List<AppAuthDO> appAuthDOList) {
        if (CollectionUtils.isEmpty(appAuthDOList)) {
            return ShenyuAdminResult.success();
        }

        List<String> idList = appAuthDOList.stream().map(BaseDO::getId).collect(Collectors.toList());
        Map<String, List<AuthParamData>> paramMap = this.prepareAuthParamData(idList);
        Map<String, List<AuthPathData>> pathMap = this.prepareAuthPathData(idList);

        Map<String, List<AppAuthData>> namespaceDataList = appAuthDOList.stream()
                .filter(Objects::nonNull)
                .map(appAuthDO -> {
                    String id = appAuthDO.getId();
                    return buildByEntityWithParamAndPath(appAuthDO, paramMap.get(id), pathMap.get(id));
                })
                .collect(Collectors.groupingBy(AppAuthData::getNamespaceId));
        namespaceDataList.values().forEach(dataList -> {
            eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.APP_AUTH,
                    DataEventTypeEnum.REFRESH,
                    dataList));
        });

        return ShenyuAdminResult.success();
    }

    @Override
    public ShenyuAdminResult syncDataByNamespaceId(final String namespaceId) {
        List<AppAuthDO> appAuthDOList = appAuthMapper.selectAllByNamespaceId(namespaceId);
        if (CollectionUtils.isEmpty(appAuthDOList)) {
            eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.APP_AUTH,
                    DataEventTypeEnum.REFRESH, Collections.emptyList(), namespaceId));
            return ShenyuAdminResult.success();
        }
        return syncData(appAuthDOList);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public ConfigImportResult importData(final List<AppAuthDTO> authDataList) {
        if (CollectionUtils.isEmpty(authDataList)) {
            return ConfigImportResult.success();
        }
        StringBuilder errorMsgBuilder = new StringBuilder();
        int successCount = 0;
        List<AppAuthData> importedDataList = new ArrayList<>();
        // exist appKey set
        Set<String> existAppKeySet = Optional.of(
                        this.appAuthMapper.selectAll()
                                .stream()
                                .filter(Objects::nonNull)
                                .map(AppAuthDO::getAppKey)
                                .collect(Collectors.toSet()))
                .orElseGet(Sets::newHashSet);

        for (AppAuthDTO appAuth : authDataList) {
            String appKey = appAuth.getAppKey();
            if (existAppKeySet.contains(appKey)) {
                // already exists, just record fail info, and continue
                LOG.info("import auth data, appKey: {} already exists", appKey);
                errorMsgBuilder
                        .append(appKey)
                        .append(",");
                continue;
            }
            AppAuthDO appAuthDO = AppAuthTransfer.INSTANCE.mapToEntity(appAuth);
            // create
            String authId = UUIDUtils.getInstance().generateShortUuid();
            appAuthDO.setId(authId);
            int inserted = appAuthMapper.insertSelective(appAuthDO);
            if (inserted > 0) {
                successCount++;
                List<AuthPathDO> authPathDOS = Collections.emptyList();
                // auth path
                List<AuthPathDTO> authPathDTOList = appAuth.getAuthPathList();
                if (CollectionUtils.isNotEmpty(authPathDTOList)) {
                    authPathDOS = authPathDTOList
                            .stream()
                            .map(param -> AuthPathDO.create(param.getPath(), authId, param.getAppName()))
                            .collect(Collectors.toList());
                    authPathMapper.batchSave(authPathDOS);
                }

                List<AuthParamDO> authParamDOS = Collections.emptyList();
                // auth param
                List<AuthParamDTO> authParamVOList = appAuth.getAuthParamList();
                if (CollectionUtils.isNotEmpty(authParamVOList)) {
                    authParamDOS = authParamVOList
                            .stream()
                            .map(param -> AuthParamDO.create(authId, param.getAppName(), param.getAppParam()))
                            .collect(Collectors.toList());
                    authParamMapper.batchSave(authParamDOS);
                }
                importedDataList.add(buildImportedData(appAuthDO, authPathDOS, authParamDOS));
            }
        }
        publishImported(importedDataList);
        if (StringUtils.isNotEmpty(errorMsgBuilder)) {
            return ConfigImportResult.fail(successCount, "import fail appKey: " + errorMsgBuilder);
        }
        return ConfigImportResult.success(successCount);
    }
    
    @Override
    @Transactional(rollbackFor = Exception.class)
    public ConfigImportResult importData(final String namespace, final List<AppAuthDTO> authDataList) {
        if (CollectionUtils.isEmpty(authDataList)) {
            return ConfigImportResult.success();
        }
        StringBuilder errorMsgBuilder = new StringBuilder();
        int successCount = 0;
        List<AppAuthData> importedDataList = new ArrayList<>();
        // exist appKey set
        Set<String> existAppKeySet = Optional.of(
                        this.appAuthMapper.selectAllByNamespaceId(namespace)
                                .stream()
                                .filter(Objects::nonNull)
                                .map(AppAuthDO::getAppKey)
                                .collect(Collectors.toSet()))
                .orElseGet(Sets::newHashSet);
        
        for (AppAuthDTO appAuth : authDataList) {
            String appKey = appAuth.getAppKey();
            if (existAppKeySet.contains(appKey)) {
                // already exists, just record fail info, and continue
                LOG.info("import auth data, appKey: {} already exists", appKey);
                errorMsgBuilder
                        .append(appKey)
                        .append(",");
                continue;
            }
            AppAuthDO appAuthDO = AppAuthTransfer.INSTANCE.mapToEntity(appAuth);
            // create
            String authId = UUIDUtils.getInstance().generateShortUuid();
            appAuthDO.setId(authId);
            appAuthDO.setNamespaceId(namespace);
            int inserted = appAuthMapper.insertSelective(appAuthDO);
            if (inserted > 0) {
                existAppKeySet.add(appKey);
                successCount++;
                List<AuthPathDO> authPathDOS = Collections.emptyList();
                // auth path
                List<AuthPathDTO> authPathDTOList = appAuth.getAuthPathList();
                if (CollectionUtils.isNotEmpty(authPathDTOList)) {
                    authPathDOS = authPathDTOList
                            .stream()
                            .map(param -> AuthPathDO.create(param.getPath(), authId, param.getAppName()))
                            .collect(Collectors.toList());
                    authPathMapper.batchSave(authPathDOS);
                }
                
                List<AuthParamDO> authParamDOS = Collections.emptyList();
                // auth param
                List<AuthParamDTO> authParamVOList = appAuth.getAuthParamList();
                if (CollectionUtils.isNotEmpty(authParamVOList)) {
                    authParamDOS = authParamVOList
                            .stream()
                            .map(param -> AuthParamDO.create(authId, param.getAppName(), param.getAppParam()))
                            .collect(Collectors.toList());
                    authParamMapper.batchSave(authParamDOS);
                }
                importedDataList.add(buildImportedData(appAuthDO, authPathDOS, authParamDOS));
            }
        }
        publishImported(importedDataList);
        if (StringUtils.isNotEmpty(errorMsgBuilder)) {
            return ConfigImportResult.fail(successCount, "import fail appKey: " + errorMsgBuilder);
        }
        return ConfigImportResult.success(successCount);
    }

    private AppAuthData buildImportedData(final AppAuthDO appAuthDO, final List<AuthPathDO> authPathDOS,
                                          final List<AuthParamDO> authParamDOS) {
        AppAuthData data = AppAuthData.builder()
                .appKey(appAuthDO.getAppKey())
                .appSecret(appAuthDO.getAppSecret())
                .open(appAuthDO.getOpen())
                .enabled(appAuthDO.getEnabled())
                .namespaceId(appAuthDO.getNamespaceId())
                .build();
        if (CollectionUtils.isNotEmpty(authPathDOS)) {
            data.setPathDataList(authPathDOS.stream()
                    .map(pathDO -> new AuthPathData(pathDO.getAppName(), pathDO.getPath(), pathDO.getEnabled()))
                    .collect(Collectors.toList()));
        }
        if (CollectionUtils.isNotEmpty(authParamDOS)) {
            data.setParamDataList(authParamDOS.stream()
                    .map(paramDO -> new AuthParamData(paramDO.getAppName(), paramDO.getAppParam()))
                    .collect(Collectors.toList()));
        }
        return data;
    }

    private void publishImported(final List<AppAuthData> importedDataList) {
        if (CollectionUtils.isEmpty(importedDataList)) {
            return;
        }
        Map<String, List<AppAuthData>> dataByNamespace = importedDataList.stream()
                .collect(Collectors.groupingBy(
                        data -> StringUtils.defaultIfEmpty(data.getNamespaceId(), Constants.SYS_DEFAULT_NAMESPACE_ID),
                        LinkedHashMap::new, Collectors.toList()));
        dataByNamespace.forEach((namespaceId, dataList) -> {
            dataList.forEach(data -> data.setNamespaceId(namespaceId));
            eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.APP_AUTH,
                    DataEventTypeEnum.CREATE, dataList, namespaceId));
        });
    }
    
    
    /**
     * create or update application authority.
     *
     * @param appAuthDTO {@linkplain AppAuthDTO}
     * @return rows
     */
    @Override
    public int createOrUpdate(final AppAuthDTO appAuthDTO) {
        int appAuthCount;
        AppAuthDO appAuthDO = AppAuthDO.create(appAuthDTO);
        DataEventTypeEnum eventType;
        if (StringUtils.isBlank(appAuthDTO.getId())) {
            appAuthDO.setAppSecret(SignUtils.generateKey());
            appAuthCount = appAuthMapper.insertSelective(appAuthDO);
            eventType = DataEventTypeEnum.CREATE;
        } else {
            appAuthCount = appAuthMapper.updateSelective(appAuthDO);
            eventType = DataEventTypeEnum.UPDATE;
        }
        if (appAuthCount == 0) {
            return 0;
        }
        // publish AppAuthData's event
        AppAuthData data = AppAuthData.builder()
                .namespaceId(appAuthDO.getNamespaceId())
                .appKey(appAuthDO.getAppKey())
                .appSecret(appAuthDO.getAppSecret())
                .open(appAuthDO.getOpen())
                .enabled(appAuthDO.getEnabled())
                .paramDataList(null)
                .pathDataList(null)
                .build();
        eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.APP_AUTH, eventType, Collections.singletonList(data)));

        return appAuthCount;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public int delete(final List<String> ids) {
        if (CollectionUtils.isEmpty(ids)) {
            // nothing to resolve a namespace from, which leaves only the grant of a global role to permit the request
            namespacePermissionResolver.requirePermission(Collections.emptySet(), DELETE_PERMISSION);
            return 0;
        }
        final List<AppAuthDO> appAuthList = appAuthMapper.selectByIds(ids);
        // every auth is authorized in the namespace it is stored in before the lifecycle records are marked below
        namespacePermissionResolver.requirePermission(persistedNamespacesOf(ids, appAuthList), DELETE_PERMISSION);
        // Lifecycle linkage: lock all associated idempotency keys first in a stable order (selectKeysByAuthIds
        // is ordered by caller/namespace/request to avoid reverse locking); mark REVOKED in the same transaction
        List<AppAuthRequestDO> lifecycleRecords = appAuthRequestMapper.selectKeysByAuthIds(ids);
        for (AppAuthRequestDO record : lifecycleRecords) {
            appAuthRequestMapper.selectByKeyForUpdate(record.getCallerKey(), record.getNamespaceId(), record.getRequestId());
        }
        // Auth missing while associations exist still gets marked REVOKED (never skipped below); no fabricated records
        for (AppAuthRequestDO record : lifecycleRecords) {
            if (!"REVOKED".equals(record.getState())) {
                appAuthRequestMapper.markRevoked(record.getId(), "legacy-delete", "REVOKED");
            }
        }
        if (CollectionUtils.isEmpty(appAuthList)) {
            return 0;
        }
        int affectCount = appAuthMapper.deleteByIds(ids);
        if (affectCount <= 0) {
            return affectCount;
        }
        authParamMapper.deleteByAuthIds(ids);
        authPathMapper.deleteByAuthIds(ids);

        Map<String, List<AppAuthData>> namespaceDataList = appAuthList.stream().map(appAuthDO -> AppAuthData.builder()
                .namespaceId(StringUtils.defaultString(appAuthDO.getNamespaceId(), Constants.SYS_DEFAULT_NAMESPACE_ID))
                .appKey(appAuthDO.getAppKey())
                .appSecret(appAuthDO.getAppSecret())
                .open(appAuthDO.getOpen())
                .enabled(appAuthDO.getEnabled())
                .paramDataList(null)
                .pathDataList(null)
                .build()).collect(Collectors.groupingBy(AppAuthData::getNamespaceId));
        // publish a separate delete event for each namespace
        namespaceDataList.forEach((namespaceId, dataList) -> eventPublisher.publishEvent(
                new DataChangedEvent(ConfigGroupEnum.APP_AUTH, DataEventTypeEnum.DELETE, dataList, namespaceId)));

        return affectCount;
    }

    @Override
    public String enabled(final List<String> ids, final Boolean enabled) {
        List<String> distinctIds = ids.stream().distinct().collect(Collectors.toList());
        List<AppAuthDO> appAuthDOList = appAuthMapper.selectByIds(distinctIds);
        namespacePermissionResolver.requirePermission(persistedNamespacesOf(distinctIds, appAuthDOList), DISABLE_PERMISSION);
        if (CollectionUtils.isEmpty(appAuthDOList)) {
            return AdminConstants.ID_NOT_EXIST;
        }

        Map<String, List<AuthParamData>> paramMap = this.prepareAuthParamData(distinctIds);
        Map<String, List<AuthPathData>> pathMap = this.prepareAuthPathData(distinctIds);

        List<AppAuthData> authDataList = appAuthDOList.stream().map(appAuthDO -> {
            String id = appAuthDO.getId();
            appAuthDO.setEnabled(enabled);
            return this.buildByEntityWithParamAndPath(appAuthDO, paramMap.get(id), pathMap.get(id));
        }).collect(Collectors.toList());

        appAuthMapper.updateEnableBatch(distinctIds, enabled);

        // publish change event.
        if (CollectionUtils.isNotEmpty(authDataList)) {
            eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.APP_AUTH, DataEventTypeEnum.UPDATE,
                    authDataList));
        }
        return StringUtils.EMPTY;
    }

    @Override
    public String opened(final List<String> ids, final Boolean enabled) {
        List<String> distinctIds = ids.stream().distinct().collect(Collectors.toList());
        List<AppAuthDO> appAuthDOList = appAuthMapper.selectByIds(distinctIds);
        namespacePermissionResolver.requirePermission(persistedNamespacesOf(distinctIds, appAuthDOList), OPEN_PERMISSION);
        if (CollectionUtils.isEmpty(appAuthDOList)) {
            return AdminConstants.ID_NOT_EXIST;
        }

        Map<String, List<AuthParamData>> paramMap = this.prepareAuthParamData(distinctIds);
        Map<String, List<AuthPathData>> pathMap = this.prepareAuthPathData(distinctIds);

        List<AppAuthData> authDataList = appAuthDOList.stream().map(appAuthDO -> {
            String id = appAuthDO.getId();
            appAuthDO.setOpen(enabled);
            return this.buildByEntityWithParamAndPath(appAuthDO, paramMap.get(id), pathMap.get(id));
        }).collect(Collectors.toList());

        appAuthMapper.batchUpdateAppAuth(distinctIds, enabled);

        // publish change event.
        if (CollectionUtils.isNotEmpty(authDataList)) {
            eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.APP_AUTH, DataEventTypeEnum.UPDATE,
                    authDataList));
        }
        return StringUtils.EMPTY;
    }

    /**
     * find application authority by id.
     *
     * @param id primary key.
     * @return {@linkplain AppAuthVO}
     */
    @Override
    public AppAuthVO findById(final String id) {
        final AppAuthDO appAuthDO = appAuthMapper.selectById(id);
        namespacePermissionResolver.requirePermission(persistedNamespaceOf(appAuthDO, AppAuthDO::getNamespaceId), EDIT_RESOURCE_DETAILS_PERMISSION);
        AppAuthVO appAuthVO = AppAuthTransfer.INSTANCE.mapToVO(appAuthDO);
        List<AuthParamDO> authParamDOList = authParamMapper.findByAuthId(id);
        if (CollectionUtils.isNotEmpty(authParamDOList)) {
            appAuthVO.setAuthParamList(authParamDOList.stream().map(authParamDO -> {
                AuthParamVO vo = new AuthParamVO();
                vo.setAppName(authParamDO.getAppName());
                vo.setAppParam(authParamDO.getAppParam());
                return vo;
            }).collect(Collectors.toList()));
        }
        appAuthVO.setAuthPathList(findPaths(id));
        return appAuthVO;
    }

    @Override
    public List<AuthPathVO> detailPath(final String authId) {
        // the paths belong to the auth, so they are authorized in the namespace the auth is stored in
        namespacePermissionResolver.requirePermission(persistedNamespaceOf(appAuthMapper.selectById(authId), AppAuthDO::getNamespaceId), EDIT_RESOURCE_DETAILS_PERMISSION);
        return findPaths(authId);
    }

    private List<AuthPathVO> findPaths(final String authId) {
        List<AuthPathDO> authPathDOList = authPathMapper.findByAuthId(authId);
        if (CollectionUtils.isEmpty(authPathDOList)) {
            return new ArrayList<>();
        }

        return authPathDOList.stream().map(authPathDO -> {
            AuthPathVO vo = new AuthPathVO();
            vo.setId(authPathDO.getId());
            vo.setAppName(authPathDO.getAppName());
            vo.setPath(authPathDO.getPath());
            vo.setEnabled(authPathDO.getEnabled());
            return vo;
        }).collect(Collectors.toList());

    }

    /**
     * find page of application authority by query.
     *
     * @param appAuthQuery {@linkplain AppAuthQuery}
     * @return {@linkplain CommonPager}
     */
    @Override
    public CommonPager<AppAuthListVO> listByPage(final AppAuthQuery appAuthQuery) {
        // a query without a namespace is not limited to one, which leaves only the grant of a global role to permit it
        namespacePermissionResolver.requirePermission(appAuthQuery.getNamespaceId(), LIST_PERMISSION);
        // paged here and not by @Pageable, whose page would be taken by the permission lookup above
        return PageResultUtils.paged(appAuthQuery.getPageParameter(),
                () -> appAuthMapper.selectByQuery(appAuthQuery)
                        .stream()
                        .map(AppAuthTransfer.INSTANCE::mapToListVO)
                        .collect(Collectors.toList()));
    }

    @Override
    public List<AppAuthData> listAll() {
        return buildSyncData(appAuthMapper.selectAll());
    }

    @Override
    public List<AppAuthData> listAllByNamespaceId(final String namespaceId) {
        return buildSyncData(appAuthMapper.selectAllByNamespaceId(namespaceId));
    }

    private List<AppAuthData> buildSyncData(final List<AppAuthDO> appAuthDOList) {
        if (CollectionUtils.isEmpty(appAuthDOList)) {
            return new ArrayList<>();
        }

        List<String> idList = appAuthDOList.stream().map(BaseDO::getId).collect(Collectors.toList());
        Map<String, List<AuthParamData>> paramMap = this.prepareAuthParamData(idList);
        Map<String, List<AuthPathData>> pathMap = this.prepareAuthPathData(idList);

        return appAuthDOList.stream().map(appAuthDO -> {
            String id = appAuthDO.getId();
            return buildByEntityWithParamAndPath(appAuthDO, paramMap.get(id), pathMap.get(id));
        }).collect(Collectors.toList());
    }

    @Override
    public List<AppAuthVO> listAllData() {
        List<AppAuthDO> appAuthDOList = appAuthMapper.selectAll();
        if (CollectionUtils.isEmpty(appAuthDOList)) {
            return new ArrayList<>();
        }

        List<String> idList = appAuthDOList.stream().map(BaseDO::getId).collect(Collectors.toList());
        Map<String, List<AuthParamVO>> paramMap = this.prepareAuthParamVO(idList);
        Map<String, List<AuthPathVO>> pathMap = this.prepareAuthPathVO(idList);

        return appAuthDOList.stream().map(data -> {
                AppAuthVO vo = AppAuthTransfer.INSTANCE.mapToVO(data);
                vo.setAuthParamList(paramMap.get(vo.getId()));
                vo.setAuthPathList(pathMap.get(vo.getId()));
                return vo;
            }
        ).collect(Collectors.toList());
    }
    
    @Override
    public List<AppAuthVO> listAllDataByNamespace(final String namespace) {
        
        List<AppAuthDO> appAuthDOList = appAuthMapper.selectAllByNamespaceId(namespace);
        if (CollectionUtils.isEmpty(appAuthDOList)) {
            return new ArrayList<>();
        }
        
        List<String> idList = appAuthDOList.stream().map(BaseDO::getId).collect(Collectors.toList());
        Map<String, List<AuthParamVO>> paramMap = this.prepareAuthParamVO(idList);
        Map<String, List<AuthPathVO>> pathMap = this.prepareAuthPathVO(idList);
        
        return appAuthDOList.stream().map(data -> {
                AppAuthVO vo = AppAuthTransfer.INSTANCE.mapToVO(data);
                vo.setAuthParamList(paramMap.get(vo.getId()));
                vo.setAuthPathList(pathMap.get(vo.getId()));
                return vo;
            }
        ).collect(Collectors.toList());
    }
    
    @Override
    public ShenyuAdminResult updateAppSecretByAppKey(final String appKey, final String appSecret) {
        // the auth is read before the secret is written, to authorize the namespace it is stored in
        namespacePermissionResolver.requirePermission(persistedNamespaceOf(appAuthMapper.findByAppKey(appKey), AppAuthDO::getNamespaceId), EDIT_PERMISSION);
        int count = appAuthMapper.updateAppSecretByAppKey(appKey, appSecret);
        if (count > 0) {
            AppAuthDO appAuthDO = appAuthMapper.findByAppKey(appKey);
            if (Objects.nonNull(appAuthDO)) {
                AppAuthData appAuthData = buildByEntity(appAuthDO);
                eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.APP_AUTH,
                        DataEventTypeEnum.UPDATE,
                        Lists.newArrayList(appAuthData)));
            }
        }
        return ShenyuAdminResult.success(count);
    }

    @Override
    public AppAuthDO findByAppKey(final String appKey) {
        return appAuthMapper.findByAppKey(appKey);
    }

    /**
     * The namespaces the auths are stored in, or none when one of the ids does not exist,
     * which leaves only the grant of a global role to permit the whole request.
     */
    private Set<String> persistedNamespacesOf(final Collection<String> ids, final List<AppAuthDO> stored) {
        if (stored.size() != new HashSet<>(ids).size()) {
            return Collections.emptySet();
        }
        return stored.stream().map(AppAuthDO::getNamespaceId).collect(Collectors.toSet());
    }

    private AppAuthData buildByEntity(final AppAuthDO appAuthDO) {
        AppAuthData data = AppAuthData.builder()
                .appKey(appAuthDO.getAppKey())
                .appSecret(appAuthDO.getAppSecret())
                .open(appAuthDO.getOpen())
                .enabled(appAuthDO.getEnabled())
                .namespaceId(appAuthDO.getNamespaceId())
                .build();
        List<AuthParamDO> authParamDOList = authParamMapper.findByAuthId(appAuthDO.getId());
        if (CollectionUtils.isNotEmpty(authParamDOList)) {
            data.setParamDataList(
                    authParamDOList.stream()
                            .map(paramDO -> new AuthParamData(paramDO.getAppName(), paramDO.getAppParam()))
                            .collect(Collectors.toList())
            );
        }
        List<AuthPathDO> authPathDOList = authPathMapper.findByAuthId(appAuthDO.getId());
        if (CollectionUtils.isNotEmpty(authPathDOList)) {
            data.setPathDataList(
                    authPathDOList.stream()
                            .map(pathDO -> new AuthPathData(pathDO.getAppName(), pathDO.getPath(), pathDO.getEnabled()))
                            .collect(Collectors.toList()));
        }
        return data;
    }

    private AppAuthData buildByEntityWithParamAndPath(final AppAuthDO appAuthDO, final List<AuthParamData> authParamDataList, final List<AuthPathData> authPathDataList) {
        AppAuthData data = AppAuthData.builder()
                .appKey(appAuthDO.getAppKey())
                .appSecret(appAuthDO.getAppSecret())
                .open(appAuthDO.getOpen())
                .enabled(appAuthDO.getEnabled())
                .namespaceId(appAuthDO.getNamespaceId())
                .build();
        if (CollectionUtils.isNotEmpty(authParamDataList)) {
            data.setParamDataList(authParamDataList);
        }
        if (CollectionUtils.isNotEmpty(authPathDataList)) {
            data.setPathDataList(authPathDataList);
        }
        return data;
    }

    /**
     * prepare the Map with authIds.
     *
     * @param authIds auth id
     * @return a map consist of param info
     */
    private Map<String, List<AuthParamData>> prepareAuthParamData(final List<String> authIds) {

        List<AuthParamDO> authPathDOList = authParamMapper.findByAuthIdList(authIds);

        return Optional.ofNullable(authPathDOList).orElseGet(ArrayList::new)
                .stream().collect(Collectors.toMap(AuthParamDO::getAuthId, data -> {
                    List<AuthParamData> dataList = new ArrayList<>();
                    dataList.add(new AuthParamData(data.getAppName(), data.getAppParam()));
                    return dataList;
                }, (List<AuthParamData> dataList1, List<AuthParamData> dataList2) -> {
                    dataList1.addAll(dataList2);
                    return dataList1;
                }));
    }

    /**
     * prepare the Map with authIds.
     *
     * @param authIds auth id
     * @return a map consist of path info
     */
    private Map<String, List<AuthPathData>> prepareAuthPathData(final List<String> authIds) {

        List<AuthPathDO> authPathDOList = authPathMapper.findByAuthIdList(authIds);
        return Optional.ofNullable(authPathDOList).orElseGet(ArrayList::new)
                .stream().collect(Collectors.toMap(AuthPathDO::getAuthId,
                        data -> {
                            List<AuthPathData> dataList = new ArrayList<>();
                            dataList.add(new AuthPathData(data.getAppName(), data.getPath(), data.getEnabled()));
                            return dataList;
                        }, (List<AuthPathData> dataList1, List<AuthPathData> dataList2) -> {
                            dataList1.addAll(dataList2);
                            return dataList1;
                        }));
    }

    /**
     * prepare the Map with authIds.
     *
     * @param authIds auth id
     * @return a map consist of param vo info
     */
    private Map<String, List<AuthParamVO>> prepareAuthParamVO(final List<String> authIds) {

        List<AuthParamDO> authPathDOList = authParamMapper.findByAuthIdList(authIds);

        return Optional.ofNullable(authPathDOList).orElseGet(ArrayList::new)
                .stream().collect(Collectors.toMap(AuthParamDO::getAuthId,
                        data -> {
                            List<AuthParamVO> dataList = new ArrayList<>();
                            AuthParamVO authParamVO = AppAuthTransfer.INSTANCE.mapToVO(data);
                            dataList.add(authParamVO);
                            return dataList;
                        }, (List<AuthParamVO> dataList1, List<AuthParamVO> dataList2) -> {
                            dataList1.addAll(dataList2);
                            return dataList1;
                        }));
    }

    /**
     * prepare the Map with authIds.
     *
     * @param authIds auth id
     * @return a map consist of path vo info
     */
    private Map<String, List<AuthPathVO>> prepareAuthPathVO(final List<String> authIds) {

        List<AuthPathDO> authPathDOList = authPathMapper.findByAuthIdList(authIds);
        return Optional.ofNullable(authPathDOList).orElseGet(ArrayList::new)
                .stream().collect(Collectors.toMap(AuthPathDO::getAuthId,
                        data -> {
                            List<AuthPathVO> dataList = new ArrayList<>();
                            AuthPathVO authPathVO = AppAuthTransfer.INSTANCE.mapToVO(data);
                            dataList.add(authPathVO);
                            return dataList;
                        }, (List<AuthPathVO> dataList1, List<AuthPathVO> dataList2) -> {
                            dataList1.addAll(dataList2);
                            return dataList1;
                        }));
    }

    /**
     * check whether the path list is empty when open.
     *
     * @param authApplyDTO auth apply dto
     * @return true if the path list is empty when open
     */
    private boolean hasMissingPathsWhenOpen(final AuthApplyDTO authApplyDTO) {
        return Boolean.TRUE.equals(authApplyDTO.getOpen()) && CollectionUtils.isEmpty(authApplyDTO.getPathList());
    }

    /**
     * Whether a requested appParam keeps the stored one: the same text, or, since appParam holds JSON,
     * the same JSON value written with other whitespace or key order. Text that is not strictly valid JSON
     * on both sides is compared as written, so two different non-JSON values never count as the same.
     *
     * @param stored the stored appParam
     * @param requested the requested appParam
     * @return true if the requested appParam does not replace the stored one
     */
    private static boolean sameAppParam(final String stored, final String requested) {
        if (Objects.equals(stored, requested)) {
            return true;
        }
        if (Objects.isNull(stored) || Objects.isNull(requested)) {
            return false;
        }
        try {
            JsonNode storedNode = STRICT_JSON_READER.readTree(stored);
            JsonNode requestedNode = STRICT_JSON_READER.readTree(requested);
            // blank input reads as a missing node instead of failing, and would equal any other blank input
            return !storedNode.isMissingNode() && storedNode.equals(requestedNode);
        } catch (JsonProcessingException e) {
            return false;
        }
    }

    /**
     * Whether the requested paths are the stored paths of the application, ignoring order and repeats.
     *
     * @param stored the stored paths of the application
     * @param requested the requested paths
     * @return true if the requested paths do not replace the stored ones
     */
    private static boolean samePaths(final List<AuthPathDO> stored, final List<String> requested) {
        Set<String> storedPaths = stored.stream().map(AuthPathDO::getPath).collect(Collectors.toSet());
        return storedPaths.equals(Sets.newHashSet(requested));
    }

}

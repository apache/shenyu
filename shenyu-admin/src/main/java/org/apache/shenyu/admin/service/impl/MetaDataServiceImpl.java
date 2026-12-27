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

import com.google.common.collect.Sets;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.lang3.tuple.Pair;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.mapper.MetaDataMapper;
import org.apache.shenyu.admin.model.dto.MetaDataDTO;
import org.apache.shenyu.admin.model.entity.MetaDataDO;
import org.apache.shenyu.admin.model.page.CommonPager;
import org.apache.shenyu.admin.model.page.PageResultUtils;
import org.apache.shenyu.admin.model.query.MetaDataQuery;
import org.apache.shenyu.admin.model.result.ConfigImportResult;
import org.apache.shenyu.admin.model.vo.MetaDataVO;
import org.apache.shenyu.admin.service.MetaDataService;
import org.apache.shenyu.admin.service.permission.NamespacePermissionResolver;
import org.apache.shenyu.admin.service.publish.MetaDataEventPublisher;
import org.apache.shenyu.admin.transfer.MetaDataTransfer;
import org.apache.shenyu.admin.utils.Assert;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shenyu.common.constant.AdminConstants;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.utils.ListUtil;
import org.apache.shenyu.common.utils.UUIDUtils;
import org.apache.shenyu.register.common.dto.MetaDataRegisterDTO;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;

import java.sql.Timestamp;
import java.util.Collections;
import java.util.LinkedList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.stream.Collectors;

import static org.apache.shenyu.admin.service.permission.NamespacePermissionResolver.persistedNamespaceOf;

/**
 * Implementation of the {@link org.apache.shenyu.admin.service.MetaDataService}.
 */
@Service
public class MetaDataServiceImpl implements MetaDataService {

    private static final Logger LOG = LoggerFactory.getLogger(MetaDataServiceImpl.class);

    private static final String CREATE_PERMISSION = "system:meta:add";

    private static final String UPDATE_PERMISSION = "system:meta:edit";

    private static final String DELETE_PERMISSION = "system:meta:delete";

    private static final String DISABLE_PERMISSION = "system:meta:disable";

    private static final String LIST_PERMISSION = "system:meta:list";

    private final MetaDataMapper metaDataMapper;

    private final ApplicationEventPublisher eventPublisher;

    private final MetaDataEventPublisher publisher;

    private final NamespacePermissionResolver namespacePermissionResolver;

    public MetaDataServiceImpl(final MetaDataMapper metaDataMapper,
                               final ApplicationEventPublisher eventPublisher,
                               final MetaDataEventPublisher publisher,
                               final NamespacePermissionResolver namespacePermissionResolver) {
        this.metaDataMapper = metaDataMapper;
        this.eventPublisher = eventPublisher;
        this.publisher = publisher;
        this.namespacePermissionResolver = namespacePermissionResolver;
    }

    @Override
    public void saveOrUpdateMetaData(final MetaDataDO exist, final MetaDataRegisterDTO metaDataDTO) {
        DataEventTypeEnum eventType;
        MetaDataDO metaDataDO = MetaDataTransfer.INSTANCE.mapRegisterDTOToEntity(metaDataDTO);
        if (Objects.isNull(exist)) {
            Timestamp currentTime = new Timestamp(System.currentTimeMillis());
            metaDataDO.setId(UUIDUtils.getInstance().generateShortUuid());
            metaDataDO.setDateCreated(currentTime);
            metaDataDO.setDateUpdated(currentTime);
            metaDataMapper.insert(metaDataDO);
            eventType = DataEventTypeEnum.CREATE;
        } else {
            metaDataDO.setId(exist.getId());
            // the update sql keeps the stored enabled status, so the event must carry it too
            metaDataDO.setEnabled(exist.getEnabled());
            metaDataMapper.update(metaDataDO);
            eventType = DataEventTypeEnum.UPDATE;
        }
        // publish MetaData's  event
        eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.META_DATA, eventType,
                Collections.singletonList(MetaDataTransfer.INSTANCE.mapToData(metaDataDO))));
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public String createOrUpdate(final MetaDataDTO metaDataDTO) {
        if (StringUtils.isBlank(metaDataDTO.getId())) {
            // nothing is stored yet, so the namespace is the one the metadata is created in
            namespacePermissionResolver.requirePermission(metaDataDTO.getNamespaceId(), CREATE_PERMISSION);
            create(metaDataDTO);
            return ShenyuResultMessage.CREATE_SUCCESS;
        }
        final MetaDataDO before = metaDataMapper.selectById(metaDataDTO.getId());
        // authorized against the namespace the metadata is stored in, whichever namespace the request names
        namespacePermissionResolver.requirePermission(persistedNamespaceOf(before, MetaDataDO::getNamespaceId), UPDATE_PERMISSION);
        // the update is checked and applied in the namespace of the request, so it must be the one the metadata is stored in
        Assert.isTrue(Objects.isNull(before) || Objects.equals(before.getNamespaceId(), metaDataDTO.getNamespaceId()),
                "Metadata does not belong to namespace: " + metaDataDTO.getNamespaceId());
        return update(metaDataDTO, before);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public int deleteByIdsAndNamespaceId(final List<String> ids, final String namespaceId) {
        // only the metadata of the request namespace is deleted, so that namespace is the one to authorize
        namespacePermissionResolver.requirePermission(namespaceId, DELETE_PERMISSION);
        return delete(ids, namespaceId);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public int deleteForApiDoc(final List<String> ids, final String namespaceId) {
        return delete(ids, namespaceId);
    }

    private int delete(final List<String> ids, final String namespaceId) {
        List<MetaDataDO> deletedMetaData = metaDataMapper.selectByIdListAndNamespaceId(ids, namespaceId);
        if (CollectionUtils.isEmpty(deletedMetaData)) {
            return 0;
        }
        int count = metaDataMapper.deleteByIdListAndNamespaceId(ids, namespaceId);
        if (count > 0) {
            publisher.onDeleted(deletedMetaData);
        }
        return count;
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public String enabledByIdsAndNamespaceId(final List<String> ids, final Boolean enabled, final String namespaceId) {
        // only the metadata of the request namespace is changed, so that namespace is the one to authorize
        namespacePermissionResolver.requirePermission(namespaceId, DISABLE_PERMISSION);
        List<MetaDataDO> metaDataDoList = metaDataMapper.selectByIdListAndNamespaceId(ids, namespaceId);
        if (CollectionUtils.isEmpty(metaDataDoList)) {
            return AdminConstants.ID_NOT_EXIST;
        }
        for (MetaDataDO metaDataDO : metaDataDoList) {
            metaDataDO.setEnabled(enabled);
        }
        if (metaDataMapper.updateEnableBatch(ListUtil.map(metaDataDoList, MetaDataDO::getId), enabled) > 0) {
            publisher.onEnabled(metaDataDoList);
        }
        return StringUtils.EMPTY;
    }

    @Override
    public void syncData() {
        // Publishes only the namespaces that have metadata. A reconnecting gateway is synced through
        // syncDataByNamespaceId, which also publishes an empty namespace.
        List<MetaDataDO> all = metaDataMapper.findAll();
        if (CollectionUtils.isNotEmpty(all)) {
            Map<String, List<MetaDataDO>> namespaceMetaDataList = all.stream().collect(Collectors.groupingBy(MetaDataDO::getNamespaceId));
            namespaceMetaDataList.values().forEach(m -> {
                eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.META_DATA, DataEventTypeEnum.REFRESH, MetaDataTransfer.INSTANCE.mapToDataAll(m)));
            });
        }
    }

    @Override
    public void syncDataByNamespaceId(final String namespaceId) {
        List<MetaDataDO> all = metaDataMapper.findAllByNamespaceId(namespaceId);
        // An empty namespace is published too, so a gateway that reconnects drops the metadata deleted while it was away.
        List<MetaData> metaDataList = CollectionUtils.isEmpty(all) ? Collections.emptyList() : MetaDataTransfer.INSTANCE.mapToDataAll(all);
        eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.META_DATA, DataEventTypeEnum.REFRESH, metaDataList, namespaceId));
    }

    @Override
    public MetaDataVO findById(final String id) {
        final MetaDataDO metaDataDO = metaDataMapper.selectById(id);
        namespacePermissionResolver.requirePermission(persistedNamespaceOf(metaDataDO, MetaDataDO::getNamespaceId), UPDATE_PERMISSION);
        return Optional.ofNullable(MetaDataTransfer.INSTANCE.mapToVO(metaDataDO)).orElseGet(MetaDataVO::new);
    }

    @Override
    public CommonPager<MetaDataVO> listByPage(final MetaDataQuery metaDataQuery) {
        // a query without a namespace is not limited to one, which leaves only the grant of a global role to permit it
        namespacePermissionResolver.requirePermission(metaDataQuery.getNamespaceId(), LIST_PERMISSION);
        // paged here and not by @Pageable, whose page would be taken by the permission lookup above
        return PageResultUtils.paged(metaDataQuery.getPageParameter(), () -> metaDataMapper.selectByQuery(metaDataQuery)
                .stream()
                .map(MetaDataTransfer.INSTANCE::mapToVO)
                .collect(Collectors.toList()));
    }

    @Override
    public List<MetaDataVO> findAll() {
        return MetaDataTransfer.INSTANCE.mapToVOList(metaDataMapper.selectAll());
    }

    @Override
    public Map<String, List<MetaDataVO>> findAllGroup() {
        return ListUtil.groupBy(findAll(), MetaDataVO::getAppName);
    }

    @Override
    public List<MetaData> listAll() {
        return ListUtil.map(metaDataMapper.selectAll(), MetaDataTransfer.INSTANCE::mapToData);
    }

    @Override
    public List<MetaData> listAllByNamespaceId(final String namespaceId) {
        return ListUtil.map(metaDataMapper.findAllByNamespaceId(namespaceId), MetaDataTransfer.INSTANCE::mapToData);
    }

    @Override
    public List<MetaDataVO> listAllData() {
        return ListUtil.map(metaDataMapper.selectAll(), MetaDataTransfer.INSTANCE::mapToVO);
    }
    
    @Override
    public List<MetaDataVO> listAllDataByNamespaceId(final String namespaceId) {
        return ListUtil.map(metaDataMapper.findAllByNamespaceId(namespaceId), MetaDataTransfer.INSTANCE::mapToVO);
    }
    
    @Override
    public MetaDataDO findByPathAndNamespaceId(final String path, final String namespaceId) {
        return metaDataMapper.findByPathAndNamespaceId(path, namespaceId);
    }

    @Override
    public MetaDataDO findByServiceNameAndMethodNameAndNamespaceId(final String serviceName, final String methodName, final String namespaceId) {
        final List<MetaDataDO> metadataList = metaDataMapper.findByServiceNameAndMethodAndNamespaceId(serviceName, methodName, namespaceId);
        return CollectionUtils.isEmpty(metadataList) ? null : metadataList.get(0);
    }

    @Override
    public int insert(final MetaDataDO metaDataDO) {
        return metaDataMapper.insert(metaDataDO);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public ConfigImportResult importData(final List<MetaDataDTO> metaDataList) {
        if (CollectionUtils.isEmpty(metaDataList)) {
            return ConfigImportResult.success();
        }
        Set<Pair<String, String>> existMetadataPathSet = Optional
                .of(listAll()
                        .stream()
                        .filter(Objects::nonNull)
                        .map(metaData -> Pair.of(metaData.getNamespaceId(), metaData.getPath()))
                        .collect(Collectors.toSet()))
                .orElseGet(Sets::newHashSet);
        StringBuilder errorMsgBuilder = new StringBuilder();
        int successCount = 0;
        for (MetaDataDTO metaDataDTO : metaDataList) {
            String metaDataPath = metaDataDTO.getPath();
            Pair<String, String> namespacePathKey = Pair.of(metaDataDTO.getNamespaceId(), metaDataPath);
            if (existMetadataPathSet.contains(namespacePathKey)) {
                LOG.info("import metadata path: {} already exists", metaDataPath);
                errorMsgBuilder
                        .append(metaDataPath)
                        .append(",");
                continue;
            }
            if (create(metaDataDTO) > 0) {
                existMetadataPathSet.add(namespacePathKey);
                successCount++;
            }
        }
        this.syncData();
        if (StringUtils.isNotEmpty(errorMsgBuilder)) {
            errorMsgBuilder.setLength(errorMsgBuilder.length() - 1);
            return ConfigImportResult.fail(successCount, "import fail meta: " + errorMsgBuilder);
        }
        return ConfigImportResult.success(successCount);
    }
    
    @Override
    @Transactional(rollbackFor = Exception.class)
    public ConfigImportResult importData(final String namespace, final List<MetaDataDTO> metaDataList) {
        if (CollectionUtils.isEmpty(metaDataList)) {
            return ConfigImportResult.success();
        }
        Set<String> existMetadataPathSet = Optional
                .of(metaDataMapper.findAllByNamespaceId(namespace)
                        .stream()
                        .filter(Objects::nonNull)
                        .map(MetaDataDO::getPath)
                        .collect(Collectors.toSet()))
                .orElseGet(Sets::newHashSet);
        StringBuilder errorMsgBuilder = new StringBuilder();
        int successCount = 0;
        for (MetaDataDTO metaDataDTO : metaDataList) {
            String metaDataPath = metaDataDTO.getPath();
            if (existMetadataPathSet.contains(metaDataPath)) {
                LOG.info("import metadata path: {} already exists", metaDataPath);
                errorMsgBuilder
                        .append(metaDataPath)
                        .append(",");
                continue;
            }
            metaDataDTO.setNamespaceId(namespace);
            if (create(metaDataDTO) > 0) {
                existMetadataPathSet.add(metaDataPath);
                successCount++;
            }
        }
        if (StringUtils.isNotEmpty(errorMsgBuilder)) {
            errorMsgBuilder.setLength(errorMsgBuilder.length() - 1);
            return ConfigImportResult.fail(successCount, "import fail meta: " + errorMsgBuilder);
        }
        return ConfigImportResult.success(successCount);
    }
    
    private int create(final MetaDataDTO metaDataDTO) {
        Assert.isNull(metaDataMapper.pathExisted(metaDataDTO.getPath(), metaDataDTO.getNamespaceId()), AdminConstants.DATA_PATH_IS_EXIST);
        MetaDataDO metaDataDO = MetaDataTransfer.INSTANCE.mapToEntity(metaDataDTO);
        metaDataDO.setId(UUIDUtils.getInstance().generateShortUuid());
        metaDataDO.setPathDesc(Objects.isNull(metaDataDO.getPathDesc()) ? "" : metaDataDO.getPathDesc());
        Timestamp currentTime = new Timestamp(System.currentTimeMillis());
        metaDataDO.setDateCreated(currentTime);
        metaDataDO.setDateUpdated(currentTime);
        final int inserted = metaDataMapper.insert(metaDataDO);
        if (inserted > 0) {
            publisher.onCreated(metaDataDO);
        }

        // publish MetaData's create event
        eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.META_DATA, DataEventTypeEnum.CREATE,
                Collections.singletonList(MetaDataTransfer.INSTANCE.mapToData(metaDataDO))));
        return inserted;
    }

    private String update(final MetaDataDTO metaDataDTO, final MetaDataDO before) {
        Assert.isNull(metaDataMapper.pathExistedExclude(metaDataDTO.getPath(), metaDataDTO.getNamespaceId(),
                Collections.singletonList(metaDataDTO.getId())), AdminConstants.DATA_PATH_IS_EXIST);
        MetaDataDO metaDataDO = MetaDataTransfer.INSTANCE.mapToEntity(metaDataDTO);
        Optional.ofNullable(before).ifPresent(e -> metaDataDTO.setEnabled(e.getEnabled()));
        metaDataDO.setPathDesc(Optional.ofNullable(metaDataDO.getPathDesc()).orElse(""));
        final List<MetaData> changedMetaData = new LinkedList<>();
        if (metaDataMapper.update(metaDataDO) > 0) {
            publisher.onUpdated(metaDataDO, before);
            // the path-based config centers store each record under its path; when the
            // path changed the old node must be deleted or it keeps serving stale data
            if (Objects.nonNull(before) && !Objects.equals(before.getPath(), metaDataDO.getPath())) {
                final MetaData removed = MetaDataTransfer.INSTANCE.mapToData(metaDataDTO);
                removed.setId(before.getId());
                removed.setPath(before.getPath());
                eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.META_DATA,
                        DataEventTypeEnum.DELETE, Collections.singletonList(removed)));
            }
            changedMetaData.add(MetaDataTransfer.INSTANCE.mapToData(metaDataDTO));
            // update other rpc_ext for the same service
            final List<MetaDataDO> befores = Optional.ofNullable(metaDataMapper.findByServiceNameAndMethodAndNamespaceId(
                    metaDataDO.getServiceName(), null, metaDataDO.getNamespaceId())).orElseGet(LinkedList::new);
            for (MetaDataDO b : befores) {
                if (Objects.equals(b.getId(), metaDataDO.getId()) || Objects.equals(b.getRpcExt(), metaDataDTO.getRpcExt())) {
                    continue;
                }
                MetaDataDO update = MetaDataTransfer.INSTANCE.copy(b);
                update.setRpcExt(metaDataDTO.getRpcExt());
                if (metaDataMapper.update(update) > 0) {
                    publisher.onUpdated(update, b);
                    changedMetaData.add(MetaDataTransfer.INSTANCE.mapToData(update));
                }
            }
        }

        // publish MetaData's update event, including sibling methods whose rpc_ext changed
        if (!changedMetaData.isEmpty()) {
            eventPublisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.META_DATA, DataEventTypeEnum.UPDATE, changedMetaData));
        }
        return ShenyuResultMessage.UPDATE_SUCCESS;
    }

}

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

package org.apache.shenyu.admin.service.publish;

import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.mapper.NamespacePluginRelMapper;
import org.apache.shenyu.admin.model.entity.PluginDO;
import org.apache.shenyu.admin.model.enums.EventTypeEnum;
import org.apache.shenyu.admin.model.event.AdminDataModelChangedEvent;
import org.apache.shenyu.admin.model.event.plugin.BatchNamespacePluginChangedEvent;
import org.apache.shenyu.admin.model.event.plugin.BatchNamespacePluginDeletedEvent;
import org.apache.shenyu.admin.model.event.plugin.NamespacePluginChangedEvent;
import org.apache.shenyu.admin.model.event.plugin.NamespacePluginCreatedEvent;
import org.apache.shenyu.admin.model.vo.NamespacePluginVO;
import org.apache.shenyu.admin.transfer.PluginTransfer;
import org.apache.shenyu.admin.utils.PluginAnchorOrderUtils;
import org.apache.shenyu.admin.utils.SessionUtil;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.stereotype.Component;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.stream.Collectors;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;

/**
 * NamespacePluginEventPublisher.
 */
@Component
public class NamespacePluginEventPublisher implements AdminDataModelChangedEventPublisher<NamespacePluginVO> {

    private final ApplicationEventPublisher publisher;

    private final NamespacePluginRelMapper namespacePluginRelMapper;

    public NamespacePluginEventPublisher(final ApplicationEventPublisher publisher) {
        this(publisher, null);
    }

    @Autowired
    public NamespacePluginEventPublisher(final ApplicationEventPublisher publisher, final NamespacePluginRelMapper namespacePluginRelMapper) {
        this.publisher = publisher;
        this.namespacePluginRelMapper = namespacePluginRelMapper;
    }


    /**
     * on plugin created.
     *
     * @param namespacePluginVO namespacePluginVO
     */
    @Override
    public void onCreated(final NamespacePluginVO namespacePluginVO) {
        publisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.PLUGIN, DataEventTypeEnum.CREATE,
                resolvedData(namespacePluginVO.getNamespaceId(), List.of(namespacePluginVO)), namespacePluginVO.getNamespaceId()));
        publish(new NamespacePluginCreatedEvent(namespacePluginVO, SessionUtil.visitorName()));
    }

    @Override
    public void onUpdated(final NamespacePluginVO namespacePluginVO, final NamespacePluginVO before) {
        publisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.PLUGIN, DataEventTypeEnum.UPDATE,
                resolvedData(namespacePluginVO.getNamespaceId(), List.of(namespacePluginVO)), namespacePluginVO.getNamespaceId()));
        publish(new NamespacePluginChangedEvent(namespacePluginVO, before, EventTypeEnum.PLUGIN_UPDATE, SessionUtil.visitorName()));
    }

    @Override
    public void onDeleted(final NamespacePluginVO namespacePluginVO) {
        publish(new NamespacePluginChangedEvent(namespacePluginVO, null, EventTypeEnum.PLUGIN_DELETE, SessionUtil.visitorName()));
        publisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.PLUGIN, DataEventTypeEnum.DELETE,
                Collections.singletonList(PluginTransfer.INSTANCE.mapToData(namespacePluginVO)), namespacePluginVO.getNamespaceId()));
        publishResolvedUpdate(namespacePluginVO.getNamespaceId());
    }

    @Override
    public void onDeleted(final Collection<NamespacePluginVO> namespacePlugin) {
        String namespaceId = namespacePlugin.stream()
                .map(NamespacePluginVO::getNamespaceId)
                .filter(Objects::nonNull)
                .findFirst()
                .orElse(SYS_DEFAULT_NAMESPACE_ID);
        List<PluginDO> pluginDOList = namespacePlugin.stream()
                .map(PluginDO::buildPluginDO)
                .collect(Collectors.toList());
        publish(new BatchNamespacePluginDeletedEvent(pluginDOList, SessionUtil.visitorName(), namespaceId));
        publisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.PLUGIN, DataEventTypeEnum.DELETE,
                namespacePlugin.stream().map(PluginTransfer.INSTANCE::mapToData).collect(Collectors.toList()), namespaceId));
        publishResolvedUpdate(namespaceId);
    }

    /**
     * on plugin namespace batch enabled.
     *
     * @param namespacePlugin namespacePlugin
     */
    public void onEnabled(final Collection<NamespacePluginVO> namespacePlugin) {
        publish(new BatchNamespacePluginChangedEvent(namespacePlugin, null, EventTypeEnum.PLUGIN_UPDATE, SessionUtil.visitorName()));
        Map<String, List<NamespacePluginVO>> byNamespace = new LinkedHashMap<>();
        for (NamespacePluginVO row : namespacePlugin) {
            byNamespace.computeIfAbsent(row.getNamespaceId(), key -> new ArrayList<>()).add(row);
        }
        byNamespace.forEach((namespaceId, rows) -> publisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.PLUGIN,
                DataEventTypeEnum.UPDATE, resolvedData(namespaceId, rows), namespaceId)));
    }

    @Override
    public void publish(final AdminDataModelChangedEvent event) {
        publisher.publishEvent(event);
    }

    private void publishResolvedUpdate(final String namespaceId) {
        if (Objects.isNull(namespacePluginRelMapper)) {
            return;
        }
        publisher.publishEvent(new DataChangedEvent(ConfigGroupEnum.PLUGIN, DataEventTypeEnum.UPDATE,
                resolvedData(namespaceId, Collections.emptyList()), namespaceId));
    }

    private List<PluginData> resolvedData(final String namespaceId, final List<NamespacePluginVO> fallback) {
        if (Objects.isNull(namespacePluginRelMapper)) {
            return fallback.stream().map(PluginTransfer.INSTANCE::mapToData).collect(Collectors.toList());
        }
        List<NamespacePluginVO> rows = namespacePluginRelMapper.selectAllByNamespaceId(namespaceId);
        Map<String, Integer> effectiveSorts = PluginAnchorOrderUtils.resolveEffectiveSorts(rows.stream()
                .map(row -> PluginAnchorOrderUtils.row(row.getName(), row.getSort(), row.getSortAfter(), row.getSortBefore()))
                .toList());
        return rows.stream().map(row -> PluginTransfer.INSTANCE.mapToData(row, effectiveSorts)).collect(Collectors.toList());
    }
}

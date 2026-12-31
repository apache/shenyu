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

package org.apache.shenyu.plugin.sync.data.websocket.handler;

import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;

import java.util.Collections;
import java.util.List;
import java.util.Objects;

/**
 * The type Plugin data handler.
 */
public class PluginDataHandler extends AbstractDataHandler<PluginData> {

    private final PluginDataSubscriber pluginDataSubscriber;

    public PluginDataHandler(final PluginDataSubscriber pluginDataSubscriber) {
        this.pluginDataSubscriber = pluginDataSubscriber;
    }

    @Override
    public List<PluginData> convert(final String json) {
        return GsonUtils.getInstance().fromList(json, PluginData.class);
    }

    void handleScoped(final String json, final String eventType, final String namespace) {
        List<PluginData> rows = convert(json);
        if (Objects.isNull(rows)) {
            throw new IllegalArgumentException("Missing WebSocket plugin rows");
        }
        PluginDataSubscriber.verifyPluginNamespaces(namespace, rows);
        for (PluginData row : rows) {
            if (Objects.nonNull(row.getPromptRegistry()) && !namespace.equals(row.getNamespaceId())) {
                throw new IllegalArgumentException("Prompt registry row does not match the connection");
            }
        }
        if (DataEventTypeEnum.REFRESH.name().equals(eventType) || DataEventTypeEnum.MYSELF.name().equals(eventType)) {
            rows.forEach(row -> {
                if (Objects.isNull(row.getNamespaceId())) {
                    row.setNamespaceId(namespace);
                }
            });
            doSnapshot(rows, namespace);
            return;
        }
        handleRows(rows, eventType);
    }

    @Override
    protected void doRefresh(final List<PluginData> dataList) {
        pluginDataSubscriber.refreshPluginDataAll();
        pluginDataSubscriber.onPluginRefresh(dataList);
    }

    void handleNamespace(final String json, final String eventType, final String namespaceId) {
        List<PluginData> plugins = convert(json);
        PluginDataSubscriber.verifyPluginNamespaces(namespaceId, plugins);
        if (DataEventTypeEnum.MYSELF.name().equals(eventType) || DataEventTypeEnum.REFRESH.name().equals(eventType)) {
            pluginDataSubscriber.preparePluginRefresh(namespaceId, plugins);
            pluginDataSubscriber.onPluginRefresh(Objects.isNull(plugins) ? Collections.emptyList() : plugins);
        } else {
            handleRows(plugins, eventType);
        }
    }

    @Override
    protected void doSnapshot(final List<PluginData> dataList, final String namespaceId) {
        if (dataList.stream().anyMatch(data -> !namespaceId.equals(data.getNamespaceId()))) {
            throw new SnapshotRejection(Signal.NAMESPACE_MISMATCH, "Snapshot row namespace does not match the connection");
        }
        pluginDataSubscriber.applyPluginDataSnapshot(namespaceId, dataList);
    }

    @Override
    protected void doUpdate(final List<PluginData> dataList) {
        dataList.forEach(pluginDataSubscriber::onSubscribe);
    }

    @Override
    protected void doDelete(final List<PluginData> dataList) {
        dataList.forEach(pluginDataSubscriber::unSubscribe);
    }

}

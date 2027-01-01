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

import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;

import java.util.List;

/**
 * The type Selector data handler.
 */
public class SelectorDataHandler extends AbstractDataHandler<SelectorData> {

    private final PluginDataSubscriber pluginDataSubscriber;

    public SelectorDataHandler(final PluginDataSubscriber pluginDataSubscriber) {
        this.pluginDataSubscriber = pluginDataSubscriber;
    }

    @Override
    public List<SelectorData> convert(final String json) {
        return GsonUtils.getInstance().fromList(json, SelectorData.class);
    }

    @Override
    protected void doRefresh(final List<SelectorData> dataList) {
        pluginDataSubscriber.prepareSelectorRefresh(dataList);
        pluginDataSubscriber.onSelectorRefresh(dataList);
    }

    @Override
    protected void doScopedRefresh(final List<SelectorData> dataList) {
        pluginDataSubscriber.refreshSelectorDataScoped(dataList);
    }

    @Override
    protected void doSnapshot(final List<SelectorData> dataList, final String namespaceId) {
        if (dataList.stream().anyMatch(data -> !namespaceId.equals(data.getNamespaceId()))) {
            throw new SnapshotRejection(Signal.NAMESPACE_MISMATCH, "Snapshot row namespace does not match the connection");
        }
        pluginDataSubscriber.applySelectorDataSnapshot(namespaceId, dataList);
    }

    @Override
    protected void doUpdate(final List<SelectorData> dataList) {
        dataList.forEach(pluginDataSubscriber::onSelectorSubscribe);
    }

    @Override
    protected void doDelete(final List<SelectorData> dataList) {
        dataList.forEach(pluginDataSubscriber::unSelectorSubscribe);
    }
}

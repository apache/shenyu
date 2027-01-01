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

import java.util.List;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;

/**
 * The type rule data handler.
 */
public class RuleDataHandler extends AbstractDataHandler<RuleData> {

    private final PluginDataSubscriber pluginDataSubscriber;

    public RuleDataHandler(final PluginDataSubscriber pluginDataSubscriber) {
        this.pluginDataSubscriber = pluginDataSubscriber;
    }

    @Override
    public List<RuleData> convert(final String json) {
        return GsonUtils.getInstance().fromList(json, RuleData.class);
    }

    @Override
    protected void doRefresh(final List<RuleData> dataList) {
        pluginDataSubscriber.prepareRuleRefresh(dataList);
        pluginDataSubscriber.onRuleRefresh(dataList);
    }

    @Override
    protected void doScopedRefresh(final List<RuleData> dataList) {
        pluginDataSubscriber.refreshRuleDataScoped(dataList);
    }

    @Override
    protected void doSnapshot(final List<RuleData> dataList, final String namespaceId) {
        if (dataList.stream().anyMatch(data -> !namespaceId.equals(data.getNamespaceId()))) {
            throw new SnapshotRejection(Signal.NAMESPACE_MISMATCH, "Snapshot row namespace does not match the connection");
        }
        pluginDataSubscriber.applyRuleDataSnapshot(namespaceId, dataList);
    }

    @Override
    protected void doUpdate(final List<RuleData> dataList) {
        dataList.forEach(pluginDataSubscriber::onRuleSubscribe);
    }

    @Override
    protected void doDelete(final List<RuleData> dataList) {
        dataList.forEach(pluginDataSubscriber::unRuleSubscribe);
    }
}

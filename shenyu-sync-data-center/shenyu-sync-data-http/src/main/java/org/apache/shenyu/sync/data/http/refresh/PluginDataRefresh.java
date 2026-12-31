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

package org.apache.shenyu.sync.data.http.refresh;

import com.google.gson.JsonObject;
import com.google.gson.reflect.TypeToken;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;

/**
 * The type Plugin data refresh.
 */
public class PluginDataRefresh extends AbstractDataRefresh<PluginData> {

    /**
     * logger.
     */
    private static final Logger LOG = LoggerFactory.getLogger(PluginDataRefresh.class);

    private final PluginDataSubscriber pluginDataSubscriber;

    private final Set<String> rejected = new HashSet<>();

    public PluginDataRefresh(final PluginDataSubscriber pluginDataSubscriber) {
        this.pluginDataSubscriber = pluginDataSubscriber;
    }

    @Override
    protected JsonObject convert(final JsonObject data) {
        return data.getAsJsonObject(ConfigGroupEnum.PLUGIN.name());
    }

    @Override
    protected ConfigData<PluginData> fromJson(final JsonObject data) {
        return GsonUtils.getGson().fromJson(data, new TypeToken<ConfigData<PluginData>>() {
        }.getType());
    }

    @Override
    protected boolean updateCacheIfNeed(final ConfigData<PluginData> result) {
        return updateCacheIfNeed(result, ConfigGroupEnum.PLUGIN);
    }

    @Override
    public ConfigData<?> cacheConfigData() {
        return GROUP_CACHE.get(ConfigGroupEnum.PLUGIN);
    }

    boolean refresh(final JsonObject groups, final String namespaceId) {
        JsonObject group = convert(groups);
        // The factory visits every refresher. Only responses carrying PLUGIN need to wait for its callbacks.
        return Objects.nonNull(group) && applyPluginGroup(groups, group, namespaceId);
    }

    @Override
    protected void refresh(final List<PluginData> data) {
        pluginDataSubscriber.refreshPluginDataAll(data);
        if (CollectionUtils.isEmpty(data)) {
            LOG.info("clear all plugin data cache");
            return;
        }
        data.forEach(pluginDataSubscriber::onSubscribe);
    }

    private synchronized boolean applyPluginGroup(final JsonObject groups, final JsonObject group, final String namespaceId) {
        if (Objects.isNull(namespaceId)) {
            return super.refresh(groups);
        }
        ConfigData<PluginData> desired = fromJson(group);
        DataRefreshFactory.decoded(group, desired.getLastModifyTime());
        PluginDataSubscriber.verifyPluginNamespaces(namespaceId, desired.getData());
        boolean changed = updateCacheIfNeed(desired);
        if (!changed && (rejected.isEmpty() || !Objects.equals(desired.getMd5(), cacheConfigData().getMd5()))) {
            DataRefreshFactory.observe(Signal.UNCHANGED, 0);
            return false;
        }
        if (changed) {
            DataRefreshFactory.observe(Signal.ADVANCED, 0);
            rejected.clear();
            pluginDataSubscriber.preparePluginRefresh(namespaceId, desired.getData());
        } else {
            DataRefreshFactory.observe(Signal.RETRY, 0);
        }
        if (Objects.nonNull(desired.getData())) {
            desired.getData().forEach(row -> {
                if (changed || rejected.contains(row.getName())) {
                    apply(row, !changed);
                }
            });
        }
        DataRefreshFactory.observe(Signal.UPDATED, 0);
        return true;
    }

    private void apply(final PluginData row, final boolean retry) {
        if (retry) {
            DataRefreshFactory.observe(Signal.RETRIED_ROW, 0);
        }
        if (pluginDataSubscriber.trySubscribePlugin(row)) {
            rejected.remove(row.getName());
        } else {
            // Poll using the last received digest: only another PLUGIN delivery retries this row.
            rejected.add(row.getName());
            if (retry) {
                DataRefreshFactory.observe(Signal.RETRY_REJECTED, 0);
            }
        }
    }

}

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
import org.apache.commons.collections4.ListUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;

/**
 * The type Selector data refresh.
 */
public class SelectorDataRefresh extends AbstractDataRefresh<SelectorData> {

    /**
     * logger.
     */
    private static final Logger LOG = LoggerFactory.getLogger(SelectorDataRefresh.class);

    private final PluginDataSubscriber pluginDataSubscriber;

    private final String namespaceId;

    private final Object snapshotLock = new Object();

    public SelectorDataRefresh(final PluginDataSubscriber pluginDataSubscriber) {
        this(pluginDataSubscriber, Constants.SYS_DEFAULT_NAMESPACE_ID);
    }

    SelectorDataRefresh(final PluginDataSubscriber pluginDataSubscriber, final String namespaceId) {
        this.pluginDataSubscriber = pluginDataSubscriber;
        this.namespaceId = StringUtils.defaultIfBlank(namespaceId, Constants.SYS_DEFAULT_NAMESPACE_ID);
    }

    @Override
    protected JsonObject convert(final JsonObject data) {
        return data.getAsJsonObject(ConfigGroupEnum.SELECTOR.name());
    }

    @Override
    protected ConfigData<SelectorData> fromJson(final JsonObject data) {
        return GsonUtils.getGson().fromJson(data, new TypeToken<ConfigData<SelectorData>>() {
        }.getType());
    }

    @Override
    protected boolean updateCacheIfNeed(final ConfigData<SelectorData> result) {
        return updateCacheIfNeed(result, ConfigGroupEnum.SELECTOR);
    }

    @Override
    public ConfigData<?> cacheConfigData() {
        return GROUP_CACHE.get(ConfigGroupEnum.SELECTOR);
    }

    @Override
    public Boolean refresh(final JsonObject data) {
        final JsonObject group = convert(data);
        if (Objects.isNull(group)) {
            return false;
        }
        final ConfigData<SelectorData> snapshot = fromJson(group);
        DataRefreshFactory.decoded(group, snapshot.getLastModifyTime());
        if (!prepareSnapshot(snapshot)) {
            return false;
        }
        // A newer snapshot must not recreate a selector while its previous removal is still running.
        synchronized (snapshotLock) {
            if (!updateCacheIfNeed(snapshot)) {
                DataRefreshFactory.observe(Signal.UNCHANGED, 0);
                return false;
            }
            DataRefreshFactory.observe(Signal.ADVANCED, 0);
            refresh(snapshot.getData());
            DataRefreshFactory.observe(Signal.UPDATED, 0);
            return true;
        }
    }

    @Override
    protected void refresh(final List<SelectorData> data) {
        pluginDataSubscriber.applySelectorDataSnapshot(namespaceId, ListUtils.emptyIfNull(data));
    }

    private boolean prepareSnapshot(final ConfigData<SelectorData> snapshot) {
        final List<SelectorData> rows = ListUtils.emptyIfNull(snapshot.getData());
        final List<SelectorData> selectors = new ArrayList<>(rows.size());
        for (SelectorData row : rows) {
            // A response for a different namespace cannot establish which local selectors were removed.
            if (Objects.nonNull(row) && StringUtils.isNotBlank(row.getNamespaceId()) && !namespaceId.equals(row.getNamespaceId())) {
                LOG.warn("Ignoring HTTP selector snapshot for a different namespace");
                DataRefreshFactory.observe(Signal.NAMESPACE_MISMATCH, 0);
                return false;
            }
            if (Objects.isNull(row) || StringUtils.isAnyBlank(row.getId(), row.getPluginName())) {
                continue;
            }
            if (StringUtils.isBlank(row.getNamespaceId())) {
                row.setNamespaceId(namespaceId);
            }
            selectors.add(row);
        }
        if (selectors.size() != rows.size()) {
            DataRefreshFactory.observe(Signal.FILTERED, rows.size() - selectors.size());
            LOG.warn("Skipping {} malformed HTTP selector rows", rows.size() - selectors.size());
            // An unusable payload must not be mistaken for an explicit clear.
            if (selectors.isEmpty()) {
                DataRefreshFactory.observe(Signal.INVALID_SNAPSHOT, 0);
                return false;
            }
        }
        snapshot.setData(selectors);
        return true;
    }
}

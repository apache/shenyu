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
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.Collections;
import java.util.List;
import java.util.Objects;

/**
 * The type Plugin data refresh.
 */
public class PluginDataRefresh extends AbstractDataRefresh<PluginData> {

    /**
     * logger.
     */
    private static final Logger LOG = LoggerFactory.getLogger(PluginDataRefresh.class);

    private final PluginDataSubscriber pluginDataSubscriber;

    private final String namespace;

    private volatile ConfigData<PluginData> applied;

    public PluginDataRefresh(final PluginDataSubscriber pluginDataSubscriber) {
        this(pluginDataSubscriber, null);
    }

    /**
     * Consume complete plugin lists from a namespace-scoped HTTP fetch.
     * @param pluginDataSubscriber gateway cache subscriber
     * @param namespace namespace of the HTTP connection
     */
    public PluginDataRefresh(final PluginDataSubscriber pluginDataSubscriber, final String namespace) {
        this.pluginDataSubscriber = pluginDataSubscriber;
        this.namespace = namespace;
    }

    PluginDataRefresh scoped(final String connectionNamespace) {
        return new PluginDataRefresh(pluginDataSubscriber, connectionNamespace);
    }

    @Override
    public synchronized Boolean refresh(final JsonObject data) {
        if (Objects.isNull(namespace)) {
            return super.refresh(data);
        }
        JsonObject group = convert(data);
        if (Objects.isNull(group)) {
            return false;
        }
        ConfigData<PluginData> candidate = fromJson(group);
        if (Objects.nonNull(applied) && (Objects.equals(applied.getMd5(), candidate.getMd5()) || candidate.getLastModifyTime() <= applied.getLastModifyTime())) {
            return false;
        }
        List<PluginData> rows = Objects.isNull(candidate.getData()) ? Collections.emptyList() : candidate.getData();
        rows.forEach(this::checkNamespace);
        pluginDataSubscriber.applyPluginDataSnapshot(namespace, rows);
        // A failed subscriber apply must be retried on the next fetch with the same md5.
        applied = candidate;
        return true;
    }

    @Override
    protected void refresh(final List<PluginData> data) {
        pluginDataSubscriber.refreshPluginDataAll();
        if (CollectionUtils.isEmpty(data)) {
            LOG.info("clear all plugin data cache");
            return;
        }
        data.forEach(pluginDataSubscriber::onSubscribe);
    }

    private void checkNamespace(final PluginData row) {
        if (Objects.isNull(row)) {
            throw new IllegalArgumentException("Missing HTTP plugin snapshot row");
        }
        if (StringUtils.isBlank(row.getNamespaceId()) && Objects.isNull(row.getPromptRegistry())) {
            // Older Admin releases omit the namespace on ordinary plugin rows.
            row.setNamespaceId(namespace);
        }
        if (!namespace.equals(row.getNamespaceId())) {
            throw new IllegalArgumentException("HTTP plugin snapshot namespace mismatch");
        }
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
        return Objects.isNull(namespace) ? GROUP_CACHE.get(ConfigGroupEnum.PLUGIN) : applied;
    }

}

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

    private final String namespace;

    private volatile ConfigData<PluginData> applied;

    private String appliedNamespace;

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
        ConfigData<PluginData> current = applied;
        return Objects.isNull(namespace) && Objects.isNull(current) ? GROUP_CACHE.get(ConfigGroupEnum.PLUGIN) : current;
    }

    @Override
    public Boolean refresh(final JsonObject groups) {
        return refresh(groups, namespace);
    }

    boolean refresh(final JsonObject groups, final String namespaceId) {
        // Unrelated groups must not wait for a plugin callback.
        JsonObject group = convert(groups);
        if (Objects.isNull(group)) {
            return false;
        }
        return applySnapshot(groups, group, Objects.isNull(namespaceId) ? namespace : namespaceId);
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

    private synchronized boolean applySnapshot(final JsonObject groups, final JsonObject group, final String scope) {
        if (Objects.isNull(scope)) {
            return super.refresh(groups);
        }
        ConfigData<PluginData> desired = fromJson(group);
        verifySnapshot(scope, desired.getData());
        // Admin clocks can differ, so a changed snapshot may have an earlier timestamp.
        boolean changed = Objects.isNull(applied) || !scope.equals(appliedNamespace) || !Objects.equals(applied.getMd5(), desired.getMd5());
        if (!changed && rejected.isEmpty()) {
            return false;
        }
        if (changed) {
            // Only the original array can establish absence, before legacy rows inherit the namespace.
            pluginDataSubscriber.preparePluginRefresh(scope, desired.getData());
        }
        applyRows(desired.getData(), changed);
        if (changed) {
            // A subscriber exception must leave the cursor retryable on the next fetch.
            applied = desired;
            appliedNamespace = scope;
        }
        return true;
    }

    private void verifySnapshot(final String scope, final List<PluginData> rows) {
        if (Objects.nonNull(namespace) && !namespace.equals(scope)) {
            throw new IllegalArgumentException("HTTP plugin snapshot namespace mismatch");
        }
        PluginDataSubscriber.verifyPluginNamespaces(scope, rows);
        if (Objects.nonNull(rows) && rows.stream().anyMatch(row -> Objects.nonNull(row.getPromptRegistry()) && !scope.equals(row.getNamespaceId()))) {
            throw new IllegalArgumentException("Prompt registry row does not match the HTTP namespace");
        }
    }

    private void applyRows(final List<PluginData> rows, final boolean changed) {
        Set<String> failed = new HashSet<>();
        if (Objects.nonNull(rows)) {
            for (PluginData row : rows) {
                if (!changed && !rejected.contains(row.getName())) {
                    continue;
                }
                if (Objects.isNull(row.getNamespaceId())) {
                    row.setNamespaceId(namespace);
                }
                if (!pluginDataSubscriber.trySubscribePlugin(row)) {
                    failed.add(row.getName());
                }
            }
        }
        // Poll using the last received digest, retrying only rejected resources upon redelivery.
        rejected.clear();
        rejected.addAll(failed);
    }
}

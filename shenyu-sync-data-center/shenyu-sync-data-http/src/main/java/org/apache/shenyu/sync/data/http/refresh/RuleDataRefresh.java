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
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.Collections;
import java.util.List;
import java.util.Objects;

/**
 * The type Rule data refresh.
 */
public class RuleDataRefresh extends AbstractDataRefresh<RuleData> {

    private static final Logger LOG = LoggerFactory.getLogger(RuleDataRefresh.class);

    private final PluginDataSubscriber pluginDataSubscriber;

    private final String namespaceId;

    private final ConfirmedSnapshotTracker<RuleData> tracker = new ConfirmedSnapshotTracker<>(LOG, "rule");

    public RuleDataRefresh(final PluginDataSubscriber pluginDataSubscriber) {
        this(pluginDataSubscriber, Constants.SYS_DEFAULT_NAMESPACE_ID);
    }

    RuleDataRefresh(final PluginDataSubscriber pluginDataSubscriber, final String namespaceId) {
        this.pluginDataSubscriber = pluginDataSubscriber;
        this.namespaceId = namespaceId;
    }

    @Override
    protected JsonObject convert(final JsonObject data) {
        return data.getAsJsonObject(ConfigGroupEnum.RULE.name());
    }

    @Override
    protected ConfigData<RuleData> fromJson(final JsonObject data) {
        return GsonUtils.getGson().fromJson(data, new TypeToken<ConfigData<RuleData>>() {
        }.getType());
    }

    @Override
    protected boolean updateCacheIfNeed(final ConfigData<RuleData> result) {
        return tracker.apply(result, this::refresh);
    }

    @Override
    int recoveryDelaySeconds() {
        return tracker.recoveryDelaySeconds();
    }

    /**
     * Each RULE subscriber acknowledges its own completed application, so a shared group cache
     * could advertise another subscriber's digest before this one has applied it.
     *
     * @return the last successfully applied snapshot, or null until the first application succeeds
     */
    @Override
    public ConfigData<?> cacheConfigData() {
        return tracker.appliedConfig();
    }

    @Override
    public Boolean refresh(final JsonObject data) {
        final JsonObject rules = convert(data);
        if (Objects.isNull(rules)) {
            return false;
        }
        ConfigData<RuleData> result = fromJson(rules);
        DataRefreshFactory.decoded(rules, result.getLastModifyTime());
        return updateCacheIfNeed(result);
    }

    @Override
    protected void refresh(final List<RuleData> data) {
        pluginDataSubscriber.applyRuleDataSnapshot(namespaceId, Objects.isNull(data) ? Collections.emptyList() : data);
    }
}

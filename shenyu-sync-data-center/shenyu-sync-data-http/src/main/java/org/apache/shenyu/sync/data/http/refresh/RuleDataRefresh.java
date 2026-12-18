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

import java.util.Collections;
import java.util.List;
import java.util.Objects;

/**
 * The type Rule data refresh.
 */
public class RuleDataRefresh extends AbstractDataRefresh<RuleData> {

    private final PluginDataSubscriber pluginDataSubscriber;

    private final String namespaceId;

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
        return updateCacheIfNeed(result, ConfigGroupEnum.RULE);
    }

    @Override
    public ConfigData<?> cacheConfigData() {
        return GROUP_CACHE.get(ConfigGroupEnum.RULE);
    }

    @Override
    public Boolean refresh(final JsonObject data) {
        // The factory visits every group, so unrelated responses must not wait for rule callbacks.
        if (!data.has(ConfigGroupEnum.RULE.name())) {
            return false;
        }
        // Keep version selection and synchronous application in the same order across Admin polls.
        synchronized (this) {
            return super.refresh(data);
        }
    }

    @Override
    protected void refresh(final List<RuleData> data) {
        pluginDataSubscriber.applyRuleDataSnapshot(namespaceId, Objects.isNull(data) ? Collections.emptyList() : data);
    }
}

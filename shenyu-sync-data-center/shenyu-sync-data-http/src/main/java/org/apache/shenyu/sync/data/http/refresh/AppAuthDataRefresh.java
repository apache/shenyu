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
import org.apache.shenyu.common.dto.AppAuthData;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.sync.data.api.AuthDataSubscriber;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Objects;
import java.util.Set;

/**
 * The type app auth data refresh.
 */
public class AppAuthDataRefresh extends AbstractDataRefresh<AppAuthData> {

    /**
     * logger.
     */
    private static final Logger LOG = LoggerFactory.getLogger(AppAuthDataRefresh.class);

    private final List<AuthDataSubscriber> authDataSubscribers;

    // Guarded by the monitor of refresh(JsonObject): the app keys of the snapshot applied last, in its order.
    private final Set<String> previousAppKeys = new LinkedHashSet<>();

    public AppAuthDataRefresh(final List<AuthDataSubscriber> authDataSubscribers) {
        this.authDataSubscribers = authDataSubscribers;
    }

    @Override
    protected JsonObject convert(final JsonObject data) {
        return data.getAsJsonObject(ConfigGroupEnum.APP_AUTH.name());
    }

    @Override
    protected ConfigData<AppAuthData> fromJson(final JsonObject data) {
        return GsonUtils.getGson().fromJson(data, new TypeToken<ConfigData<AppAuthData>>() {
        }.getType());
    }

    @Override
    protected boolean updateCacheIfNeed(final ConfigData<AppAuthData> result) {
        return updateCacheIfNeed(result, ConfigGroupEnum.APP_AUTH);
    }

    @Override
    public ConfigData<?> cacheConfigData() {
        return GROUP_CACHE.get(ConfigGroupEnum.APP_AUTH);
    }

    @Override
    public synchronized Boolean refresh(final JsonObject data) {
        // Version selection and the subscriber callbacks must complete in the same order. Otherwise a snapshot
        // that was selected first is reconciled against a newer one, and removes apps that the newer one still has.
        return super.refresh(data);
    }

    @Override
    protected void refresh(final List<AppAuthData> data) {
        if (CollectionUtils.isEmpty(data)) {
            LOG.info("clear all appAuth data cache");
            previousAppKeys.clear();
            authDataSubscribers.forEach(AuthDataSubscriber::refresh);
            return;
        }
        // The tracked keys and the applied entries must be the same set, so both skip what has no app key.
        List<AppAuthData> currentApps = new ArrayList<>();
        Set<String> currentAppKeys = new LinkedHashSet<>();
        for (AppAuthData appAuthData : data) {
            if (Objects.nonNull(appAuthData) && StringUtils.isNotBlank(appAuthData.getAppKey())) {
                currentApps.add(appAuthData);
                currentAppKeys.add(appAuthData.getAppKey());
            } else {
                LOG.warn("ignore app auth snapshot entry without appKey");
            }
        }
        if (currentApps.isEmpty()) {
            // An unusable snapshot, not an empty one: removing every app here would stop all traffic on a payload
            // that no admin can have meant, as the metadata refresh keeps its version for a snapshot of null rows.
            LOG.warn("ignore HTTP app auth snapshot without an entry that has an appKey");
            return;
        }
        List<String> removedAppKeys = new ArrayList<>();
        for (String previousAppKey : previousAppKeys) {
            if (!currentAppKeys.contains(previousAppKey)) {
                removedAppKeys.add(previousAppKey);
            }
        }
        if (!removedAppKeys.isEmpty()) {
            // the only trace an operator gets when the gateway stops accepting these apps
            LOG.warn("Remove the app auth data that the HTTP snapshot no longer contains: {}", removedAppKeys);
        }
        // The tracked keys are the keys of this snapshot before any subscriber is called. When a subscriber throws,
        // the snapshot is not applied again, and an app that an earlier subscriber applied already must still be
        // removed by the next snapshot that drops it.
        previousAppKeys.clear();
        previousAppKeys.addAll(currentAppKeys);
        removedAppKeys.forEach(appKey -> authDataSubscribers.forEach(
                subscriber -> subscriber.unSubscribe(AppAuthData.builder().appKey(appKey).build())));
        // A full snapshot replaces the applied set: an app missing from it keeps authenticating otherwise.
        currentApps.forEach(appAuthData -> authDataSubscribers.forEach(subscriber -> subscriber.onSubscribe(appAuthData)));
    }
}

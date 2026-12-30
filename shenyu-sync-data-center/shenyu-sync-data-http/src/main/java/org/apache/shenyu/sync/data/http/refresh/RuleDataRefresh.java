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
import org.apache.shenyu.common.utils.InitialSyncApplication;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.Collections;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.CompletableFuture;

/**
 * The type Rule data refresh.
 */
public class RuleDataRefresh extends AbstractDataRefresh<RuleData> {

    private static final Logger LOG = LoggerFactory.getLogger(RuleDataRefresh.class);

    private static final int INITIAL_RETRY_SECONDS = 5;

    private static final int MAX_RETRY_SECONDS = 60;

    private final PluginDataSubscriber pluginDataSubscriber;

    private final String namespaceId;

    // Deferred completion and the next delivery must agree on which snapshot is in flight.
    private final Object applicationLock = new Object();

    private volatile ConfigData<RuleData> appliedConfig;

    // Zero once applied. Polls during an in-flight attempt share the same delay.
    private volatile int recoveryDelaySeconds;

    private String attemptedDigest;

    private boolean applying;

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
        synchronized (applicationLock) {
            if (applying) {
                DataRefreshFactory.observe(Signal.IN_FLIGHT, 0);
                return false;
            }
            if (!shouldApply(result)) {
                DataRefreshFactory.observe(Signal.UNCHANGED, 0);
                return false;
            }
            // Even a rejected snapshot can already have changed some rows in the subscriber.
            applying = true;
            recoveryDelaySeconds = recoveryDelaySeconds > 0 && Objects.equals(attemptedDigest, result.getMd5())
                    ? Math.min(MAX_RETRY_SECONDS, recoveryDelaySeconds * 2) : INITIAL_RETRY_SECONDS;
            attemptedDigest = result.getMd5();
            CompletableFuture<Void> completion = InitialSyncApplication.observe(() -> applySnapshot(result.getData()))
                    .whenComplete((ignored, failure) -> completeSnapshot(result, failure));
            DataRefreshFactory.ruleApplication(completion);
            return recoveryDelaySeconds == 0;
        }
    }

    private boolean shouldApply(final ConfigData<RuleData> result) {
        // Replay the last good digest too if a partial update needs repair. Admin clocks can differ.
        return recoveryDelaySeconds > 0 || Objects.isNull(appliedConfig) || !Objects.equals(appliedConfig.getMd5(), result.getMd5());
    }

    private void applySnapshot(final List<RuleData> data) {
        try {
            refresh(data);
        } catch (RuntimeException ex) {
            // Keep any work registered before the throw in the same completion.
            InitialSyncApplication.reportFailure(ex);
        }
    }

    private void completeSnapshot(final ConfigData<RuleData> result, final Throwable failure) {
        synchronized (applicationLock) {
            applying = false;
            if (Objects.nonNull(failure)) {
                LOG.warn("HTTP rule snapshot application failed, retry delay is {} seconds", recoveryDelaySeconds, failure);
                return;
            }
            appliedConfig = result;
            recoveryDelaySeconds = 0;
            attemptedDigest = null;
        }
    }

    int recoveryDelaySeconds() {
        return recoveryDelaySeconds;
    }

    /**
     * Each RULE subscriber acknowledges its own completed application, so a shared group cache
     * could advertise another subscriber's digest before this one has applied it.
     *
     * @return the last successfully applied snapshot, or null until the first application succeeds
     */
    @Override
    public ConfigData<?> cacheConfigData() {
        return appliedConfig;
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

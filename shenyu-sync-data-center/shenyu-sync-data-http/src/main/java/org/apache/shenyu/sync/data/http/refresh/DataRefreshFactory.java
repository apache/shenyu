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
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.sync.data.api.AuthDataSubscriber;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Channel;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Delivery;
import org.apache.shenyu.sync.data.api.ConfigLifecycleRecorder.Signal;
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.apache.shenyu.sync.data.api.ProxySelectorDataSubscriber;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamDataSubscriber;
import org.apache.shenyu.sync.data.api.AiProxyApiKeyDataSubscriber;

import java.util.EnumMap;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.CompletableFuture;
import java.util.stream.Collectors;

/**
 * The type Data refresh factory.
 */
public final class DataRefreshFactory {

    // A dispatch can nest on the same thread. Restore its enclosing observation on exit.
    private static final ThreadLocal<Delivery> CURRENT = new ThreadLocal<>();

    private static final EnumMap<ConfigGroupEnum, DataRefresh> ENUM_MAP = new EnumMap<>(ConfigGroupEnum.class);

    /**
     * Instantiates a new Data refresh factory.
     *
     * @param pluginDataSubscriber the plugin data subscriber
     * @param metaDataSubscribers  the meta data subscribers
     * @param authDataSubscribers  the auth data subscribers
     */
    public DataRefreshFactory(final PluginDataSubscriber pluginDataSubscriber,
                              final List<MetaDataSubscriber> metaDataSubscribers,
                              final List<AuthDataSubscriber> authDataSubscribers,
                              final List<ProxySelectorDataSubscriber> proxySelectorDataSubscribers,
                              final List<DiscoveryUpstreamDataSubscriber> discoveryUpstreamDataSubscribers,
                              final List<AiProxyApiKeyDataSubscriber> aiProxyApiKeyDataSubscribers
                              ) {
        this(pluginDataSubscriber, metaDataSubscribers, authDataSubscribers, proxySelectorDataSubscribers,
                discoveryUpstreamDataSubscribers, aiProxyApiKeyDataSubscribers, Constants.SYS_DEFAULT_NAMESPACE_ID);
    }

    /**
     * Create refreshers for the namespace requested by this gateway.
     *
     * @param pluginDataSubscriber the plugin data subscriber
     * @param metaDataSubscribers the metadata subscribers
     * @param authDataSubscribers the authorization subscribers
     * @param proxySelectorDataSubscribers the proxy selector subscribers
     * @param discoveryUpstreamDataSubscribers the discovery upstream subscribers
     * @param aiProxyApiKeyDataSubscribers the AI Proxy API key subscribers
     * @param namespaceId the gateway namespace
     */
    public DataRefreshFactory(final PluginDataSubscriber pluginDataSubscriber,
                              final List<MetaDataSubscriber> metaDataSubscribers,
                              final List<AuthDataSubscriber> authDataSubscribers,
                              final List<ProxySelectorDataSubscriber> proxySelectorDataSubscribers,
                              final List<DiscoveryUpstreamDataSubscriber> discoveryUpstreamDataSubscribers,
                              final List<AiProxyApiKeyDataSubscriber> aiProxyApiKeyDataSubscribers,
                              final String namespaceId) {
        ENUM_MAP.put(ConfigGroupEnum.PLUGIN, new PluginDataRefresh(pluginDataSubscriber));
        ENUM_MAP.put(ConfigGroupEnum.SELECTOR, new SelectorDataRefresh(pluginDataSubscriber, namespaceId));
        ENUM_MAP.put(ConfigGroupEnum.RULE, new RuleDataRefresh(pluginDataSubscriber, namespaceId));
        ENUM_MAP.put(ConfigGroupEnum.APP_AUTH, new AppAuthDataRefresh(authDataSubscribers));
        ENUM_MAP.put(ConfigGroupEnum.META_DATA, new MetaDataRefresh(metaDataSubscribers));
        ENUM_MAP.put(ConfigGroupEnum.PROXY_SELECTOR, new ProxySelectorRefresh(proxySelectorDataSubscribers));
        ENUM_MAP.put(ConfigGroupEnum.DISCOVER_UPSTREAM, new DiscoveryUpstreamDataRefresh(discoveryUpstreamDataSubscribers));
        ENUM_MAP.put(ConfigGroupEnum.AI_PROXY_API_KEY, new AiProxyApiKeyDataRefresh(aiProxyApiKeyDataSubscribers));
    }

    /**
     * Executor.
     *
     * @param data the data
     * @return the boolean
     */
    public boolean executor(final JsonObject data) {
        return executor(data, null);
    }

    /**
     * Apply the received groups in the namespace requested from Admin.
     * @param data response groups
     * @param namespaceId requested namespace
     * @return whether a group changed
     */
    public boolean executor(final JsonObject data, final String namespaceId) {
        return executor(data, namespaceId, Channel.NONE);
    }

    public boolean executor(final JsonObject data, final String namespaceId, final Channel source) {
        List<Boolean> result = ENUM_MAP.entrySet().stream()
                .map(entry -> dispatch(data, namespaceId, source, entry.getKey(), entry.getValue()))
                .collect(Collectors.toList());
        return result.stream().anyMatch(Boolean.TRUE::equals);
    }

    private Boolean refreshGroup(final JsonObject data, final String namespaceId, final DataRefresh refresher) {
        return refresher instanceof PluginDataRefresh plugins ? plugins.refresh(data, namespaceId) : refresher.refresh(data);
    }

    private Boolean dispatch(final JsonObject data, final String namespaceId, final Channel source, final ConfigGroupEnum group, final DataRefresh refresh) {
        if (source == Channel.NONE || Objects.isNull(data) || !data.has(group.name())) {
            return refreshGroup(data, namespaceId, refresh);
        }
        Delivery outer = CURRENT.get();
        try (Delivery delivery = source.begin(group, null, true)) {
            CURRENT.set(delivery);
            delivery.signal(Signal.DECODE, 0);
            try {
                return refreshGroup(data, namespaceId, refresh);
            } catch (RuntimeException error) {
                delivery.signal(Signal.FAILED, 0);
                throw error;
            }
        } finally {
            if (Objects.isNull(outer)) {
                CURRENT.remove();
            } else {
                CURRENT.set(outer);
            }
        }
    }

    static void decoded(final JsonObject group, final long timestamp) {
        Delivery delivery = CURRENT.get();
        if (Objects.nonNull(delivery)) {
            delivery.signal(Signal.REFRESH, 0);
            if (group.has("lastModifyTime") && !group.get("lastModifyTime").isJsonNull()) {
                delivery.signal(Signal.SOURCE_TIME, timestamp);
            }
        }
    }

    static void snapshotApplication(final CompletableFuture<Void> completion) {
        Delivery delivery = CURRENT.get();
        if (Objects.isNull(delivery) || delivery == Delivery.NONE) {
            return;
        }
        // Only the stage after completeSnapshot confirms publication of the applied cursor.
        if (!completion.isDone()) {
            delivery.signal(Signal.PENDING, 0);
            delivery.application(completion.thenApply(ignored -> true), false);
        } else if (completion.isCompletedExceptionally()) {
            delivery.signal(Signal.APPLICATION_FAILED, 0);
        } else {
            delivery.signal(Signal.ADVANCED, 0);
            delivery.signal(Signal.UPDATED, 0);
        }
    }

    static void observe(final Signal signal, final long value) {
        Delivery delivery = CURRENT.get();
        if (Objects.nonNull(delivery)) {
            delivery.signal(signal, value);
        }
    }

    /**
     * Delay polling while a fetched snapshot is pending or needs to be retried.
     *
     * @param groups only the groups requested in this fetch, so unrelated retries do not delay the poll
     * @return the maximum delay in seconds across the requested groups, or zero when no recovery is needed
     */
    public int recoveryDelaySeconds(final ConfigGroupEnum... groups) {
        int delay = 0;
        for (ConfigGroupEnum group : groups) {
            delay = Math.max(delay, recoveryDelaySeconds(group));
        }
        return delay;
    }

    /**
     * Delay polling while a group's snapshot is pending or needs to be retried.
     *
     * @param group the configuration group
     * @return the delay in seconds, or zero when no recovery is needed
     */
    public int recoveryDelaySeconds(final ConfigGroupEnum group) {
        DataRefresh dataRefresh = ENUM_MAP.get(group);
        return dataRefresh instanceof AbstractDataRefresh<?> refresh ? refresh.recoveryDelaySeconds() : 0;
    }

    /**
     * Cache config data.
     *
     * @param group the group
     * @return the config data
     */
    public ConfigData<?> cacheConfigData(final ConfigGroupEnum group) {
        DataRefresh dataRefresh = ENUM_MAP.get(group);
        // In case new ConfigGroupEnum is added but not registered here yet, avoid NPE to keep HTTP sync alive
        return Objects.isNull(dataRefresh) ? null : dataRefresh.cacheConfigData();
    }
}

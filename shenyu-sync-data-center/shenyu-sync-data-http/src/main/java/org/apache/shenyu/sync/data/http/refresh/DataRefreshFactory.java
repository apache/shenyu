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
import org.apache.shenyu.sync.data.api.MetaDataSubscriber;
import org.apache.shenyu.sync.data.api.PluginDataSubscriber;
import org.apache.shenyu.sync.data.api.ProxySelectorDataSubscriber;
import org.apache.shenyu.sync.data.api.DiscoveryUpstreamDataSubscriber;
import org.apache.shenyu.sync.data.api.AiProxyApiKeyDataSubscriber;

import java.util.EnumMap;
import java.util.List;
import java.util.Objects;
import java.util.stream.Collectors;

/**
 * The type Data refresh factory.
 */
public final class DataRefreshFactory {

    private final EnumMap<ConfigGroupEnum, DataRefresh> refreshers = new EnumMap<>(ConfigGroupEnum.class);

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
                discoveryUpstreamDataSubscribers, aiProxyApiKeyDataSubscribers, null);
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
        refreshers.put(ConfigGroupEnum.PLUGIN, new PluginDataRefresh(pluginDataSubscriber, namespaceId));
        refreshers.put(ConfigGroupEnum.SELECTOR, new SelectorDataRefresh(pluginDataSubscriber, namespaceId));
        refreshers.put(ConfigGroupEnum.RULE, new RuleDataRefresh(pluginDataSubscriber,
                Objects.isNull(namespaceId) ? Constants.SYS_DEFAULT_NAMESPACE_ID : namespaceId));
        refreshers.put(ConfigGroupEnum.APP_AUTH, new AppAuthDataRefresh(authDataSubscribers));
        refreshers.put(ConfigGroupEnum.META_DATA, new MetaDataRefresh(metaDataSubscribers));
        refreshers.put(ConfigGroupEnum.PROXY_SELECTOR, new ProxySelectorRefresh(proxySelectorDataSubscribers));
        refreshers.put(ConfigGroupEnum.DISCOVER_UPSTREAM, new DiscoveryUpstreamDataRefresh(discoveryUpstreamDataSubscribers));
        refreshers.put(ConfigGroupEnum.AI_PROXY_API_KEY, new AiProxyApiKeyDataRefresh(aiProxyApiKeyDataSubscribers));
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
        List<Boolean> result = refreshers.values().stream()
                .map(refresh -> refresh instanceof PluginDataRefresh plugins ? plugins.refresh(data, namespaceId) : refresh.refresh(data))
                .collect(Collectors.toList());
        return result.stream().anyMatch(Boolean.TRUE::equals);
    }

    /**
     * Delay polling while a rule snapshot is pending or needs to be retried.
     *
     * @return the delay in seconds, or zero when no rule recovery is needed
     */
    public int ruleRecoveryDelaySeconds() {
        return ((RuleDataRefresh) refreshers.get(ConfigGroupEnum.RULE)).recoveryDelaySeconds();
    }

    /**
     * Cache config data.
     *
     * @param group the group
     * @return the config data
     */
    public ConfigData<?> cacheConfigData(final ConfigGroupEnum group) {
        DataRefresh dataRefresh = refreshers.get(group);
        // In case new ConfigGroupEnum is added but not registered here yet, avoid NPE to keep HTTP sync alive
        return Objects.isNull(dataRefresh) ? null : dataRefresh.cacheConfigData();
    }
}

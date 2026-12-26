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

package org.apache.shenyu.admin.listener;

import jakarta.annotation.Resource;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.concurrent.atomic.AtomicLong;
import java.util.function.Function;
import java.util.function.Supplier;
import org.apache.commons.codec.digest.DigestUtils;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.listener.http.HttpLongPollingDataChangedListener;
import org.apache.shenyu.admin.model.vo.NamespaceVO;
import org.apache.shenyu.admin.service.AppAuthService;
import org.apache.shenyu.admin.service.DiscoveryUpstreamService;
import org.apache.shenyu.admin.service.MetaDataService;
import org.apache.shenyu.admin.service.NamespacePluginService;
import org.apache.shenyu.admin.service.NamespaceService;
import org.apache.shenyu.admin.service.ProxySelectorService;
import org.apache.shenyu.admin.service.AiProxyApiKeyService;
import org.apache.shenyu.admin.service.RuleService;
import org.apache.shenyu.admin.service.SelectorService;
import org.apache.shenyu.common.dto.AppAuthData;
import org.apache.shenyu.common.dto.ConfigData;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.MetaData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.ProxyApiKeyData;
import org.apache.shenyu.common.dto.ProxySelectorData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.InitializingBean;

import static org.apache.shenyu.common.constant.Constants.SYS_DEFAULT_NAMESPACE_ID;


/**
 * Abstract class for ConfigEventListener.
 * As we think that the md5 value of the in-memory data is the same as the md5 value of the database,
 * although it may be a little different, but it doesn't matter, we will have thread to periodically
 * pull the data in the database.
 *
 * @since 2.0.0
 */
public abstract class AbstractDataChangedListener implements GatewayDataChangedListener, InitializingBean {

    /**
     * The constant CACHE.
     */
    protected static final ConcurrentMap<String, ConfigDataCache> CACHE = new ConcurrentHashMap<>();

    private static final AtomicLong REBUILD_ORDER = new AtomicLong();

    private static final Logger LOG = LoggerFactory.getLogger(AbstractDataChangedListener.class);

    @Resource
    private AppAuthService appAuthService;

    /**
     * The Plugin service.
     */
    @Resource
    private NamespacePluginService namespacePluginService;

    /**
     * The Rule service.
     */
    @Resource
    private RuleService ruleService;

    /**
     * The Selector service.
     */
    @Resource
    private SelectorService selectorService;

    /**
     * The MetaData service.
     */
    @Resource
    private MetaDataService metaDataService;

    @Resource
    private ProxySelectorService proxySelectorService;

    @Resource
    private DiscoveryUpstreamService discoveryUpstreamService;

    @Resource
    private NamespaceService namespaceService;

    @Resource
    private AiProxyApiKeyService aiProxyApiKeyService;

    /**
     * fetch configuration from cache.
     *
     * @param groupKey    the group key
     * @param namespaceId the namespaceId
     * @return the configuration data
     */
    public ConfigData<?> fetchConfig(final ConfigGroupEnum groupKey, final String namespaceId) {
        ConfigDataCache config = getOrLoadCache(groupKey, namespaceId);
        switch (groupKey) {
            case APP_AUTH:
                return buildConfigData(config, AppAuthData.class);
            case PLUGIN:
                return buildConfigData(config, PluginData.class);
            case RULE:
                return buildConfigData(config, RuleData.class);
            case SELECTOR:
                return buildConfigData(config, SelectorData.class);
            case META_DATA:
                return buildConfigData(config, MetaData.class);
            case PROXY_SELECTOR:
                return buildConfigData(config, ProxySelectorData.class);
            case DISCOVER_UPSTREAM:
                return buildConfigData(config, DiscoverySyncData.class);
            case AI_PROXY_API_KEY:
                return buildConfigData(config, ProxyApiKeyData.class);
            default:
                throw new IllegalStateException("Unexpected groupKey: " + groupKey);
        }
    }

    @Override
    public void onAppAuthChanged(final List<AppAuthData> changed, final DataEventTypeEnum eventType) {
        if (CollectionUtils.isEmpty(changed)) {
            return;
        }
        groupByNamespace(changed, AppAuthData::getNamespaceId, ConfigGroupEnum.APP_AUTH).forEach((namespaceId, namespaceChanged) -> {
            this.refreshCache(ConfigGroupEnum.APP_AUTH, namespaceId, () -> this.updateAppAuthCache(namespaceId));
            this.afterAppAuthChanged(namespaceChanged, eventType, namespaceId);
        });
    }

    /**
     * After app auth changed.
     *
     * @param changed   the changed
     * @param eventType the event type
     */
    protected void afterAppAuthChanged(final List<AppAuthData> changed, final DataEventTypeEnum eventType, final String namespaceId) {
    }

    @Override
    public void onMetaDataChanged(final List<MetaData> changed, final DataEventTypeEnum eventType) {
        if (CollectionUtils.isEmpty(changed)) {
            return;
        }
        groupByNamespace(changed, MetaData::getNamespaceId, ConfigGroupEnum.META_DATA).forEach((namespaceId, namespaceChanged) -> {
            this.refreshCache(ConfigGroupEnum.META_DATA, namespaceId, () -> this.updateMetaDataCache(namespaceId));
            this.afterMetaDataChanged(namespaceChanged, eventType, namespaceId);
        });
    }

    /**
     * After meta data changed.
     *
     * @param changed   the changed
     * @param eventType the event type
     */
    protected void afterMetaDataChanged(final List<MetaData> changed, final DataEventTypeEnum eventType, final String namespaceId) {
    }

    @Override
    public void onPluginChanged(final List<PluginData> changed, final DataEventTypeEnum eventType) {
        if (CollectionUtils.isEmpty(changed)) {
            return;
        }
        groupByNamespace(changed, PluginData::getNamespaceId, ConfigGroupEnum.PLUGIN).forEach((namespaceId, namespaceChanged) -> {
            this.refreshPluginCache(namespaceChanged, namespaceId);
            this.afterPluginChanged(namespaceChanged, eventType, namespaceId);
        });
    }

    /**
     * Refresh plugin cache for a namespace.
     *
     * @param changed     the changed plugins in the namespace
     * @param namespaceId the namespaceId
     */
    protected void refreshPluginCache(final List<PluginData> changed, final String namespaceId) {
        this.refreshCache(ConfigGroupEnum.PLUGIN, namespaceId, () -> this.updatePluginCache(namespaceId));
    }

    /**
     * After plugin changed.
     *
     * @param changed   the changed
     * @param eventType the event type
     */
    protected void afterPluginChanged(final List<PluginData> changed, final DataEventTypeEnum eventType, final String namespaceId) {
        // When AI Proxy plugin is synchronized, also refresh proxy apikey cache so it is included in the same sync cycle
        if (containsAiProxyPlugin(changed)) {
            this.refreshCache(ConfigGroupEnum.AI_PROXY_API_KEY, namespaceId, () -> this.updateAiProxyApiKeyCache(namespaceId));
        }
    }

    /**
     * Whether the changed plugins contain AI Proxy.
     *
     * @param changed the changed plugins
     * @return true when AI Proxy is present
     */
    protected boolean containsAiProxyPlugin(final List<PluginData> changed) {
        if (CollectionUtils.isEmpty(changed)) {
            return false;
        }
        return changed.stream()
                .filter(Objects::nonNull)
                .anyMatch(p -> StringUtils.equalsIgnoreCase(p.getName(), PluginEnum.AI_PROXY.getName()));
    }

    @Override
    public void onRuleChanged(final List<RuleData> changed, final DataEventTypeEnum eventType) {
        if (CollectionUtils.isEmpty(changed)) {
            return;
        }
        groupByNamespace(changed, RuleData::getNamespaceId, ConfigGroupEnum.RULE).forEach((namespaceId, namespaceChanged) -> {
            this.refreshCache(ConfigGroupEnum.RULE, namespaceId, () -> this.updateRuleCache(namespaceId));
            this.afterRuleChanged(namespaceChanged, eventType, namespaceId);
        });
    }

    /**
     * After rule changed.
     *
     * @param changed   the changed
     * @param eventType the event type
     */
    protected void afterRuleChanged(final List<RuleData> changed, final DataEventTypeEnum eventType, final String namespaceId) {
    }

    @Override
    public void onSelectorChanged(final List<SelectorData> changed, final DataEventTypeEnum eventType) {
        if (CollectionUtils.isEmpty(changed)) {
            return;
        }
        groupByNamespace(changed, SelectorData::getNamespaceId, ConfigGroupEnum.SELECTOR).forEach((namespaceId, namespaceChanged) -> {
            this.refreshCache(ConfigGroupEnum.SELECTOR, namespaceId, () -> this.updateSelectorCache(namespaceId));
            this.afterSelectorChanged(namespaceChanged, eventType, namespaceId);
        });
    }

    /**
     * invoke this method when ProxySelector was changed.
     *
     * @param changed   the changed
     * @param eventType the event type
     */
    @Override
    public void onProxySelectorChanged(final List<ProxySelectorData> changed, final DataEventTypeEnum eventType) {
        if (CollectionUtils.isEmpty(changed)) {
            return;
        }
        groupByNamespace(changed, ProxySelectorData::getNamespaceId, ConfigGroupEnum.PROXY_SELECTOR).forEach((namespaceId, namespaceChanged) -> {
            this.refreshCache(ConfigGroupEnum.PROXY_SELECTOR, namespaceId, () -> this.updateProxySelectorDataCache(namespaceId));
            this.afterProxySelectorChanged(namespaceChanged, eventType, namespaceId);
        });
    }

    /**
     * After proxySelector changed.
     *
     * @param changed   the changed
     * @param eventType the event type
     */
    protected void afterProxySelectorChanged(final List<ProxySelectorData> changed, final DataEventTypeEnum eventType, final String namespaceId) {
    }

    @Override
    public void onAiProxyApiKeyChanged(final List<ProxyApiKeyData> changed, final DataEventTypeEnum eventType) {
        if (CollectionUtils.isEmpty(changed)) {
            return;
        }
        groupByNamespace(changed, ProxyApiKeyData::getNamespaceId, ConfigGroupEnum.AI_PROXY_API_KEY).forEach((namespaceId, namespaceChanged) -> {
            this.refreshCache(ConfigGroupEnum.AI_PROXY_API_KEY, namespaceId, () -> this.updateAiProxyApiKeyCache(namespaceId));
            this.afterAiProxyApiKeyChanged(namespaceChanged, eventType, namespaceId);
        });
    }

    /**
     * After AI proxy API key changed.
     *
     * @param changed   the changed
     * @param eventType the event type
     * @param namespaceId the namespaceId
     */
    protected void afterAiProxyApiKeyChanged(final List<ProxyApiKeyData> changed, final DataEventTypeEnum eventType, final String namespaceId) {
    }

    /**
     * invoke this method when DiscoveryUpstream was changed.
     *
     * @param changed   the changed
     * @param eventType the event type
     */
    @Override
    public void onDiscoveryUpstreamChanged(final List<DiscoverySyncData> changed, final DataEventTypeEnum eventType) {
        if (CollectionUtils.isEmpty(changed)) {
            return;
        }
        groupByNamespace(changed, DiscoverySyncData::getNamespaceId, ConfigGroupEnum.DISCOVER_UPSTREAM).forEach((namespaceId, namespaceChanged) -> {
            this.refreshCache(ConfigGroupEnum.DISCOVER_UPSTREAM, namespaceId, () -> this.updateDiscoveryUpstreamDataCache(namespaceId));
            this.afterDiscoveryUpstreamDataChanged(namespaceChanged, eventType, namespaceId);
        });
    }

    private <T> Map<String, List<T>> groupByNamespace(final List<T> changed, final Function<T, String> namespaceIdGetter, final ConfigGroupEnum group) {
        Map<String, List<T>> changedByNamespace = new LinkedHashMap<>();
        for (T data : changed) {
            if (Objects.isNull(data)) {
                LOG.warn("skip null {} change while grouping namespaces", group);
                continue;
            }
            String namespaceId = StringUtils.defaultString(namespaceIdGetter.apply(data), SYS_DEFAULT_NAMESPACE_ID);
            changedByNamespace.computeIfAbsent(namespaceId, key -> new ArrayList<>()).add(data);
        }
        return changedByNamespace;
    }

    /**
     * After DiscoveryUpstreamData changed.
     *
     * @param changed   the changed
     * @param eventType the event type
     */
    protected void afterDiscoveryUpstreamDataChanged(final List<DiscoverySyncData> changed, final DataEventTypeEnum eventType, final String namespaceId) {
    }

    /**
     * After selector changed.
     *
     * @param changed   the changed
     * @param eventType the event type
     */
    protected void afterSelectorChanged(final List<SelectorData> changed, final DataEventTypeEnum eventType, final String namespaceId) {
    }

    @Override
    public final void afterPropertiesSet() {
        this.refreshLocalCache();
        this.afterInitialize();
    }

    protected abstract void afterInitialize();

    /**
     * Refresh a group for a committed change. Transport implementations may coalesce snapshot work;
     * event callbacks are still invoked once for every event and namespace.
     *
     * @param group configuration group
     * @param namespaceId namespace id
     * @param rebuild authoritative cache rebuild, without event payloads
     */
    protected void refreshCache(final ConfigGroupEnum group, final String namespaceId, final Runnable rebuild) {
        rebuild.run();
    }

    /**
     * if md5 is not the same as the original, then update local cache.
     *
     * @param group ConfigGroupEnum
     * @param load  supplier of the authoritative config data
     * @param namespaceId the namespace being rebuilt
     */
    protected void updateCache(final ConfigGroupEnum group, final Supplier<List<?>> load, final String namespaceId) {
        // Order the rebuild before reading persistence. The per-key compute only guards publication.
        final long rebuildOrder = REBUILD_ORDER.incrementAndGet();
        String json = GsonUtils.getInstance().toJson(load.get());
        String newMd5 = DigestUtils.md5Hex(json);
        String configDataCacheKey = HttpLongPollingDataChangedListener.buildCacheKey(namespaceId, group.name());
        CACHE.compute(configDataCacheKey, (key, current) -> {
            if (Objects.nonNull(current) && current.getRebuildOrder() > rebuildOrder) {
                return current;
            }
            if (Objects.nonNull(current) && newMd5.equals(current.getMd5())) {
                // Even an unchanged digest can supersede a different older read.
                current.setRebuildOrder(rebuildOrder);
                LOG.info("config cache[{}] is not changed, skip update.", group);
                return current;
            }
            long cursor = System.currentTimeMillis();
            if (group == ConfigGroupEnum.PLUGIN && Objects.nonNull(current)) {
                // HTTP gateways require a strictly newer cursor even if two releases commit within one millisecond.
                cursor = Math.max(cursor, current.getLastModifyTime() + 1);
            }
            ConfigDataCache updated = new ConfigDataCache(key, json, newMd5, cursor, namespaceId);
            updated.setRebuildOrder(rebuildOrder);
            LOG.info("update config cache[{}], old: {}, updated: {}", group, current, updated);
            return updated;
        });
    }

    /**
     * Populate local cache only if no snapshot has been published for the group and namespace yet.
     *
     * @param group       ConfigGroupEnum
     * @param data        the loaded config data
     * @param namespaceId the namespaceId
     * @param <T>         the type of class
     * @return the existing snapshot if concurrently published, otherwise the newly inserted snapshot
     */
    protected <T> ConfigDataCache putCacheIfAbsent(final ConfigGroupEnum group, final List<T> data, final String namespaceId) {
        String json = GsonUtils.getInstance().toJson(data);
        String newMd5 = DigestUtils.md5Hex(json);
        String configDataCacheKey = HttpLongPollingDataChangedListener.buildCacheKey(namespaceId, group.name());
        ConfigDataCache newVal = new ConfigDataCache(configDataCacheKey, json, newMd5, System.currentTimeMillis(), namespaceId);
        ConfigDataCache existing = CACHE.putIfAbsent(newVal.getGroup(), newVal);
        if (Objects.nonNull(existing)) {
            return existing;
        }
        LOG.info("init config cache[{}], updated: {}", group, newVal);
        return newVal;
    }

    /**
     * refresh local cache.
     */
    protected void refreshLocalCache() {
        List<NamespaceVO> namespaceList = namespaceService.listAll();
        for (NamespaceVO namespace : namespaceList) {
            this.refreshLocalCache(namespace.getNamespaceId());
        }
    }

    /**
     * Refresh local cache for one namespace.
     *
     * @param namespaceId namespace id
     */
    protected void refreshLocalCache(final String namespaceId) {
        this.updatePluginCache(namespaceId);
        this.updateAppAuthCache(namespaceId);
        this.updateRuleCache(namespaceId);
        this.updateSelectorCache(namespaceId);
        this.updateMetaDataCache(namespaceId);
        this.updateProxySelectorDataCache(namespaceId);
        this.updateDiscoveryUpstreamDataCache(namespaceId);
        this.updateAiProxyApiKeyCache(namespaceId);
    }

    /**
     * Get cached configuration for a group and namespace, loading from persistence if absent.
     *
     * @param groupKey    the group key
     * @param namespaceId the namespaceId
     * @return the cached configuration
     */
    protected ConfigDataCache getOrLoadCache(final ConfigGroupEnum groupKey, final String namespaceId) {
        String cacheKey = HttpLongPollingDataChangedListener.buildCacheKey(namespaceId, groupKey.name());
        ConfigDataCache config = CACHE.get(cacheKey);
        if (Objects.isNull(config)) {
            config = this.loadMissingGroupCache(groupKey, namespaceId);
        }
        return config;
    }

    /**
     * Load a single missing group cache from persistence without overwriting any concurrent publication.
     *
     * @param groupKey    the group key
     * @param namespaceId the namespaceId
     * @return the cached configuration
     */
    protected ConfigDataCache loadMissingGroupCache(final ConfigGroupEnum groupKey, final String namespaceId) {
        return this.putCacheIfAbsent(groupKey, listGroupData(groupKey, namespaceId), namespaceId);
    }

    /**
     * Check whether the namespace exists in persistence.
     *
     * @param namespaceId namespace id
     * @return true if the namespace exists
     */
    protected boolean isNamespaceExist(final String namespaceId) {
        return Objects.nonNull(namespaceService.findByNamespaceId(namespaceId));
    }

    /**
     * Update selector cache.
     */
    protected void updateSelectorCache(final String namespaceId) {
        this.rebuildGroup(ConfigGroupEnum.SELECTOR, namespaceId);
    }

    /**
     * Update rule cache.
     */
    protected void updateRuleCache(final String namespaceId) {
        this.rebuildGroup(ConfigGroupEnum.RULE, namespaceId);
    }

    /**
     * Update plugin cache.
     */
    protected void updatePluginCache(final String namespaceId) {
        this.rebuildGroup(ConfigGroupEnum.PLUGIN, namespaceId);
    }

    /**
     * Update app auth cache.
     */
    protected void updateAppAuthCache(final String namespaceId) {
        this.rebuildGroup(ConfigGroupEnum.APP_AUTH, namespaceId);
    }

    /**
     * Update meta data cache.
     */
    protected void updateMetaDataCache(final String namespaceId) {
        this.rebuildGroup(ConfigGroupEnum.META_DATA, namespaceId);
    }

    protected void updateProxySelectorDataCache(final String namespaceId) {
        this.rebuildGroup(ConfigGroupEnum.PROXY_SELECTOR, namespaceId);
    }

    protected void updateDiscoveryUpstreamDataCache(final String namespaceId) {
        this.rebuildGroup(ConfigGroupEnum.DISCOVER_UPSTREAM, namespaceId);
    }

    protected void updateAiProxyApiKeyCache(final String namespaceId) {
        this.rebuildGroup(ConfigGroupEnum.AI_PROXY_API_KEY, namespaceId);
    }

    private void rebuildGroup(final ConfigGroupEnum group, final String namespaceId) {
        this.updateCache(group, () -> listGroupData(group, namespaceId), namespaceId);
    }

    private List<?> listGroupData(final ConfigGroupEnum groupKey, final String namespaceId) {
        switch (groupKey) {
            case APP_AUTH:
                return appAuthService.listAllByNamespaceId(namespaceId);
            case PLUGIN:
                return namespacePluginService.listAll(namespaceId);
            case RULE:
                return ruleService.listAllByNamespaceId(namespaceId);
            case SELECTOR:
                return selectorService.listAllByNamespaceId(namespaceId);
            case META_DATA:
                return metaDataService.listAllByNamespaceId(namespaceId);
            case PROXY_SELECTOR:
                return proxySelectorService.listAllByNamespaceId(namespaceId);
            case DISCOVER_UPSTREAM:
                return discoveryUpstreamService.listAllByNamespaceId(namespaceId);
            case AI_PROXY_API_KEY:
                return aiProxyApiKeyService.listAllByNamespaceId(namespaceId);
            default:
                throw new IllegalStateException("Unexpected groupKey: " + groupKey);
        }
    }

    /**
     * Read the requested wire type and its version from one published cache entry.
     *
     * @param config authoritative cached snapshot
     * @param dataType element type to deserialize
     * @param <T> response element
     * @return configuration and source version
     */
    protected <T> ConfigData<T> buildConfigData(final ConfigDataCache config, final Class<T> dataType) {
        return new ConfigData<>(config.getMd5(), config.getLastModifyTime(), GsonUtils.getInstance().fromList(config.getJson(), dataType));
    }

}

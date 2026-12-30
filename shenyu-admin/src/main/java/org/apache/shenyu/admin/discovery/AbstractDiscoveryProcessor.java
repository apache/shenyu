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

package org.apache.shenyu.admin.discovery;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.discovery.listener.DataChangedEventListener;
import org.apache.shenyu.admin.discovery.parse.CustomDiscoveryUpstreamParser;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.model.dto.DiscoveryHandlerDTO;
import org.apache.shenyu.admin.model.dto.DiscoveryUpstreamDTO;
import org.apache.shenyu.admin.model.dto.ProxySelectorDTO;
import org.apache.shenyu.admin.model.entity.DiscoveryDO;
import org.apache.shenyu.admin.model.entity.DiscoveryUpstreamDO;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.admin.transfer.DiscoveryTransfer;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.enums.HttpSchemeEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.UUIDUtils;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.registry.core.ShenyuInstanceRegisterRepositoryFactory;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.context.ApplicationEventPublisherAware;

import java.net.URI;
import java.sql.Timestamp;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Properties;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.stream.Collectors;

public abstract class AbstractDiscoveryProcessor implements DiscoveryProcessor, ApplicationEventPublisherAware {

    protected static final String DEFAULT_LISTENER_NODE = "/shenyu/discovery";

    protected static final Logger LOG = LoggerFactory.getLogger(DefaultDiscoveryProcessor.class);

    private final Map<String, ShenyuInstanceRegisterRepository> discoveryServiceCache;

    private final Map<String, Set<String>> dataChangedEventListenerCache;

    private final Map<String, DataChangedEventListener> dataChangedEventListenerMap = new ConcurrentHashMap<>();

    private ApplicationEventPublisher eventPublisher;

    private final DiscoveryUpstreamMapper discoveryUpstreamMapper;

    private final RegistrationFencingGuard registrationFencingGuard;

    /**
     * DefaultDiscoveryProcessor.
     *
     * @param discoveryUpstreamMapper discoveryUpstreamMapper
     */
    public AbstractDiscoveryProcessor(final DiscoveryUpstreamMapper discoveryUpstreamMapper) {
        this(discoveryUpstreamMapper, null);
    }

    /**
     * Create a discovery processor with the shared selector write guard.
     *
     * @param discoveryUpstreamMapper discovery upstream mapper
     * @param registrationFencingGuard selector write guard
     */
    public AbstractDiscoveryProcessor(final DiscoveryUpstreamMapper discoveryUpstreamMapper,
                                      final RegistrationFencingGuard registrationFencingGuard) {
        this.discoveryUpstreamMapper = discoveryUpstreamMapper;
        this.registrationFencingGuard = registrationFencingGuard;
        this.discoveryServiceCache = new ConcurrentHashMap<>();
        this.dataChangedEventListenerCache = new ConcurrentHashMap<>();
    }

    /**
     * Initialize a client before making it visible to other operations.
     *
     * @param discoveryDO persisted discovery configuration
     * @return initialized client
     */
    protected ShenyuInstanceRegisterRepository initializeRepository(final DiscoveryDO discoveryDO) {
        String type = discoveryDO.getDiscoveryType();
        String props = discoveryDO.getProps();
        Properties properties = Optional.ofNullable(GsonUtils.getGson().fromJson(props, Properties.class)).orElseGet(Properties::new);
        // fetchAll deletes the upstreams of the instances that a read does not return
        properties.setProperty(RegisterConfig.FAIL_ON_INCOMPLETE_READ, Boolean.TRUE.toString());
        RegisterConfig discoveryConfig = new RegisterConfig();
        discoveryConfig.setRegisterType(type);
        discoveryConfig.setProps(properties);
        discoveryConfig.setServerLists(discoveryDO.getServerList());
        ShenyuInstanceRegisterRepository discoveryService = ShenyuInstanceRegisterRepositoryFactory.loadRepository(type);
        try {
            discoveryService.init(discoveryConfig);
        } catch (RuntimeException ex) {
            if (!discoveryServiceCache.containsValue(discoveryService)) {
                try {
                    discoveryService.close();
                } catch (RuntimeException closeFailure) {
                    ex.addSuppressed(closeFailure);
                }
            }
            throw ex;
        }
        return discoveryService;
    }

    /**
     * Install the initialized client for the current owner.
     *
     * @param discoveryId discovery id
     * @param repository registry client
     */
    protected void cacheRepository(final String discoveryId, final ShenyuInstanceRegisterRepository repository) {
        discoveryServiceCache.put(discoveryId, repository);
        dataChangedEventListenerCache.put(discoveryId, new HashSet<>());
    }

    /**
     * Detach all local registrations without deleting persisted selectors.
     *
     * @return clients to retire after in-flight provider calls finish
     */
    protected Set<ShenyuInstanceRegisterRepository> detachRepositories() {
        final Set<ShenyuInstanceRegisterRepository> repositories = new HashSet<>(discoveryServiceCache.values());
        discoveryServiceCache.clear();
        dataChangedEventListenerCache.clear();
        dataChangedEventListenerMap.clear();
        return repositories;
    }

    /**
     * Count locally registered service watches.
     *
     * @return watch count
     */
    public int watchCount() {
        return dataChangedEventListenerMap.size();
    }

    /**
     * Retire the callback for an unregistered service.
     *
     * @param discoveryId discovery id
     * @param key service key
     */
    protected void removeChangedEventListener(final String discoveryId, final String key) {
        dataChangedEventListenerMap.remove(discoveryId + Constants.COLONS + key);
    }

    /**
     * Detach the client only if this is its last binding.
     *
     * @param discoveryId discovery id
     * @return unshared client to close, if any
     */
    protected ShenyuInstanceRegisterRepository detachRepository(final String discoveryId) {
        ShenyuInstanceRegisterRepository repository = discoveryServiceCache.remove(discoveryId);
        return Objects.nonNull(repository) && !discoveryServiceCache.containsValue(repository) ? repository : null;
    }

    /**
     * Forget the key even if the client was already removed.
     *
     * @param discoveryId discovery id
     * @param key watched service
     * @return whether this discovery has a selector cache
     */
    protected boolean removeWatchKey(final String discoveryId, final String key) {
        removeChangedEventListener(discoveryId, key);
        Set<String> keys = dataChangedEventListenerCache.get(discoveryId);
        if (Objects.isNull(keys)) {
            return false;
        }
        keys.remove(key);
        if (keys.isEmpty()) {
            dataChangedEventListenerCache.remove(discoveryId);
        }
        return true;
    }

    @Override
    public void removeSelectorUpstream(final ProxySelectorDTO proxySelectorDTO) {
        DiscoverySyncData discoverySyncData = new DiscoverySyncData();
        discoverySyncData.setPluginName(proxySelectorDTO.getPluginName());
        discoverySyncData.setSelectorId(proxySelectorDTO.getId());
        discoverySyncData.setSelectorName(proxySelectorDTO.getName());
        discoverySyncData.setNamespaceId(proxySelectorDTO.getNamespaceId());
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.DISCOVER_UPSTREAM, DataEventTypeEnum.DELETE, Collections.singletonList(discoverySyncData));
        eventPublisher.publishEvent(dataChangedEvent);
    }

    @Override
    public void changeUpstream(final ProxySelectorDTO proxySelectorDTO, final List<DiscoveryUpstreamDTO> upstreamDTOS) {
        DiscoverySyncData discoverySyncData = new DiscoverySyncData();
        discoverySyncData.setPluginName(proxySelectorDTO.getPluginName());
        discoverySyncData.setSelectorId(proxySelectorDTO.getId());
        discoverySyncData.setSelectorName(proxySelectorDTO.getName());
        discoverySyncData.setNamespaceId(proxySelectorDTO.getNamespaceId());
        List<DiscoveryUpstreamData> upstreamDataList = upstreamDTOS.stream().map(DiscoveryTransfer.INSTANCE::mapToData).collect(Collectors.toList());
        discoverySyncData.setUpstreamDataList(upstreamDataList);
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.DISCOVER_UPSTREAM, DataEventTypeEnum.UPDATE, Collections.singletonList(discoverySyncData));
        eventPublisher.publishEvent(dataChangedEvent);
    }

    @Override
    public void fetchAll(final DiscoveryHandlerDTO discoveryHandlerDTO, final ProxySelectorDTO proxySelectorDTO) {
        if (Objects.nonNull(registrationFencingGuard)) {
            registrationFencingGuard.assertSelectorWriteAllowed(proxySelectorDTO.getId());
        }
        refreshUpstreams(discoveryHandlerDTO, proxySelectorDTO);
    }

    /**
     * Read and reconcile a selector after checking its write guard.
     *
     * @param discoveryHandlerDTO discovery binding
     * @param proxySelectorDTO selector
     */
    protected abstract void refreshUpstreams(DiscoveryHandlerDTO discoveryHandlerDTO, ProxySelectorDTO proxySelectorDTO);

    /**
     * Reconcile a completed registry read while the caller still owns the client.
     *
     * @param discoveryHandlerDTO discovery binding
     * @param proxySelectorDTO selector
     * @param instanceEntities complete registry snapshot
     */
    protected void reconcileUpstreams(final DiscoveryHandlerDTO discoveryHandlerDTO, final ProxySelectorDTO proxySelectorDTO,
                                      final List<InstanceEntity> instanceEntities) {
        List<DiscoveryUpstreamData> discoveryUpstreamDataList = instanceEntities.stream().map(instanceEntity -> {
            final DiscoveryUpstreamData discoveryUpstreamData = new DiscoveryUpstreamData();
            String uri = String.format("%s:%s", instanceEntity.getHost(), instanceEntity.getPort());
            discoveryUpstreamData.setUrl(uri);
            discoveryUpstreamData.setWeight(instanceEntity.getWeight());
            discoveryUpstreamData.setStatus(instanceEntity.getStatus());
            discoveryUpstreamData.setProtocol(resolveProtocol(instanceEntity));
            if (Objects.isNull(discoveryUpstreamData.getNamespaceId())) {
                discoveryUpstreamData.setNamespaceId(proxySelectorDTO.getNamespaceId());
            }
            discoveryUpstreamData.setDiscoveryHandlerId(proxySelectorDTO.getId());
            return discoveryUpstreamData;
        }).collect(Collectors.toList());
        Set<String> urlList = discoveryUpstreamDataList.stream().map(DiscoveryUpstreamData::getUrl).collect(Collectors.toSet());
        List<DiscoveryUpstreamDO> discoveryUpstreamDOS = discoveryUpstreamMapper.selectByDiscoveryHandlerId(discoveryHandlerDTO.getId());
        Set<String> dbUrlList = discoveryUpstreamDOS.stream().map(DiscoveryUpstreamDO::getUpstreamUrl).collect(Collectors.toSet());
        List<String> deleteIds = discoveryUpstreamDOS.stream()
                .filter(upstream -> !urlList.contains(upstream.getUpstreamUrl()))
                .map(DiscoveryUpstreamDO::getId).toList();
        if (!deleteIds.isEmpty()) {
            discoveryUpstreamMapper.deleteByIds(deleteIds);
        }
        for (DiscoveryUpstreamData currDiscoveryUpstreamDate : discoveryUpstreamDataList) {
            if (!dbUrlList.contains(currDiscoveryUpstreamDate.getUrl())) {
                DiscoveryUpstreamDO discoveryUpstreamDO = DiscoveryTransfer.INSTANCE.mapToDo(currDiscoveryUpstreamDate);
                discoveryUpstreamDO.setId(UUIDUtils.getInstance().generateShortUuid());
                discoveryUpstreamDO.setDiscoveryHandlerId(discoveryHandlerDTO.getId());
                discoveryUpstreamDO.setDateCreated(new Timestamp(System.currentTimeMillis()));
                discoveryUpstreamDO.setDateUpdated(new Timestamp(System.currentTimeMillis()));
                discoveryUpstreamMapper.insert(discoveryUpstreamDO);
            }
        }
        publishPersistedUpstreams(discoveryHandlerDTO, proxySelectorDTO);
    }

    private String resolveProtocol(final InstanceEntity instanceEntity) {
        URI uri = instanceEntity.getUri();
        return Objects.nonNull(uri) && HttpSchemeEnum.HTTPS.getScheme().equalsIgnoreCase(uri.getScheme()) ? "https://" : "http://";
    }

    /**
     * Publish the last known snapshot, including when a registry read failed.
     *
     * @param discoveryHandlerDTO discovery binding
     * @param proxySelectorDTO selector
     */
    protected void publishPersistedUpstreams(final DiscoveryHandlerDTO discoveryHandlerDTO, final ProxySelectorDTO proxySelectorDTO) {
        // Publish persisted configuration instead of registry defaults for existing upstreams.
        List<DiscoveryUpstreamData> persistedUpstreamDataList = discoveryUpstreamMapper.selectByDiscoveryHandlerId(discoveryHandlerDTO.getId()).stream()
                .map(upstream -> {
                    DiscoveryUpstreamData data = DiscoveryTransfer.INSTANCE.mapToData(upstream);
                    data.setNamespaceId(upstream.getNamespaceId());
                    return data;
                }).collect(Collectors.toList());
        DiscoverySyncData discoverySyncData = new DiscoverySyncData();
        discoverySyncData.setSelectorId(proxySelectorDTO.getId());
        discoverySyncData.setSelectorName(proxySelectorDTO.getName());
        discoverySyncData.setPluginName(proxySelectorDTO.getPluginName());
        discoverySyncData.setUpstreamDataList(persistedUpstreamDataList);
        discoverySyncData.setNamespaceId(proxySelectorDTO.getNamespaceId());
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.DISCOVER_UPSTREAM, DataEventTypeEnum.UPDATE, Collections.singletonList(discoverySyncData));
        eventPublisher.publishEvent(dataChangedEvent);
    }

    /**
     * buildProxySelectorKey.
     *
     * @param listenerNode listenerNode
     * @return key
     */
    protected String buildProxySelectorKey(final String listenerNode) {
        return StringUtils.isNotBlank(listenerNode) ? listenerNode : DEFAULT_LISTENER_NODE;
    }

    /**
     * getDiscoveryDataChangedEventListener.
     *
     * @param discoveryHandlerDTO discoveryHandlerDTO
     * @param proxySelectorDTO    proxySelectorDTO
     * @return DataChangedEventListener
     */
    public DataChangedEventListener getDiscoveryDataChangedEventListener(final DiscoveryHandlerDTO discoveryHandlerDTO,
                                                                         final ProxySelectorDTO proxySelectorDTO) {
        final Map<String, String> customMap = GsonUtils.getInstance().toObjectMap(discoveryHandlerDTO.getHandler(), String.class);
        DiscoverySyncData discoverySyncData = new DiscoverySyncData();
        discoverySyncData.setPluginName(proxySelectorDTO.getPluginName());
        discoverySyncData.setSelectorName(proxySelectorDTO.getName());
        discoverySyncData.setSelectorId(proxySelectorDTO.getId());
        discoverySyncData.setNamespaceId(proxySelectorDTO.getNamespaceId());
        discoverySyncData.setDiscoveryHandlerId(discoveryHandlerDTO.getId());
        return new DiscoveryDataChangedEventSyncListener(eventPublisher, discoveryUpstreamMapper,
                new CustomDiscoveryUpstreamParser(customMap), discoverySyncData, discoveryHandlerDTO.getDiscoveryId(), registrationFencingGuard);
    }

    /**
     * addDiscoverySyncDataListener.
     *
     * @param discoveryHandlerDTO discoveryHandlerDTO
     * @param proxySelectorDTO proxySelectorDTO
     */
    public void addDiscoverySyncDataListener(final DiscoveryHandlerDTO discoveryHandlerDTO, final ProxySelectorDTO proxySelectorDTO) {
        final DataChangedEventListener changedEventListener = this.getChangedEventListener(discoveryHandlerDTO.getDiscoveryId(), buildProxySelectorKey(discoveryHandlerDTO.getListenerNode()));
        if (Objects.nonNull(changedEventListener)) {
            DiscoverySyncData discoverySyncData = new DiscoverySyncData();
            discoverySyncData.setPluginName(proxySelectorDTO.getPluginName());
            discoverySyncData.setSelectorName(proxySelectorDTO.getName());
            discoverySyncData.setSelectorId(proxySelectorDTO.getId());
            discoverySyncData.setNamespaceId(proxySelectorDTO.getNamespaceId());
            discoverySyncData.setDiscoveryHandlerId(discoveryHandlerDTO.getId());
            changedEventListener.addListener(discoverySyncData);
        }
    }

    @Override
    public void setApplicationEventPublisher(final ApplicationEventPublisher eventPublisher) {
        this.eventPublisher = eventPublisher;
    }

    /**
     * getShenyuDiscoveryService.
     *
     * @param discoveryId discoveryId
     * @return ShenyuDiscoveryService
     */
    public ShenyuInstanceRegisterRepository getShenyuDiscoveryService(final String discoveryId) {
        return discoveryServiceCache.get(discoveryId);
    }

    /**
     * getCacheKey.
     *
     * @param discoveryId discoveryId
     * @return set
     */
    public Set<String> getCacheKey(final String discoveryId) {
        // computeIfAbsent keeps re-registration safe after removeProxySelector dropped an emptied set
        return dataChangedEventListenerCache.computeIfAbsent(discoveryId, k -> new HashSet<>());
    }

    /**
     * addChangedEventListener.
     *
     * @param discoveryId discoveryId
     * @param key watched service key
     * @param dataChangedEventListener dataChangedEventListener
     */
    public void addChangedEventListener(final String discoveryId, final String key, final DataChangedEventListener dataChangedEventListener) {
        this.dataChangedEventListenerMap.put(discoveryId + Constants.COLONS + key, dataChangedEventListener);
    }

    /**
     * getChangedEventListener.
     *
     * @param discoveryId discoveryId
     * @param key watched service key
     * @return {@link DataChangedEventListener}
     */
    public DataChangedEventListener getChangedEventListener(final String discoveryId, final String key) {
        return this.dataChangedEventListenerMap.get(discoveryId + Constants.COLONS + key);
    }

    /**
     * publishEvent.
     *
     * @param dataChangedEvent dataChangedEvent
     */
    public void publishEvent(final DataChangedEvent dataChangedEvent) {
        this.eventPublisher.publishEvent(dataChangedEvent);
    }

}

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
import org.apache.shenyu.admin.discovery.listener.DiscoveryDataChangedEvent;
import org.apache.shenyu.admin.discovery.parse.CustomDiscoveryUpstreamParser;
import org.apache.shenyu.admin.exception.ShenyuAdminException;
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
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.UUIDUtils;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.config.RegisterConfig;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.registry.api.event.ChangedEventListener;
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
import java.util.concurrent.locks.ReadWriteLock;
import java.util.concurrent.locks.ReentrantReadWriteLock;
import java.util.stream.Collectors;

public abstract class AbstractDiscoveryProcessor implements DiscoveryProcessor, ApplicationEventPublisherAware {

    protected static final String DEFAULT_LISTENER_NODE = "/shenyu/discovery";

    protected static final Logger LOG = LoggerFactory.getLogger(DefaultDiscoveryProcessor.class);

    private final Map<String, ShenyuInstanceRegisterRepository> discoveryServiceCache;

    private final Map<String, Set<String>> dataChangedEventListenerCache;

    private final Map<String, DataChangedEventListener> dataChangedEventListenerMap = new ConcurrentHashMap<>();

    /**
     * The demotion of the owner of the watches is serialized against the callbacks that are
     * still running, so that a callback of a retired term cannot write the database.
     */
    private final ReadWriteLock lifecycle = new ReentrantReadWriteLock();

    /**
     * Whether this processor owns the watches of its discoveries. A processor that does not
     * own them must not register a watch nor deliver an event.
     */
    private volatile boolean active;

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
        this(discoveryUpstreamMapper, registrationFencingGuard, true);
    }

    /**
     * Create a discovery processor with the shared selector write guard.
     *
     * @param discoveryUpstreamMapper discovery upstream mapper
     * @param registrationFencingGuard selector write guard
     * @param active whether the processor owns its watches from the beginning
     */
    protected AbstractDiscoveryProcessor(final DiscoveryUpstreamMapper discoveryUpstreamMapper,
                                          final RegistrationFencingGuard registrationFencingGuard,
                                          final boolean active) {
        this.discoveryUpstreamMapper = discoveryUpstreamMapper;
        this.registrationFencingGuard = registrationFencingGuard;
        this.active = active;
        this.discoveryServiceCache = new ConcurrentHashMap<>();
        this.dataChangedEventListenerCache = new ConcurrentHashMap<>();
    }

    /**
     * Acquire ownership once per standalone start or master term.
     *
     * @return whether this owner needs to restore its bindings
     */
    public synchronized boolean start() {
        if (active) {
            return false;
        }
        active = true;
        return true;
    }

    /**
     * Stop accepting new registrations and retire the current watches.
     */
    public synchronized void stop() {
        active = false;
        lifecycle.writeLock().lock();
        try {
            closeRepositories();
        } finally {
            lifecycle.writeLock().unlock();
        }
    }

    /**
     * Whether this processor currently owns the watches of its discoveries.
     *
     * @return whether the processor is active
     */
    protected boolean isActive() {
        return active;
    }

    @Override
    public synchronized void createDiscovery(final DiscoveryDO discoveryDO) {
        if (!active) {
            return;
        }
        if (discoveryServiceCache.containsKey(discoveryDO.getId())) {
            LOG.info("shenyu DiscoveryProcessor {} discovery has been init", discoveryDO.getId());
            return;
        }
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
        discoveryServiceCache.put(discoveryDO.getId(), discoveryService);
        dataChangedEventListenerCache.put(discoveryDO.getId(), new HashSet<>());
    }

    @Override
    public void setRecoveryListener(final String discoveryId, final Runnable listener) {
        ShenyuInstanceRegisterRepository repository = discoveryServiceCache.get(discoveryId);
        if (Objects.nonNull(repository)) {
            repository.setRecoveryListener(listener);
        }
    }

    /**
     * Retire all local registrations without deleting persisted selectors.
     */
    protected void closeRepositories() {
        final Set<ShenyuInstanceRegisterRepository> repositories = new HashSet<>(discoveryServiceCache.values());
        discoveryServiceCache.clear();
        dataChangedEventListenerCache.clear();
        dataChangedEventListenerMap.clear();
        for (ShenyuInstanceRegisterRepository repository : repositories) {
            try {
                repository.close();
            } catch (RuntimeException ex) {
                LOG.warn("Failed to close discovery repository", ex);
            }
        }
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
     * removeDiscovery by ShenyuDiscoveryService#shutdown .
     *
     * @param discoveryDO discoveryDO
     */
    @Override
    public synchronized void removeDiscovery(final DiscoveryDO discoveryDO) {
        getCacheKey(discoveryDO.getId()).forEach(key -> removeChangedEventListener(discoveryDO.getId(), key));
        ShenyuInstanceRegisterRepository shenyuDiscoveryService = discoveryServiceCache.remove(discoveryDO.getId());
        if (Objects.isNull(shenyuDiscoveryService)) {
            return;
        }
        if (discoveryServiceCache.values().stream().noneMatch(p -> p.equals(shenyuDiscoveryService))) {
            shenyuDiscoveryService.close();
            LOG.info("shenyu discovery shutdown [{}] discovery", discoveryDO.getDiscoveryName());
        }
    }

    /**
     * removeProxySelector.
     *
     * @param proxySelectorDTO proxySelectorDTO
     */
    @Override
    public synchronized void removeProxySelector(final DiscoveryHandlerDTO discoveryHandlerDTO, final ProxySelectorDTO proxySelectorDTO) {
        removeChangedEventListener(discoveryHandlerDTO.getDiscoveryId(), buildProxySelectorKey(discoveryHandlerDTO.getListenerNode()));
        ShenyuInstanceRegisterRepository shenyuDiscoveryService = discoveryServiceCache.get(discoveryHandlerDTO.getDiscoveryId());
        String key = buildProxySelectorKey(discoveryHandlerDTO.getListenerNode());
        Optional.ofNullable(dataChangedEventListenerCache.get(discoveryHandlerDTO.getDiscoveryId())).ifPresent(cacheKey -> {
            cacheKey.remove(key);
            if (cacheKey.isEmpty()) {
                // converge the map instead of leaving an empty tombstone set behind forever
                dataChangedEventListenerCache.remove(discoveryHandlerDTO.getDiscoveryId());
            }
            // removeDiscovery drops the service entry but leaves the listener-cache key behind;
            // with the service already closed there is nothing to unwatch, but the delete event must still fire
            Optional.ofNullable(shenyuDiscoveryService).ifPresent(service -> service.unWatchInstances(key));
            DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.PROXY_SELECTOR, DataEventTypeEnum.DELETE,
                    Collections.singletonList(DiscoveryTransfer.INSTANCE.mapToData(proxySelectorDTO)));
            eventPublisher.publishEvent(dataChangedEvent);
        });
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
    protected void refreshUpstreams(final DiscoveryHandlerDTO discoveryHandlerDTO, final ProxySelectorDTO proxySelectorDTO) {
        whileActive(() -> refreshUpstreamsInternal(discoveryHandlerDTO, proxySelectorDTO));
    }

    private void refreshUpstreamsInternal(final DiscoveryHandlerDTO discoveryHandlerDTO, final ProxySelectorDTO proxySelectorDTO) {
        String discoveryId = discoveryHandlerDTO.getDiscoveryId();
        if (discoveryServiceCache.containsKey(discoveryId)) {
            ShenyuInstanceRegisterRepository shenyuDiscoveryService = discoveryServiceCache.get(discoveryId);
            final String key = buildProxySelectorKey(discoveryHandlerDTO.getListenerNode());
            final List<InstanceEntity> instanceEntities;
            try {
                instanceEntities = shenyuDiscoveryService.selectInstances(key);
            } catch (ShenyuException e) {
                LOG.error("shenyu discovery {} failed to read the instances of selector {}, keep the persisted upstreams",
                        discoveryId, proxySelectorDTO.getId(), e);
                publishPersistedUpstreams(discoveryHandlerDTO, proxySelectorDTO);
                return;
            }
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
    }

    private String resolveProtocol(final InstanceEntity instanceEntity) {
        URI uri = instanceEntity.getUri();
        return Objects.nonNull(uri) && HttpSchemeEnum.HTTPS.getScheme().equalsIgnoreCase(uri.getScheme()) ? "https://" : "http://";
    }

    private void publishPersistedUpstreams(final DiscoveryHandlerDTO discoveryHandlerDTO, final ProxySelectorDTO proxySelectorDTO) {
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

    @Override
    public synchronized void createProxySelector(final DiscoveryHandlerDTO discoveryHandlerDTO, final ProxySelectorDTO proxySelectorDTO) {
        if (!active) {
            return;
        }
        if (subscribeSelector(discoveryHandlerDTO, proxySelectorDTO)) {
            publishProxySelectorCreated(proxySelectorDTO);
        }
    }

    /**
     * Subscribe a selector to the registry and bind its callback.
     *
     * <p>The callback is registered before the watch is started, because a registry may
     * deliver the instances it already knows synchronously inside the watch call. If the
     * watch fails, the registration is rolled back, so that a failed subscription leaves
     * no callback behind.</p>
     *
     * @param discoveryHandlerDTO discovery binding
     * @param proxySelectorDTO selector
     * @return whether a new subscription was started
     */
    protected synchronized boolean subscribeSelector(final DiscoveryHandlerDTO discoveryHandlerDTO, final ProxySelectorDTO proxySelectorDTO) {
        final ShenyuInstanceRegisterRepository repository = getShenyuDiscoveryService(discoveryHandlerDTO.getDiscoveryId());
        final String key = buildProxySelectorKey(discoveryHandlerDTO.getListenerNode());
        if (Objects.isNull(repository)) {
            throw new ShenyuAdminException(String.format("before start ProxySelector you need init DiscoveryId=%s", discoveryHandlerDTO.getDiscoveryId()));
        }
        final Set<String> cacheKey = getCacheKey(discoveryHandlerDTO.getDiscoveryId());
        if (cacheKey.contains(key)) {
            LOG.info("shenyu discovery has watcher key = {}", key);
            addDiscoverySyncDataListener(discoveryHandlerDTO, proxySelectorDTO);
            return false;
        }
        LOG.info("shenyu discovery id {} watch key = {}", discoveryHandlerDTO.getId(), key);
        final DataChangedEventListener listener = getDiscoveryDataChangedEventListener(discoveryHandlerDTO, proxySelectorDTO);
        final String discoveryId = discoveryHandlerDTO.getDiscoveryId();
        addChangedEventListener(discoveryId, key, listener);
        try {
            repository.watchInstances(key, (selectKey, value, event) ->
                    onEvent(discoveryId, key, listener, new DiscoveryDataChangedEvent(selectKey, value, toDiscoveryEvent(event))));
        } catch (RuntimeException ex) {
            removeChangedEventListener(discoveryId, key);
            throw ex;
        }
        cacheKey.add(key);
        return true;
    }

    /**
     * Publish the creation of a selector that started a new subscription.
     *
     * @param proxySelectorDTO selector
     */
    protected void publishProxySelectorCreated(final ProxySelectorDTO proxySelectorDTO) {
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.PROXY_SELECTOR, DataEventTypeEnum.CREATE,
                Collections.singletonList(DiscoveryTransfer.INSTANCE.mapToData(proxySelectorDTO)));
        publishEvent(dataChangedEvent);
    }

    /**
     * Deliver an event of the registry to the selector that owns it.
     *
     * <p>The callback of a retired subscription is dropped, so that a registry that
     * still calls the callback of a demoted term cannot change the configuration.</p>
     *
     * @param discoveryId discovery id
     * @param key watched service key
     * @param listener the callback of the subscription
     * @param event the event of the registry
     */
    private void onEvent(final String discoveryId, final String key, final DataChangedEventListener listener,
                         final DiscoveryDataChangedEvent event) {
        whileActive(() -> {
            if (getChangedEventListener(discoveryId, key) == listener) {
                listener.onChange(event);
            }
        });
    }

    /**
     * Run an action while this processor owns its watches.
     *
     * <p>The demotion of the owner waits for the running actions, so that a callback of
     * a retired term cannot write the database after the demotion.</p>
     *
     * @param action the action to run
     */
    protected void whileActive(final Runnable action) {
        lifecycle.readLock().lock();
        try {
            if (active) {
                action.run();
            }
        } finally {
            lifecycle.readLock().unlock();
        }
    }

    private DiscoveryDataChangedEvent.Event toDiscoveryEvent(final ChangedEventListener.Event event) {
        return switch (event) {
            case ADDED -> DiscoveryDataChangedEvent.Event.ADDED;
            case UPDATED -> DiscoveryDataChangedEvent.Event.UPDATED;
            case DELETED -> DiscoveryDataChangedEvent.Event.DELETED;
            default -> DiscoveryDataChangedEvent.Event.IGNORED;
        };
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

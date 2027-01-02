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

import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.discovery.listener.DataChangedEventListener;
import org.apache.shenyu.admin.discovery.listener.DiscoveryDataChangedEvent;
import org.apache.shenyu.admin.discovery.parse.KeyValueParser;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.model.entity.DiscoveryUpstreamDO;
import org.apache.shenyu.admin.model.enums.EventTypeEnum;
import org.apache.shenyu.admin.model.event.discovery.DiscoveryStreamUpdatedEvent;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.admin.transfer.DiscoveryTransfer;
import org.apache.shenyu.common.dto.DiscoverySyncData;
import org.apache.shenyu.common.dto.DiscoveryUpstreamData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.utils.UUIDUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.dao.DuplicateKeyException;
import org.springframework.transaction.annotation.Transactional;
import org.springframework.transaction.support.TransactionSynchronization;
import org.springframework.transaction.support.TransactionSynchronizationManager;

import java.sql.Timestamp;
import java.util.Collections;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.CopyOnWriteArrayList;
import java.util.stream.Collectors;

/**
 * DiscoveryHandler.
 */
public class DiscoveryDataChangedEventSyncListener implements DataChangedEventListener {

    private static final Logger LOG = LoggerFactory.getLogger(DiscoveryDataChangedEventSyncListener.class);

    private final KeyValueParser keyValueParser;

    private final ApplicationEventPublisher eventPublisher;

    private final DiscoveryUpstreamMapper discoveryUpstreamMapper;

    private final List<DiscoverySyncData> discoverySyncDataList;

    /**
     * The values of the instances that the watch reports at the moment, by url.
     */
    private final Map<String, String> watchedValues = new ConcurrentHashMap<>();

    private final String discoveryId;

    private final RegistrationFencingGuard registrationFencingGuard;

    public DiscoveryDataChangedEventSyncListener(final ApplicationEventPublisher eventPublisher,
                                                 final DiscoveryUpstreamMapper discoveryUpstreamMapper,
                                                 final KeyValueParser keyValueParser,
                                                 final DiscoverySyncData contextInfo,
                                                 final String discoveryId) {
        this(eventPublisher, discoveryUpstreamMapper, keyValueParser, contextInfo, discoveryId, null);
    }

    /**
     * Create a provider listener with a selector write guard.
     *
     * @param eventPublisher event publisher
     * @param discoveryUpstreamMapper discovery upstream mapper
     * @param keyValueParser provider value parser
     * @param contextInfo listener context
     * @param discoveryId discovery id
     * @param registrationFencingGuard selector write guard
     */
    public DiscoveryDataChangedEventSyncListener(final ApplicationEventPublisher eventPublisher,
                                                 final DiscoveryUpstreamMapper discoveryUpstreamMapper,
                                                 final KeyValueParser keyValueParser,
                                                 final DiscoverySyncData contextInfo,
                                                 final String discoveryId,
                                                 final RegistrationFencingGuard registrationFencingGuard) {
        this.discoverySyncDataList = new CopyOnWriteArrayList<>();
        this.eventPublisher = eventPublisher;
        this.keyValueParser = keyValueParser;
        this.discoveryId = discoveryId;
        this.discoveryUpstreamMapper = discoveryUpstreamMapper;
        this.registrationFencingGuard = registrationFencingGuard;
        discoverySyncDataList.add(contextInfo);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public synchronized void onChange(final DiscoveryDataChangedEvent event) {
        DiscoveryDataChangedEvent.Event currentEvent = event.getEvent();
        if (DiscoveryDataChangedEvent.Event.IGNORED.equals(currentEvent)) {
            return;
        }
        rememberValue(event);
        discoverySyncDataList.forEach(discoverySyncData -> {
            LOG.info("DiscoveryDataChangedEventSyncListener watch discoveryId {} discoveryHandlerId {} selectorId {} event {}", discoveryId,
                    discoverySyncData.getDiscoveryHandlerId(),
                    discoverySyncData.getSelectorId(), event);
            syncData0(event, discoverySyncData, currentEvent);
        });
    }

    private void rememberValue(final DiscoveryDataChangedEvent event) {
        keyValueParser.parseValue(event.getValue()).stream().map(DiscoveryUpstreamData::getUrl).filter(Objects::nonNull).forEach(url -> {
            if (DiscoveryDataChangedEvent.Event.DELETED.equals(event.getEvent())) {
                watchedValues.remove(url);
            } else {
                watchedValues.put(url, event.getValue());
            }
        });
    }

    private void syncData0(final DiscoveryDataChangedEvent event, final DiscoverySyncData discoverySyncData, final DiscoveryDataChangedEvent.Event currentEvent) {
        final DiscoverySyncData syncData = buildProxySelectorData(discoverySyncData, event.getValue());
        assertWriteAllowed(syncData.getSelectorId());
        final List<DiscoveryUpstreamData> upstreamDataList = syncData.getUpstreamDataList();
        if (CollectionUtils.isEmpty(upstreamDataList)) {
            LOG.warn("Discover EventSync proxySelectorData discoveryUpstreamList is empty syncData {}", syncData);
            return;
        }
        final String discoveryHandlerId = discoverySyncData.getDiscoveryHandlerId();
        storeUpstreams(currentEvent, upstreamDataList, discoveryHandlerId);
        // Registry events contain individual instances, but gateways consume a complete snapshot.
        publishSnapshot(syncData, discoveryHandlerId);
    }

    private void assertWriteAllowed(final String selectorId) {
        if (Objects.nonNull(registrationFencingGuard)) {
            registrationFencingGuard.assertSelectorWriteAllowed(selectorId);
        }
    }

    private void storeUpstreams(final DiscoveryDataChangedEvent.Event currentEvent, final List<DiscoveryUpstreamData> upstreamDataList, final String discoveryHandlerId) {
        switch (currentEvent) {
            case ADDED:
                upstreamDataList.forEach(d -> {
                    try {
                        DiscoveryUpstreamDO discoveryUpstreamDO = discoveryUpstreamMapper.selectByDiscoveryHandlerIdAndUrl(discoveryHandlerId, d.getUrl());
                        if (Objects.isNull(discoveryUpstreamDO)) {
                            d.setId(UUIDUtils.getInstance().generateShortUuid());
                            d.setDateCreated(new Timestamp(System.currentTimeMillis()));
                            d.setDateUpdated(new Timestamp(System.currentTimeMillis()));
                            discoveryUpstreamMapper.insert(DiscoveryTransfer.INSTANCE.mapToDo(d));
                            LOG.info("[DiscoveryDataChangedEventSyncListener] ADDED Upstream {}", d.getUrl());
                        }
                    } catch (DuplicateKeyException ex) {
                        LOG.info("[DiscoveryDataChangedEventSyncListener]  Upstream {} exist", d.getUrl());
                    }
                });
                break;
            case UPDATED:
                upstreamDataList.stream().map(DiscoveryTransfer.INSTANCE::mapToDo).forEach(discoveryUpstreamDO -> {
                    discoveryUpstreamDO.setDiscoveryHandlerId(discoveryHandlerId);
                    discoveryUpstreamDO.setDateUpdated(new Timestamp(System.currentTimeMillis()));
                    int effect = discoveryUpstreamMapper.updateDiscoveryHandlerIdAndUrl(discoveryUpstreamDO);
                    LOG.info("[DiscoveryDataChangedEventSyncListener] UPDATE Upstream {}, effect = {} ", discoveryUpstreamDO.getUpstreamUrl(), effect);
                });
                break;
            case DELETED:
                if (CollectionUtils.isNotEmpty(upstreamDataList)) {
                    upstreamDataList.forEach(up -> {
                        discoveryUpstreamMapper.deleteByUrl(discoveryHandlerId, up.getUrl());
                        LOG.info("[DiscoveryDataChangedEventSyncListener] DELETE Upstream {}", up.getUrl());
                    });
                }
                break;
            default:
                throw new IllegalStateException("DiscoveryDataChangedEventSyncListener find IllegalState");
        }
    }

    private void publishSnapshot(final DiscoverySyncData syncData, final String discoveryHandlerId) {
        syncData.setUpstreamDataList(discoveryUpstreamMapper.selectByDiscoveryHandlerId(discoveryHandlerId).stream()
                .map(DiscoveryTransfer.INSTANCE::mapToData).collect(Collectors.toList()));
        if (TransactionSynchronizationManager.isActualTransactionActive()
                && TransactionSynchronizationManager.isSynchronizationActive()) {
            TransactionSynchronizationManager.registerSynchronization(new TransactionSynchronization() {
                @Override
                public void afterCommit() {
                    refreshHealthSnapshot(syncData);
                }
            });
        } else {
            refreshHealthSnapshot(syncData);
        }
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.DISCOVER_UPSTREAM, DataEventTypeEnum.UPDATE, Collections.singletonList(syncData));
        eventPublisher.publishEvent(dataChangedEvent);
    }

    private void refreshHealthSnapshot(final DiscoverySyncData syncData) {
        try {
            eventPublisher.publishEvent(new DiscoveryStreamUpdatedEvent(syncData, EventTypeEnum.UPDATE));
        } catch (RuntimeException ex) {
            // A local refresh failure must not prevent delivery of the committed discovery snapshot.
            LOG.warn("Failed to refresh health-check upstreams for selector {}", syncData.getSelectorId(), ex);
        }
    }

    private DiscoverySyncData buildProxySelectorData(final DiscoverySyncData discoverySyncData, final String value) {
        List<DiscoveryUpstreamData> discoveryUpstreamDTOS = keyValueParser.parseValue(value);
        discoveryUpstreamDTOS.forEach(discoveryUpstreamData -> {
            if (StringUtils.isBlank(discoveryUpstreamData.getNamespaceId())) {
                discoveryUpstreamData.setNamespaceId(discoverySyncData.getNamespaceId());
            }
        });
        discoveryUpstreamDTOS = discoveryUpstreamDTOS.stream()
                .filter(upstreamData -> discoverySyncData.getNamespaceId().equals(upstreamData.getNamespaceId()))
                .collect(Collectors.toList());
        discoveryUpstreamDTOS.forEach(discoveryUpstreamData -> {
            discoveryUpstreamData.setDiscoveryHandlerId(discoverySyncData.getDiscoveryHandlerId());
            if (StringUtils.isBlank(discoveryUpstreamData.getProtocol())) {
                discoveryUpstreamData.setProtocol(discoverySupportProtocol(discoverySyncData.getPluginName()));
            }
        });
        DiscoverySyncData data = new DiscoverySyncData();
        data.setUpstreamDataList(discoveryUpstreamDTOS);
        data.setSelectorId(discoverySyncData.getSelectorId());
        data.setSelectorName(discoverySyncData.getSelectorName());
        data.setPluginName(discoverySyncData.getPluginName());
        data.setNamespaceId(discoverySyncData.getNamespaceId());
        return data;
    }

    @Override
    public boolean addListener(final DiscoverySyncData discoverySyncData) {
        if (discoverySyncDataList.stream().noneMatch(data -> data.getSelectorId().equals(discoverySyncData.getSelectorId())
                && data.getDiscoveryHandlerId().equals(discoverySyncData.getDiscoveryHandlerId()))) {
            discoverySyncDataList.add(discoverySyncData);
            LOG.info("[DiscoveryDataChangedEventSyncListener] add discoverySyncData {}", discoverySyncData);
            return true;
        }
        return false;
    }

    @Override
    public Map<String, String> syncJoinedSelector(final DiscoverySyncData joined) {
        assertWriteAllowed(joined.getSelectorId());
        // Parse the watched values for this selector, the default protocol depends on its plugin.
        final Map<String, String> replayed = Map.copyOf(watchedValues);
        replayed.values().forEach(value -> storeUpstreams(DiscoveryDataChangedEvent.Event.ADDED,
                buildProxySelectorData(joined, value).getUpstreamDataList(), joined.getDiscoveryHandlerId()));
        publishSnapshot(buildProxySelectorData(joined, null), joined.getDiscoveryHandlerId());
        return replayed;
    }

    @Override
    public synchronized void reconcileJoinedSelector(final DiscoverySyncData joined, final Map<String, String> replayed) {
        if (watchedValues.equals(replayed)) {
            return;
        }
        assertWriteAllowed(joined.getSelectorId());
        replayed.forEach((url, value) -> {
            final String current = watchedValues.get(url);
            if (Objects.isNull(current)) {
                storeUpstreams(DiscoveryDataChangedEvent.Event.DELETED, buildProxySelectorData(joined, value).getUpstreamDataList(), joined.getDiscoveryHandlerId());
            } else if (!current.equals(value)) {
                storeUpstreams(DiscoveryDataChangedEvent.Event.UPDATED, buildProxySelectorData(joined, current).getUpstreamDataList(), joined.getDiscoveryHandlerId());
            }
        });
        // An instance that was added meanwhile is stored, but it was not published together with the others.
        publishSnapshot(buildProxySelectorData(joined, null), joined.getDiscoveryHandlerId());
    }

    @Override
    public boolean removeListener(final String selectorId, final String discoveryHandlerId) {
        discoverySyncDataList.removeIf(data -> Objects.equals(data.getSelectorId(), selectorId)
                && Objects.equals(data.getDiscoveryHandlerId(), discoveryHandlerId));
        return !discoverySyncDataList.isEmpty();
    }

    private String discoverySupportProtocol(final String pluginName) {
        String pluginNameLower = pluginName.toLowerCase(Locale.ROOT);
        switch (pluginNameLower) {
            case "divide":
            case "grpc":
                return "http://";
            case "websocket":
                return "ws://";
            default:
                return "";
        }
    }

}

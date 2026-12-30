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

import org.apache.shenyu.admin.discovery.listener.DataChangedEventListener;
import org.apache.shenyu.admin.discovery.listener.DiscoveryDataChangedEvent;
import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.model.dto.DiscoveryHandlerDTO;
import org.apache.shenyu.admin.model.dto.ProxySelectorDTO;
import org.apache.shenyu.admin.model.entity.DiscoveryDO;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.admin.transfer.DiscoveryTransfer;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.event.ChangedEventListener;

import java.util.Collections;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.locks.ReadWriteLock;
import java.util.concurrent.locks.ReentrantReadWriteLock;

public class APDiscoveryProcessor extends AbstractDiscoveryProcessor {

    private final ReadWriteLock lifecycle = new ReentrantReadWriteLock();

    private volatile boolean active;

    /**
     * DefaultDiscoveryProcessor.
     *
     * @param discoveryUpstreamMapper discoveryUpstreamMapper
     */
    public APDiscoveryProcessor(final DiscoveryUpstreamMapper discoveryUpstreamMapper) {
        this(discoveryUpstreamMapper, null);
    }

    /**
     * APDiscoveryProcessor.
     *
     * @param discoveryUpstreamMapper discoveryUpstreamMapper
     * @param registrationFencingGuard selector write guard
     */
    public APDiscoveryProcessor(final DiscoveryUpstreamMapper discoveryUpstreamMapper,
                                final RegistrationFencingGuard registrationFencingGuard) {
        this(discoveryUpstreamMapper, registrationFencingGuard, true);
    }

    public APDiscoveryProcessor(final DiscoveryUpstreamMapper discoveryUpstreamMapper,
                                final RegistrationFencingGuard registrationFencingGuard, final boolean active) {
        super(discoveryUpstreamMapper, registrationFencingGuard);
        this.active = active;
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
    public void stop() {
        active = false;
        synchronized (this) {
            lifecycle.writeLock().lock();
            try {
                closeRepositories();
            } finally {
                lifecycle.writeLock().unlock();
            }
        }
    }

    @Override
    public synchronized void createDiscovery(final DiscoveryDO discoveryDO) {
        if (active) {
            super.createDiscovery(discoveryDO);
        }
    }

    @Override
    public synchronized void removeDiscovery(final DiscoveryDO discoveryDO) {
        getCacheKey(discoveryDO.getId()).forEach(key -> removeChangedEventListener(discoveryDO.getId(), key));
        super.removeDiscovery(discoveryDO);
    }

    @Override
    public synchronized void removeProxySelector(final DiscoveryHandlerDTO discoveryHandlerDTO, final ProxySelectorDTO proxySelectorDTO) {
        removeChangedEventListener(discoveryHandlerDTO.getDiscoveryId(), buildProxySelectorKey(discoveryHandlerDTO.getListenerNode()));
        super.removeProxySelector(discoveryHandlerDTO, proxySelectorDTO);
    }

    @Override
    protected void refreshUpstreams(final DiscoveryHandlerDTO discoveryHandlerDTO, final ProxySelectorDTO proxySelectorDTO) {
        whileActive(() -> super.refreshUpstreams(discoveryHandlerDTO, proxySelectorDTO));
    }

    @Override
    public synchronized void createProxySelector(final DiscoveryHandlerDTO discoveryHandlerDTO, final ProxySelectorDTO proxySelectorDTO) {
        if (!active) {
            return;
        }
        ShenyuInstanceRegisterRepository shenyuDiscoveryService = getShenyuDiscoveryService(discoveryHandlerDTO.getDiscoveryId());
        String key = super.buildProxySelectorKey(discoveryHandlerDTO.getListenerNode());
        if (Objects.isNull(shenyuDiscoveryService)) {
            throw new ShenyuAdminException(String.format("before start ProxySelector you need init DiscoveryId=%s", discoveryHandlerDTO.getDiscoveryId()));
        }
        Set<String> cacheKey = getCacheKey(discoveryHandlerDTO.getDiscoveryId());
        if (Objects.nonNull(cacheKey) && cacheKey.contains(key)) {
            LOG.info("shenyu discovery has watcher key = {}", key);
            super.addDiscoverySyncDataListener(discoveryHandlerDTO, proxySelectorDTO);
            return;
        }
        LOG.info("shenyu discovery id {} watch key = {}", discoveryHandlerDTO.getId(), key);
        final DataChangedEventListener discoveryDataChangedEventListener = getDiscoveryDataChangedEventListener(discoveryHandlerDTO, proxySelectorDTO);
        // Eureka can deliver initial instances synchronously inside watchInstances.
        String discoveryId = discoveryHandlerDTO.getDiscoveryId();
        addChangedEventListener(discoveryId, key, discoveryDataChangedEventListener);
        try {
            shenyuDiscoveryService.watchInstances(key, (selectKey, value, event) ->
                    onEvent(discoveryId, key, discoveryDataChangedEventListener, new DiscoveryDataChangedEvent(selectKey, value, toDiscoveryEvent(event))));
        } catch (RuntimeException ex) {
            removeChangedEventListener(discoveryId, key);
            throw ex;
        }
        cacheKey.add(key);
        DataChangedEvent dataChangedEvent = new DataChangedEvent(ConfigGroupEnum.PROXY_SELECTOR, DataEventTypeEnum.CREATE,
                Collections.singletonList(DiscoveryTransfer.INSTANCE.mapToData(proxySelectorDTO)));
        publishEvent(dataChangedEvent);
    }

    private void onEvent(final String discoveryId, final String key, final DataChangedEventListener listener, final DiscoveryDataChangedEvent event) {
        whileActive(() -> {
            if (getChangedEventListener(discoveryId, key) == listener) {
                listener.onChange(event);
            }
        });
    }

    // Drain in-flight writes on demotion without serializing independent selector transactions.
    private void whileActive(final Runnable action) {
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
}

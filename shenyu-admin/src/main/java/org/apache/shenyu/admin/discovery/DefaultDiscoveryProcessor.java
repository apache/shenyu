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
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.registry.api.ShenyuInstanceRegisterRepository;
import org.apache.shenyu.registry.api.entity.InstanceEntity;
import org.apache.shenyu.registry.api.event.ChangedEventListener;

import java.util.Collections;
import java.util.List;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.locks.ReadWriteLock;
import java.util.concurrent.locks.ReentrantReadWriteLock;
import java.util.function.Consumer;
import java.util.function.Supplier;

/**
 * Registry discovery subscriptions owned by the active Admin.
 */
public class DefaultDiscoveryProcessor extends AbstractDiscoveryProcessor {

    private final ReadWriteLock lifecycle = new ReentrantReadWriteLock();

    private volatile DiscoveryOwnership owner;

    /**
     * DefaultDiscoveryProcessor.
     *
     * @param discoveryUpstreamMapper discoveryUpstreamMapper
     */
    public DefaultDiscoveryProcessor(final DiscoveryUpstreamMapper discoveryUpstreamMapper) {
        this(discoveryUpstreamMapper, null);
    }

    /**
     * DefaultDiscoveryProcessor.
     *
     * @param discoveryUpstreamMapper discoveryUpstreamMapper
     * @param registrationFencingGuard selector write guard
     */
    public DefaultDiscoveryProcessor(final DiscoveryUpstreamMapper discoveryUpstreamMapper,
                                     final RegistrationFencingGuard registrationFencingGuard) {
        this(discoveryUpstreamMapper, registrationFencingGuard, true);
    }

    /**
     * Create the processor with its initial ownership state.
     *
     * @param discoveryUpstreamMapper discovery upstream mapper
     * @param registrationFencingGuard selector write guard
     * @param active whether this Admin owns subscriptions
     */
    public DefaultDiscoveryProcessor(final DiscoveryUpstreamMapper discoveryUpstreamMapper,
                                     final RegistrationFencingGuard registrationFencingGuard, final boolean active) {
        super(discoveryUpstreamMapper, registrationFencingGuard);
        owner = active ? new DiscoveryOwnership() : null;
    }

    /**
     * Acquire ownership once per standalone start or master term.
     *
     * @return whether this owner needs to restore its bindings
     */
    public boolean start() {
        lifecycle.writeLock().lock();
        try {
            if (Objects.nonNull(owner)) {
                return false;
            }
            owner = new DiscoveryOwnership();
            return true;
        } finally {
            lifecycle.writeLock().unlock();
        }
    }

    /**
     * Drain writes and invalidate the old term before retiring its clients.
     */
    public void stop() {
        final DiscoveryOwnership previous;
        final Set<ShenyuInstanceRegisterRepository> repositories;
        lifecycle.writeLock().lock();
        try {
            previous = owner;
            if (Objects.isNull(previous)) {
                return;
            }
            owner = null;
            repositories = detachRepositories();
        } finally {
            lifecycle.writeLock().unlock();
        }
        repositories.forEach(previous::retire);
    }

    @Override
    public void createDiscovery(final DiscoveryDO discoveryDO) {
        String id = discoveryDO.getId();
        withRegistration(id, term -> {
            if (Objects.nonNull(getShenyuDiscoveryService(id))) {
                return;
            }
            ShenyuInstanceRegisterRepository repository = initializeRepository(discoveryDO);
            if (!whileCurrent(term, () -> cacheRepository(id, repository))) {
                term.retire(repository);
            }
        });
    }

    @Override
    public void setRecoveryListener(final String discoveryId, final Runnable listener) {
        DiscoveryOwnership term = owner;
        withRepository(term, discoveryId, repository -> repository.setRecoveryListener(() -> {
            if (owner == term && getShenyuDiscoveryService(discoveryId) == repository) {
                listener.run();
            }
        }));
    }

    @Override
    public void removeDiscovery(final DiscoveryDO discoveryDO) {
        String id = discoveryDO.getId();
        withRegistration(id, term -> {
            final ShenyuInstanceRegisterRepository removed;
            lifecycle.writeLock().lock();
            try {
                if (owner != term) {
                    return;
                }
                getCacheKey(id).forEach(key -> removeChangedEventListener(id, key));
                removed = detachRepository(id);
            } finally {
                lifecycle.writeLock().unlock();
            }
            if (Objects.nonNull(removed)) {
                term.retire(removed);
            }
        });
    }

    @Override
    public void removeProxySelector(final DiscoveryHandlerDTO handler, final ProxySelectorDTO selector) {
        String id = handler.getDiscoveryId();
        withRegistration(id, term -> {
            String key = buildProxySelectorKey(handler.getListenerNode());
            if (Boolean.TRUE.equals(currentValue(term, () -> removeWatchKey(id, key)))) {
                withRepository(term, id, repository -> repository.unWatchInstances(key));
                whileCurrent(term, () -> publishSelector(selector, DataEventTypeEnum.DELETE));
            }
        });
    }

    @Override
    protected void refreshUpstreams(final DiscoveryHandlerDTO handler, final ProxySelectorDTO selector) {
        String id = handler.getDiscoveryId();
        DiscoveryOwnership term = owner;
        withRepository(term, id, repository -> {
            final List<InstanceEntity> instances;
            try {
                instances = repository.selectInstances(buildProxySelectorKey(handler.getListenerNode()));
            } catch (ShenyuException ex) {
                LOG.error("Failed to read discovery {} for selector {}, keeping persisted upstreams", id, selector.getId(), ex);
                ifCurrentRepository(term, id, repository, () -> publishPersistedUpstreams(handler, selector));
                return;
            }
            ifCurrentRepository(term, id, repository, () -> reconcileUpstreams(handler, selector, instances));
        });
    }

    @Override
    public void createProxySelector(final DiscoveryHandlerDTO handler, final ProxySelectorDTO selector) {
        String id = handler.getDiscoveryId();
        withRegistration(id, term -> {
            if (!withRepository(term, id, repository -> register(term, repository, handler, selector)) && owner == term) {
                throw new ShenyuAdminException(String.format("before start ProxySelector you need init DiscoveryId=%s", id));
            }
        });
    }

    private void register(final DiscoveryOwnership term, final ShenyuInstanceRegisterRepository repository,
                          final DiscoveryHandlerDTO handler, final ProxySelectorDTO selector) {
        String id = handler.getDiscoveryId();
        String key = buildProxySelectorKey(handler.getListenerNode());
        DataChangedEventListener listener = currentValue(term, () -> {
            if (getCacheKey(id).contains(key)) {
                addDiscoverySyncDataListener(handler, selector);
                return null;
            }
            DataChangedEventListener created = getDiscoveryDataChangedEventListener(handler, selector);
            // Providers may deliver the initial snapshot before watchInstances returns.
            addChangedEventListener(id, key, created);
            return created;
        });
        if (Objects.isNull(listener)) {
            return;
        }
        try {
            repository.watchInstances(key, (selectKey, value, event) -> whileCurrent(term, () -> {
                if (getChangedEventListener(id, key) == listener) {
                    listener.onChange(new DiscoveryDataChangedEvent(selectKey, value, toDiscoveryEvent(event)));
                }
            }));
        } catch (RuntimeException ex) {
            whileCurrent(term, () -> removeChangedEventListener(id, key));
            throw ex;
        }
        whileCurrent(term, () -> {
            getCacheKey(id).add(key);
            publishSelector(selector, DataEventTypeEnum.CREATE);
        });
    }

    private void publishSelector(final ProxySelectorDTO selector, final DataEventTypeEnum event) {
        publishEvent(new DataChangedEvent(ConfigGroupEnum.PROXY_SELECTOR, event,
                Collections.singletonList(DiscoveryTransfer.INSTANCE.mapToData(selector))));
    }

    private void withRegistration(final String id, final Consumer<DiscoveryOwnership> action) {
        DiscoveryOwnership term = owner;
        if (Objects.isNull(term)) {
            return;
        }
        synchronized (term.registrationLock(id)) {
            if (owner == term) {
                action.accept(term);
            }
        }
    }

    // Pin the client under the lifecycle lock, then release the lock before doing network I/O.
    private boolean withRepository(final DiscoveryOwnership term, final String id, final Consumer<ShenyuInstanceRegisterRepository> action) {
        ShenyuInstanceRegisterRepository repository = currentValue(term, () -> {
            ShenyuInstanceRegisterRepository client = getShenyuDiscoveryService(id);
            if (Objects.nonNull(client)) {
                term.retain(client);
            }
            return client;
        });
        if (Objects.isNull(repository)) {
            return false;
        }
        try {
            action.accept(repository);
            return true;
        } finally {
            term.release(repository);
        }
    }

    private void ifCurrentRepository(final DiscoveryOwnership term, final String id, final ShenyuInstanceRegisterRepository repository, final Runnable action) {
        whileCurrent(term, () -> {
            if (getShenyuDiscoveryService(id) == repository) {
                action.run();
            }
        });
    }

    private boolean whileCurrent(final DiscoveryOwnership term, final Runnable action) {
        return Boolean.TRUE.equals(currentValue(term, () -> {
            action.run();
            return true;
        }));
    }

    // Demotion waits only for cache mutations, writes and publication in the outgoing term.
    private <T> T currentValue(final DiscoveryOwnership term, final Supplier<T> action) {
        lifecycle.readLock().lock();
        try {
            return Objects.nonNull(term) && owner == term ? action.get() : null;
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

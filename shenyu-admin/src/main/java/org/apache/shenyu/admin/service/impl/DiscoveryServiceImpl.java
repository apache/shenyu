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

package org.apache.shenyu.admin.service.impl;

import com.google.common.collect.Lists;
import com.google.common.collect.Maps;
import com.google.common.util.concurrent.Striped;
import com.google.gson.JsonParseException;
import jakarta.annotation.PreDestroy;
import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.discovery.DiscoveryLevel;
import org.apache.shenyu.admin.discovery.DiscoveryMode;
import org.apache.shenyu.admin.discovery.DiscoveryProcessor;
import org.apache.shenyu.admin.discovery.DiscoveryProcessorHolder;
import org.apache.shenyu.admin.discovery.DiscoverySyncRetryer;
import org.apache.shenyu.admin.exception.DiscoveryCredentialPlaceholderException;
import org.apache.shenyu.admin.exception.UnsupportedDiscoveryBindingException;
import org.apache.shenyu.admin.exception.ValidFailException;
import org.apache.shenyu.admin.mapper.DiscoveryHandlerMapper;
import org.apache.shenyu.admin.mapper.DiscoveryMapper;
import org.apache.shenyu.admin.mapper.DiscoveryRelMapper;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.mapper.ProxySelectorMapper;
import org.apache.shenyu.admin.mapper.SelectorMapper;
import org.apache.shenyu.admin.model.dto.DiscoveryDTO;
import org.apache.shenyu.admin.model.dto.DiscoveryHandlerDTO;
import org.apache.shenyu.admin.model.dto.DiscoveryRelDTO;
import org.apache.shenyu.admin.model.dto.ProxySelectorDTO;
import org.apache.shenyu.admin.model.entity.DiscoveryDO;
import org.apache.shenyu.admin.model.entity.DiscoveryHandlerDO;
import org.apache.shenyu.admin.model.entity.DiscoveryRelDO;
import org.apache.shenyu.admin.model.entity.ProxySelectorDO;
import org.apache.shenyu.admin.model.entity.SelectorDO;
import org.apache.shenyu.admin.model.entity.PluginDO;
import org.apache.shenyu.admin.model.enums.DiscoveryTypeEnum;
import org.apache.shenyu.admin.model.result.ConfigImportResult;
import org.apache.shenyu.admin.model.vo.DiscoveryHandlerVO;
import org.apache.shenyu.admin.model.vo.DiscoveryRelVO;
import org.apache.shenyu.admin.model.vo.DiscoveryVO;
import org.apache.shenyu.admin.service.DiscoveryService;
import org.apache.shenyu.admin.service.configs.ConfigsImportContext;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.apache.shenyu.admin.transfer.DiscoveryTransfer;
import org.apache.shenyu.admin.utils.DiscoveryPropsMasker;
import org.apache.shenyu.admin.utils.ShenyuResultMessage;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.UUIDUtils;
import org.apache.shenyu.register.common.dto.DiscoveryConfigRegisterDTO;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.stereotype.Service;
import org.springframework.transaction.annotation.Transactional;
import org.springframework.transaction.PlatformTransactionManager;
import org.springframework.transaction.TransactionDefinition;
import org.springframework.transaction.support.TransactionSynchronization;
import org.springframework.transaction.support.TransactionSynchronizationManager;
import org.springframework.transaction.support.TransactionTemplate;

import java.sql.Timestamp;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Properties;
import java.util.Set;
import java.util.concurrent.locks.Lock;
import java.util.concurrent.locks.ReadWriteLock;
import java.util.function.BiConsumer;
import java.util.stream.Collectors;

@Service
public class DiscoveryServiceImpl implements DiscoveryService {

    private static final Logger LOG = LoggerFactory.getLogger(DiscoveryServiceImpl.class);

    private static final int SYNC_LOCK_STRIPES = 64;

    private final DiscoveryMapper discoveryMapper;

    private final ProxySelectorMapper proxySelectorMapper;

    private final DiscoveryHandlerMapper discoveryHandlerMapper;

    private final DiscoveryRelMapper discoveryRelMapper;

    private final SelectorMapper selectorMapper;

    private final DiscoveryProcessorHolder discoveryProcessorHolder;

    private final RegistrationFencingGuard registrationFencingGuard;

    private final TransactionTemplate discoveryActivation;

    private final PluginMapper pluginMapper;

    private final DiscoveryUpstreamMapper discoveryUpstreamMapper;

    private final TransactionTemplate retryTransaction;

    /**
     * The term of the owner of the subscriptions of the persisted discoveries. A term
     * that is not the current one must not restore nor change anything, so that the
     * work of a demoted Admin cannot outlive its term.
     */
    private volatile long discoveryTerm;

    private final DiscoverySyncRetryer syncRetryer;

    /**
     * Synchronizations of a discovery share its read lock. A retry takes the write lock while it creates the registry client
     * and starts the watches: if both did that at the same time, one of the clients or watches would never be closed.
     */
    private final Striped<ReadWriteLock> syncLocks = Striped.readWriteLock(SYNC_LOCK_STRIPES);

    public DiscoveryServiceImpl(final DiscoveryMapper discoveryMapper,
                                final ProxySelectorMapper proxySelectorMapper,
                                final DiscoveryRelMapper discoveryRelMapper,
                                final DiscoveryHandlerMapper discoveryHandlerMapper,
                                final SelectorMapper selectorMapper,
                                final DiscoveryProcessorHolder discoveryProcessorHolder,
                                final RegistrationFencingGuard registrationFencingGuard,
                                final PlatformTransactionManager transactionManager,
                                final PluginMapper pluginMapper,
                                final DiscoveryUpstreamMapper discoveryUpstreamMapper) {
        this.discoveryMapper = discoveryMapper;
        this.pluginMapper = pluginMapper;
        this.discoveryUpstreamMapper = discoveryUpstreamMapper;
        this.discoveryProcessorHolder = discoveryProcessorHolder;
        this.proxySelectorMapper = proxySelectorMapper;
        this.discoveryRelMapper = discoveryRelMapper;
        this.discoveryHandlerMapper = discoveryHandlerMapper;
        this.selectorMapper = selectorMapper;
        this.registrationFencingGuard = registrationFencingGuard;
        this.discoveryActivation = new TransactionTemplate(transactionManager);
        this.discoveryActivation.setPropagationBehavior(TransactionDefinition.PROPAGATION_NOT_SUPPORTED);
        this.retryTransaction = new TransactionTemplate(transactionManager);
        this.syncRetryer = new DiscoverySyncRetryer(this::retrySync);
    }

    @Override
    public List<String> typeEnums() {
        return DiscoveryTypeEnum.types();
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public DiscoveryVO discovery(final String pluginName, final String level, final String namespaceId) {
        return discovery(pluginName, level, namespaceId, null, null);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public DiscoveryVO discovery(final String pluginName, final String level, final String namespaceId, final String selectorId, final String discoveryType) {
        validateDiscriminator(selectorId, "selectorId", level, DiscoveryLevel.SELECTOR);
        validateDiscriminator(discoveryType, "discoveryType", level, DiscoveryLevel.PLUGIN);
        List<DiscoveryDO> matches = discoveryMapper.selectByPluginNameAndLevelAndNamespaceId(pluginName, level, namespaceId, selectorId, discoveryType);
        if (matches.size() > 1) {
            throw new ValidFailException(ambiguousDiscoveryMessage(level, selectorId, discoveryType));
        }
        // mask at the read boundary: mapToVo also feeds the configs export, which must
        // keep plaintext credentials for cross-environment migration
        return matches.isEmpty() ? null : maskReadProps(DiscoveryTransfer.INSTANCE.mapToVo(matches.get(0)));
    }

    private static void validateDiscriminator(final String value, final String name, final String level, final DiscoveryLevel supportedLevel) {
        if (Objects.isNull(value)) {
            return;
        }
        if (StringUtils.isBlank(value)) {
            throw new ValidFailException(name + " must be nonblank.");
        }
        if (!supportedLevel.getCode().equals(level)) {
            throw new ValidFailException(name + " is only supported for level=" + supportedLevel.getCode() + ".");
        }
    }

    private static String ambiguousDiscoveryMessage(final String level, final String selectorId, final String discoveryType) {
        if (DiscoveryLevel.SELECTOR.getCode().equals(level) && Objects.isNull(selectorId)) {
            return "Multiple discovery records match. Specify selectorId to look up one selector.";
        }
        if (DiscoveryLevel.PLUGIN.getCode().equals(level) && Objects.isNull(discoveryType)) {
            return "Multiple discovery records match. Specify discoveryType to look up one plugin discovery type.";
        }
        return "Multiple discovery records match the requested scope. Resolve the duplicate definitions before retrying.";
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public DiscoveryVO createOrUpdate(final DiscoveryDTO discoveryDTO) {
        if (discoveryDTO.hasDiscoveryBinding()) {
            throw new UnsupportedDiscoveryBindingException();
        }
        if (StringUtils.isBlank(discoveryDTO.getId())) {
            // a dashboard create has no stored credential to restore, so submitting the
            // mask placeholder would persist it as the real credential; the internal
            // import path (importData -> create) is deliberately not rejected here
            if (DiscoveryPropsMasker.containsPlaceholder(discoveryDTO.getProps())) {
                throw new DiscoveryCredentialPlaceholderException();
            }
            return this.create(discoveryDTO);
        }
        return this.update(discoveryDTO);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void registerDiscoveryConfig(final DiscoveryConfigRegisterDTO discoveryConfigRegisterDTO) {
        // Shared discovery creation follows the plugin-to-selector lock order used for selector registration.
        pluginMapper.selectByNameForUpdate(discoveryConfigRegisterDTO.getPluginName());
        SelectorDO selectorDO = findAndLockOnDB(discoveryConfigRegisterDTO.getSelectorName(), discoveryConfigRegisterDTO.getPluginName(), discoveryConfigRegisterDTO.getNamespaceId());
        registrationFencingGuard.assertSelectorWriteAllowed(selectorDO.getId());
        bindingDiscovery(discoveryConfigRegisterDTO, selectorDO);
    }

    private SelectorDO findAndLockOnDB(final String selectorName, final String pluginName, final String namespaceId) {
        SelectorDO selectorDO = null;
        for (int i = 0; i < 3; i++) {
            selectorDO = selectorMapper.findByNameAndPluginNameAndNamespaceIdForUpdate(selectorName, pluginName, namespaceId);
            if (Objects.nonNull(selectorDO)) {
                return selectorDO;
            }
            try {
                LOG.info("retry to find selector {} : {}", selectorName, pluginName);
                Thread.sleep(500);
            } catch (InterruptedException e) {
                // ignore
            }
        }
        throw new ShenyuException("when binding discovery don't find selector " + selectorName);
    }

    private void bindingDiscovery(final DiscoveryConfigRegisterDTO discoveryConfigRegisterDTO, final SelectorDO selectorDO) {
        ProxySelectorDTO proxySelectorDTO = new ProxySelectorDTO();
        proxySelectorDTO.setName(selectorDO.getSelectorName());
        proxySelectorDTO.setId(selectorDO.getId());
        proxySelectorDTO.setPluginName(discoveryConfigRegisterDTO.getPluginName());
        proxySelectorDTO.setNamespaceId(selectorDO.getNamespaceId());
        DiscoveryHandlerDO discoveryHandlerDO = discoveryHandlerMapper.selectBySelectorIdForUpdate(selectorDO.getId());
        DiscoveryDO previous = Objects.isNull(discoveryHandlerDO) ? null : discoveryMapper.selectByIdForUpdate(discoveryHandlerDO.getDiscoveryId());
        boolean replaceFallback = isDefaultLocalDiscovery(previous, discoveryConfigRegisterDTO.getPluginName());
        if (Objects.nonNull(previous) && !replaceFallback
                && !StringUtils.equalsIgnoreCase(previous.getDiscoveryType(), discoveryConfigRegisterDTO.getDiscoveryType())) {
            LOG.warn("ignore client discovery configuration conflicting with selector {} discovery {}", selectorDO.getId(), previous.getId());
            return;
        }
        DiscoveryDO discoveryDO = Objects.nonNull(previous) && !replaceFallback ? previous
                : discoveryMapper.selectByPluginNameAndLevelAndNamespaceIdAndTypeForUpdate(discoveryConfigRegisterDTO.getPluginName(),
                DiscoveryLevel.PLUGIN.getCode(), discoveryConfigRegisterDTO.getNamespaceId(), discoveryConfigRegisterDTO.getDiscoveryType());
        if (Objects.isNull(discoveryDO)) {
            Timestamp currentTime = new Timestamp(System.currentTimeMillis());
            discoveryDO = DiscoveryDO.builder()
                    .id(UUIDUtils.getInstance().generateShortUuid())
                    .discoveryName(discoveryConfigRegisterDTO.getName())
                    .pluginName(discoveryConfigRegisterDTO.getPluginName())
                    .discoveryType(discoveryConfigRegisterDTO.getDiscoveryType())
                    .discoveryLevel(DiscoveryLevel.PLUGIN.getCode())
                    .serverList(discoveryConfigRegisterDTO.getServerList())
                    .props(GsonUtils.getInstance().toJson(Optional.ofNullable(discoveryConfigRegisterDTO.getProps()).orElse(new Properties())))
                    .namespaceId(discoveryConfigRegisterDTO.getNamespaceId())
                    .dateCreated(currentTime)
                    .dateUpdated(currentTime)
                    .build();
            discoveryMapper.insertSelective(discoveryDO);
        }
        if (Objects.isNull(discoveryHandlerDO)) {
            discoveryHandlerDO = DiscoveryHandlerDO.builder()
                    .id(UUIDUtils.getInstance().generateShortUuid())
                    .discoveryId(discoveryDO.getId())
                    .handler(discoveryConfigRegisterDTO.getHandler())
                    .listenerNode(discoveryConfigRegisterDTO.getListenerNode())
                    .props(GsonUtils.getInstance().toJson(Optional.ofNullable(discoveryConfigRegisterDTO.getProps()).orElse(new Properties())))
                    .dateCreated(new Timestamp(System.currentTimeMillis())).build();
            DiscoveryRelDO discoveryRefDO = DiscoveryRelDO.builder()
                    .id(UUIDUtils.getInstance().generateShortUuid())
                    .discoveryHandlerId(discoveryHandlerDO.getId())
                    .selectorId(selectorDO.getId())
                    .pluginName(discoveryConfigRegisterDTO.getPluginName()).build();
            discoveryRelMapper.insertSelective(discoveryRefDO);
            discoveryHandlerMapper.insertSelective(discoveryHandlerDO);
        }
        if (replaceFallback && !Objects.equals(previous.getId(), discoveryDO.getId())) {
            // Keep the relation/handler identity, replacing only the automatic LOCAL fallback.
            discoveryHandlerDO.setDiscoveryId(discoveryDO.getId());
            discoveryHandlerDO.setHandler(discoveryConfigRegisterDTO.getHandler());
            discoveryHandlerDO.setListenerNode(discoveryConfigRegisterDTO.getListenerNode());
            discoveryHandlerDO.setProps(GsonUtils.getInstance().toJson(Optional.ofNullable(discoveryConfigRegisterDTO.getProps()).orElse(new Properties())));
            discoveryHandlerDO.setDateUpdated(new Timestamp(System.currentTimeMillis()));
            discoveryHandlerMapper.updateSelective(discoveryHandlerDO);
            discoveryUpstreamMapper.deleteByDiscoveryHandlerId(discoveryHandlerDO.getId());
            if (CollectionUtils.isEmpty(discoveryHandlerMapper.selectByDiscoveryId(previous.getId()))
                    && CollectionUtils.isEmpty(proxySelectorMapper.selectByDiscoveryId(previous.getId()))) {
                discoveryMapper.delete(previous.getId(), selectorDO.getNamespaceId());
            }
        }
        activateDiscoveryAfterCommit(discoveryDO, discoveryHandlerDO, proxySelectorDTO, replaceFallback);
    }

    private void activateDiscoveryAfterCommit(final DiscoveryDO discoveryDO, final DiscoveryHandlerDO discoveryHandlerDO,
                                               final ProxySelectorDTO proxySelectorDTO, final boolean replaceFallback) {
        DiscoveryProcessor discoveryProcessor = discoveryProcessorHolder.chooseProcessor(discoveryDO.getDiscoveryType());
        Runnable activate = () -> {
            if (replaceFallback) {
                // Clear the previous LOCAL route even when the remote registry has no instances.
                discoveryProcessor.removeSelectorUpstream(proxySelectorDTO);
            }
            discoveryProcessor.createDiscovery(discoveryDO);
            discoveryProcessor.createProxySelector(DiscoveryTransfer.INSTANCE.mapToDTO(discoveryHandlerDO), proxySelectorDTO);
        };
        if (!TransactionSynchronizationManager.isSynchronizationActive()) {
            activate.run();
            return;
        }
        TransactionSynchronizationManager.registerSynchronization(new TransactionSynchronization() {
            @Override
            public void afterCommit() {
                // Watchers may synchronously persist upstreams; suspend the already committed transaction resources.
                discoveryActivation.executeWithoutResult(status -> activate.run());
            }
        });
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public String delete(final String discoveryId, final String namespaceId) {
        List<DiscoveryHandlerDO> discoveryHandlerDOS = discoveryHandlerMapper.selectByDiscoveryId(discoveryId);
        if (CollectionUtils.isNotEmpty(discoveryHandlerDOS)) {
            LOG.warn("shenyu this discovery has discoveryHandler can't be delete");
            throw new ShenyuException("shenyu this discovery has discoveryHandler can't be delete");
        }
        DiscoveryDO discoveryDO = discoveryMapper.selectById(discoveryId);
        if (Objects.isNull(discoveryDO) || !Objects.equals(discoveryDO.getNamespaceId(), namespaceId)) {
            LOG.warn("shenyu discovery {} is not found in namespace {}", discoveryId, namespaceId);
            throw new ShenyuException("shenyu this discovery is not found in current namespace");
        }
        DiscoveryProcessor discoveryProcessor = discoveryProcessorHolder.chooseProcessor(discoveryDO.getDiscoveryType());
        discoveryProcessor.removeDiscovery(discoveryDO);
        discoveryMapper.delete(discoveryId, namespaceId);
        return ShenyuResultMessage.DELETE_SUCCESS;
    }

    private DiscoveryVO create(final DiscoveryDTO discoveryDTO) {
        if (Objects.isNull(discoveryDTO)) {
            return null;
        }
        Timestamp currentTime = new Timestamp(System.currentTimeMillis());
        DiscoveryDO discoveryDO = DiscoveryDO.builder()
                .id(discoveryDTO.getId())
                .discoveryName(discoveryDTO.getName())
                .pluginName(discoveryDTO.getPluginName())
                .namespaceId(discoveryDTO.getNamespaceId())
                .discoveryType(discoveryDTO.getType())
                .discoveryLevel(discoveryDTO.getLevel())
                .serverList(discoveryDTO.getServerList())
                .props(discoveryDTO.getProps())
                .dateCreated(currentTime)
                .dateUpdated(currentTime)
                .build();
        if (StringUtils.isEmpty(discoveryDTO.getId())) {
            discoveryDO.setId(UUIDUtils.getInstance().generateShortUuid());
        }
        DiscoveryProcessor discoveryProcessor = discoveryProcessorHolder.chooseProcessor(discoveryDO.getDiscoveryType());
        DiscoveryVO result = discoveryMapper.insert(discoveryDO) > 0
                ? maskReadProps(DiscoveryTransfer.INSTANCE.mapToVo(discoveryDO)) : null;
        discoveryProcessor.createDiscovery(discoveryDO);
        return result;
    }

    private DiscoveryVO update(final DiscoveryDTO discoveryDTO) {
        if (Objects.isNull(discoveryDTO) || Objects.isNull(discoveryDTO.getId())) {
            return null;
        }
        Timestamp currentTime = new Timestamp(System.currentTimeMillis());
        // snapshot the pre-update row so the runtime refresh can compare before against
        // after; updateSelective skips null DTO fields, so null means "leave unchanged"
        final DiscoveryDO existing = discoveryMapper.selectById(discoveryDTO.getId());
        // a dashboard client that read a masked props and submits it back must not
        // overwrite the stored credential with the placeholder
        if (Objects.nonNull(existing)) {
            discoveryDTO.setProps(DiscoveryPropsMasker.restoreOrReject(discoveryDTO.getProps(), existing.getProps()));
        }
        DiscoveryDO discoveryDO = DiscoveryDO.builder()
                .id(discoveryDTO.getId())
                .discoveryName(discoveryDTO.getName())
                .discoveryType(discoveryDTO.getType())
                .serverList(discoveryDTO.getServerList())
                .props(discoveryDTO.getProps())
                .namespaceId(discoveryDTO.getNamespaceId())
                .dateUpdated(currentTime)
                .build();
        if (discoveryMapper.updateSelective(discoveryDO) <= 0) {
            return null;
        }
        refreshRuntimeRepository(existing, discoveryDO);
        return maskReadProps(DiscoveryTransfer.INSTANCE.mapToVo(discoveryDO));
    }

    /**
     * Mask the credential values of a read response VO. The transfer mapping itself stays
     * plaintext because the configs export shares it and must carry real credentials.
     */
    private static DiscoveryVO maskReadProps(final DiscoveryVO discoveryVO) {
        if (Objects.nonNull(discoveryVO)) {
            discoveryVO.setProps(DiscoveryPropsMasker.mask(discoveryVO.getProps()));
        }
        return discoveryVO;
    }

    /**
     * The cached runtime repository is created once per discovery id and never re-read its
     * configuration, so a persisted server-list/props/type change must replace it; a
     * name-only change keeps the live repository untouched.
     */
    private void refreshRuntimeRepository(final DiscoveryDO before, final DiscoveryDO after) {
        if (Objects.isNull(before)) {
            return;
        }
        final boolean configChanged = !Objects.equals(before.getServerList(), effective(after.getServerList(), before.getServerList()))
                || !DiscoveryPropsMasker.propsEqual(before.getProps(), effective(after.getProps(), before.getProps()))
                || !Objects.equals(before.getDiscoveryType(), effective(after.getDiscoveryType(), before.getDiscoveryType()));
        if (configChanged) {
            discoveryProcessorHolder.chooseProcessor(before.getDiscoveryType()).removeDiscovery(before);
            final DiscoveryDO effectiveAfter = DiscoveryDO.builder()
                    .id(after.getId())
                    .discoveryName(effective(after.getDiscoveryName(), before.getDiscoveryName()))
                    .discoveryType(effective(after.getDiscoveryType(), before.getDiscoveryType()))
                    .pluginName(effective(after.getPluginName(), before.getPluginName()))
                    .discoveryLevel(effective(after.getDiscoveryLevel(), before.getDiscoveryLevel()))
                    .serverList(effective(after.getServerList(), before.getServerList()))
                    .props(effective(after.getProps(), before.getProps()))
                    .namespaceId(effective(after.getNamespaceId(), before.getNamespaceId()))
                    .dateCreated(before.getDateCreated())
                    .dateUpdated(after.getDateUpdated())
                    .build();
            final DiscoveryProcessor replacement = discoveryProcessorHolder.chooseProcessor(effectiveAfter.getDiscoveryType());
            replacement.createDiscovery(effectiveAfter);
            // createDiscovery only initializes the repository and resets the listener-key
            // cache; the watchInstances subscriptions are installed per selector by
            // createProxySelector, so re-bind every selector attached to this discovery or
            // existing routes would stop receiving registry updates. Both relation kinds
            // must be restored (see syncData): proxy-selector relations and ordinary
            // selector relations synthesized into a ProxySelectorDTO
            proxySelectorMapper.selectByDiscoveryId(effectiveAfter.getId()).forEach(proxySelector -> {
                final DiscoveryHandlerDO handler = discoveryHandlerMapper.selectByProxySelectorId(proxySelector.getId());
                replacement.createProxySelector(DiscoveryTransfer.INSTANCE.mapToDTO(handler), DiscoveryTransfer.INSTANCE.mapToDTO(proxySelector));
            });
            for (SelectorDO selector : selectorMapper.selectByDiscoveryId(effectiveAfter.getId())) {
                final DiscoveryHandlerDO handler = discoveryHandlerMapper.selectBySelectorId(selector.getId());
                if (Objects.isNull(handler)) {
                    continue;
                }
                final ProxySelectorDTO synthesized = new ProxySelectorDTO();
                synthesized.setPluginName(effectiveAfter.getPluginName());
                synthesized.setName(selector.getSelectorName());
                synthesized.setId(selector.getId());
                synthesized.setNamespaceId(selector.getNamespaceId());
                replacement.createProxySelector(DiscoveryTransfer.INSTANCE.mapToDTO(handler), synthesized);
            }
            // createDiscovery only initializes the repository and resets the listener-key
            // cache; the watchInstances subscriptions are installed per proxy selector by
            // createProxySelector, so re-bind every selector attached to this discovery
            // or existing routes would stop receiving registry updates
            for (DiscoveryHandlerDO handler : discoveryHandlerMapper.selectByDiscoveryId(effectiveAfter.getId())) {
                final ProxySelectorDO proxySelector = proxySelectorMapper.selectByHandlerId(handler.getId());
                if (Objects.isNull(proxySelector)) {
                    continue;
                }
                replacement.createProxySelector(DiscoveryTransfer.INSTANCE.mapToDTO(handler),
                        DiscoveryTransfer.INSTANCE.mapToDTO(proxySelector));
            }
            // createDiscovery only initializes the repository and resets the listener-key
            // cache; the watchInstances subscriptions are installed per proxy selector by
            // createProxySelector, so re-bind every selector attached to this discovery
            // or existing routes would stop receiving registry updates

        }
    }

    private static String effective(final String value, final String fallback) {
        return Objects.isNull(value) ? fallback : value;
    }

    private void syncDiscovery(final DiscoveryDO d) {
        Lock lock = syncLocks.get(d.getId()).readLock();
        lock.lock();
        try {
            DiscoveryProcessor discoveryProcessor = discoveryProcessorHolder.chooseProcessor(d.getDiscoveryType());
            try {
                discoveryProcessor.createDiscovery(d);
            } catch (RuntimeException ex) {
                handleRegistrationFailure(d, ex);
                return;
            }
            discoveryProcessor.setRecoveryListener(d.getId(), () -> syncRetryer.retryNow(d.getId()));
            forEachSelector(d, (discoveryHandlerDTO, proxySelectorDTO) -> {
                try {
                    discoveryProcessor.createProxySelector(discoveryHandlerDTO, proxySelectorDTO);
                } catch (ShenyuException | JsonParseException ex) {
                    handleRegistrationFailure(d, ex);
                    return;
                }
                discoveryProcessor.fetchAll(discoveryHandlerDTO, proxySelectorDTO);
            });
        } finally {
            lock.unlock();
        }
    }

    private void handleRegistrationFailure(final DiscoveryDO discovery, final RuntimeException failure) {
        if (!DiscoveryMode.EUREKA.name().equalsIgnoreCase(discovery.getDiscoveryType())) {
            throw failure;
        }
        // A failed Eureka registration must not roll back other discoveries in the caller's transaction.
        syncRetryer.retryIfTransient(discovery.getId(), failure);
    }

    private void forEachSelector(final DiscoveryDO d, final BiConsumer<DiscoveryHandlerDTO, ProxySelectorDTO> action) {
        proxySelectorMapper.selectByDiscoveryId(d.getId()).stream().map(DiscoveryTransfer.INSTANCE::mapToDTO).forEach(ps -> {
            DiscoveryHandlerDO discoveryHandlerDO = discoveryHandlerMapper.selectByProxySelectorId(ps.getId());
            action.accept(DiscoveryTransfer.INSTANCE.mapToDTO(discoveryHandlerDO), ps);
        });
        List<SelectorDO> selectorDOS = selectorMapper.selectByDiscoveryId(d.getId());
        for (SelectorDO selectorDO : selectorDOS) {
            ProxySelectorDTO proxySelectorDTO = new ProxySelectorDTO();
            proxySelectorDTO.setPluginName(d.getPluginName());
            proxySelectorDTO.setName(selectorDO.getSelectorName());
            proxySelectorDTO.setId(selectorDO.getId());
            proxySelectorDTO.setNamespaceId(selectorDO.getNamespaceId());
            DiscoveryHandlerDO discoveryHandlerDO = discoveryHandlerMapper.selectBySelectorId(selectorDO.getId());
            action.accept(DiscoveryTransfer.INSTANCE.mapToDTO(discoveryHandlerDO), proxySelectorDTO);
        }
    }

    @Override
    public void startEurekaDiscovery(final boolean async) {
        startDiscoveryRecovery(async);
    }

    /**
     * Restore the subscriptions of the persisted discoveries.
     *
     * <p>An Admin that restarts keeps its discoveries in the database, but the watches
     * of the registry are gone with the previous process. Without them the gateways
     * keep the address that the registry no longer serves, and they never learn about
     * the instances that come and go. The recovery restores the watches of every
     * discovery of a registry that this Admin owns, so that the changes of the
     * instances reach the gateways again.</p>
     *
     * <p>The recovery runs outside the transaction of the caller, because it writes the
     * upstreams of the recovered selectors itself, and it retries a discovery that
     * cannot be reached yet through the same retry policy as a failed
     * synchronization.</p>
     *
     * @param async run off the cluster election thread
     */
    private void startDiscoveryRecovery(final boolean async) {
        // The Eureka processor and the processor of the other registry modes own their
        // watches separately, so each of them has to be started on its own.
        final boolean eurekaStarted = discoveryProcessorHolder.getEurekaProcessor().start();
        final boolean defaultStarted = discoveryProcessorHolder.getDefaultProcessor().start();
        if (!eurekaStarted && !defaultStarted) {
            return;
        }
        long term = discoveryTerm;
        syncRetryer.recover(() -> restoreDiscoveries(term), async);
    }

    private void restoreDiscoveries(final long term) {
        if (term != discoveryTerm) {
            return;
        }
        int configured = 0;
        for (DiscoveryDO discovery : discoveryMapper.selectAll()) {
            if (term != discoveryTerm) {
                return;
            }
            if (!DiscoveryProcessorHolder.isRestorable(discovery.getDiscoveryType())) {
                continue;
            }
            configured++;
            syncRetryer.syncNow(discovery.getId());
        }
        LOG.info("Discovery recovery: configured discoveries={}, active watches={}",
                configured,
                discoveryProcessorHolder.getEurekaProcessor().watchCount() + discoveryProcessorHolder.getDefaultProcessor().watchCount());
    }

    @Override
    public void stopEurekaDiscovery() {
        stopDiscoveryRecovery();
    }

    /**
     * Relinquish the subscriptions of the persisted discoveries.
     */
    private void stopDiscoveryRecovery() {
        discoveryTerm++;
        discoveryProcessorHolder.getEurekaProcessor().stop();
        discoveryProcessorHolder.getDefaultProcessor().stop();
    }

    private void syncData(final List<DiscoveryDO> discoveryDOS) {
        try {
            discoveryDOS.forEach(this::syncDiscovery);
        } catch (ShenyuException e) {
            // the transaction of the caller also rolls back the upstreams of the discoveries that were synchronized before
            syncRetryer.retryLater(discoveryDOS.stream().map(DiscoveryDO::getId).collect(Collectors.toList()));
            throw e;
        }
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void syncData() {
        LOG.info("shenyu DiscoveryService sync db ");
        List<DiscoveryDO> discoveryDOS = discoveryMapper.selectAll();
        syncData(discoveryDOS);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public void syncDataByNamespaceId(final String namespaceId) {
        LOG.info("shenyu DiscoveryService sync db ");
        List<DiscoveryDO> discoveryDOS = discoveryMapper.selectAllByNamespaceId(namespaceId);
        syncData(discoveryDOS);
    }

    /**
     * Stop retrying failed synchronizations.
     */
    @PreDestroy
    public void close() {
        syncRetryer.close();
    }

    private boolean retrySync(final String discoveryId) {
        // read the configuration again, it may have been changed or deleted since the failure
        DiscoveryDO discoveryDO = discoveryMapper.selectById(discoveryId);
        if (Objects.isNull(discoveryDO)) {
            return true;
        }
        DiscoveryProcessor discoveryProcessor = discoveryProcessorHolder.chooseProcessor(discoveryDO.getDiscoveryType());
        Lock lock = syncLocks.get(discoveryId).writeLock();
        if (!lock.tryLock()) {
            return false;
        }
        try {
            if (!createRegistryClient(discoveryProcessor, discoveryDO)) {
                return true;
            }
            forEachSelector(discoveryDO, discoveryProcessor::createProxySelector);
        } finally {
            lock.unlock();
        }
        // every watch was started, so the registry can be read again
        forEachSelector(discoveryDO, (discoveryHandlerDTO, proxySelectorDTO) ->
                retryTransaction.executeWithoutResult(status -> discoveryProcessor.fetchAll(discoveryHandlerDTO, proxySelectorDTO)));
        return true;
    }

    private boolean createRegistryClient(final DiscoveryProcessor discoveryProcessor, final DiscoveryDO discoveryDO) {
        try {
            discoveryProcessor.createDiscovery(discoveryDO);
            discoveryProcessor.setRecoveryListener(discoveryDO.getId(), () -> syncRetryer.retryNow(discoveryDO.getId()));
            return true;
        } catch (ShenyuException e) {
            if (DiscoveryMode.EUREKA.name().equalsIgnoreCase(discoveryDO.getDiscoveryType())) {
                // The non-singleton Eureka client was closed on initialization failure.
                throw e;
            }
            LOG.error("shenyu discovery {} cannot create its registry client, stop retrying", discoveryDO.getId(), e);
            return false;
        }
    }

    @Override
    public List<DiscoveryVO> listAllData() {
        Map<String, List<DiscoveryHandlerVO>> discoveryHandlerMap = handlersByDiscovery(discoveryHandlerMapper.selectAll());
        Map<String, DiscoveryRelVO> discoveryRelMap = discoveryRelMapper
                .selectAll()
                .stream()
                .map(DiscoveryTransfer.INSTANCE::mapToVo)
                .collect(Collectors.toMap(DiscoveryRelVO::getDiscoveryHandlerId, x -> x));
        return discoveryMapper
                .selectAll()
                .stream()
                .map(x -> toExportedDiscovery(x, discoveryHandlerMap, discoveryRelMap))
                .collect(Collectors.toList());
    }
    
    @Override
    public List<DiscoveryVO> listAllDataByNamespaceId(final String namespaceId) {
        List<DiscoveryDO> discoveryDOList = discoveryMapper
                .selectAllByNamespaceId(namespaceId);
        if (CollectionUtils.isEmpty(discoveryDOList)) {
            return Lists.newArrayList();
        }
        
        Set<String> discoveryIdSet = discoveryDOList.stream().map(DiscoveryDO::getId).collect(Collectors.toSet());
        
        List<DiscoveryHandlerDO> discoveryHandlerDOList = discoveryHandlerMapper
                .selectByDiscoveryIds(Lists.newArrayList(discoveryIdSet));
        
        Map<String, List<DiscoveryHandlerVO>> discoveryHandlerMap = Collections.emptyMap();
        Map<String, DiscoveryRelVO> discoveryRelMap = Collections.emptyMap();
        if (CollectionUtils.isNotEmpty(discoveryHandlerDOList)) {
            discoveryHandlerMap = handlersByDiscovery(discoveryHandlerDOList);
            discoveryRelMap = discoveryRelMapper
                    .selectAll()
                    .stream()
                    .map(DiscoveryTransfer.INSTANCE::mapToVo)
                    .collect(Collectors.toMap(DiscoveryRelVO::getDiscoveryHandlerId, x -> x));
        }
        final Map<String, List<DiscoveryHandlerVO>> finalDiscoveryHandlerMap = discoveryHandlerMap;
        final Map<String, DiscoveryRelVO> finalDiscoveryRelMap = discoveryRelMap;
        return discoveryDOList
                .stream()
                .map(x -> toExportedDiscovery(x, finalDiscoveryHandlerMap, finalDiscoveryRelMap))
                .collect(Collectors.toList());
    }

    /**
     * Groups the handler rows by the discovery they belong to. A discovery is registered once for a plugin and is
     * shared by every proxy selector that references it, and each of them has its own handler row.
     *
     * @param discoveryHandlerDOList the handler rows to export
     * @return the handler rows of each discovery, in the order the mapper returns them
     */
    private static Map<String, List<DiscoveryHandlerVO>> handlersByDiscovery(final List<DiscoveryHandlerDO> discoveryHandlerDOList) {
        return discoveryHandlerDOList
                .stream()
                .map(DiscoveryTransfer.INSTANCE::mapToVo)
                .filter(handler -> Objects.nonNull(handler.getDiscoveryId()))
                .collect(Collectors.groupingBy(DiscoveryHandlerVO::getDiscoveryId));
    }

    /**
     * Builds the exported view of a discovery. The export carries every handler row with the relation of it, so
     * that the import can bind each proxy selector again; a handler without a relation has a null entry. The single
     * handler and relation are the first pair, for readers of the archive layout that has no lists.
     *
     * @param discovery the discovery to export
     * @param discoveryHandlerMap the handler rows of each discovery
     * @param discoveryRelMap the relation of each handler row
     * @return the exported discovery
     */
    private static DiscoveryVO toExportedDiscovery(final DiscoveryDO discovery, final Map<String, List<DiscoveryHandlerVO>> discoveryHandlerMap,
                                                   final Map<String, DiscoveryRelVO> discoveryRelMap) {
        DiscoveryVO discoveryVO = DiscoveryTransfer.INSTANCE.mapToVo(discovery);
        List<DiscoveryHandlerVO> handlerList = discoveryHandlerMap.getOrDefault(discoveryVO.getId(), Collections.emptyList());
        List<DiscoveryRelVO> relList = handlerList
                .stream()
                .map(handler -> discoveryRelMap.get(handler.getId()))
                .collect(Collectors.toList());
        discoveryVO.setDiscoveryHandlerList(handlerList);
        discoveryVO.setDiscoveryRelList(relList);
        if (CollectionUtils.isEmpty(handlerList)) {
            discoveryVO.setDiscoveryHandler(new DiscoveryHandlerVO());
            return discoveryVO;
        }
        discoveryVO.setDiscoveryHandler(handlerList.get(0));
        // the single relation of the previous layout is an empty object when the first handler has none
        discoveryVO.setDiscoveryRel(Objects.requireNonNullElse(relList.get(0), new DiscoveryRelVO()));
        return discoveryVO;
    }
    
    @Override
    public DiscoveryHandlerDTO findDiscoveryHandlerBySelectorId(final String selectorId) {
        DiscoveryHandlerDO discoveryHandlerDO = discoveryHandlerMapper.selectBySelectorId(selectorId);
        return DiscoveryTransfer.INSTANCE.mapToDTO(discoveryHandlerDO);
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public String registerDefaultDiscovery(final String selectorId, final String pluginName, final String namespaceId) {
        // Use the same selector lock as configured discovery registration, across Admin processes.
        SelectorDO selector = selectorMapper.selectByIdForUpdate(selectorId);
        PluginDO plugin = pluginMapper.selectByName(pluginName);
        if (Objects.isNull(plugin) || Objects.isNull(selector) || !Objects.equals(namespaceId, selector.getNamespaceId())
                || !Objects.equals(plugin.getId(), selector.getPluginId())) {
            throw new ShenyuException("cannot register local discovery for selector " + selectorId);
        }
        DiscoveryHandlerDO discoveryHandlerDB = discoveryHandlerMapper.selectBySelectorIdForUpdate(selectorId);
        if (Objects.nonNull(discoveryHandlerDB)) {
            DiscoveryDO discovery = discoveryMapper.selectByIdForUpdate(discoveryHandlerDB.getDiscoveryId());
            return Objects.nonNull(discovery) && DiscoveryMode.LOCAL.name().equalsIgnoreCase(discovery.getDiscoveryType())
                    ? discoveryHandlerDB.getId() : null;
        }
        DiscoveryDO discoveryDO = new DiscoveryDO();
        String discoveryId = UUIDUtils.getInstance().generateShortUuid();
        discoveryDO.setDiscoveryName(pluginName + "_default_discovery");
        discoveryDO.setDiscoveryLevel(DiscoveryLevel.SELECTOR.getCode());
        discoveryDO.setPluginName(pluginName);
        discoveryDO.setDiscoveryType(DiscoveryMode.LOCAL.name().toLowerCase());
        discoveryDO.setId(discoveryId);
        discoveryDO.setNamespaceId(namespaceId);
        discoveryMapper.insertSelective(discoveryDO);
        DiscoveryHandlerDO discoveryHandlerDO = new DiscoveryHandlerDO();
        String discoveryHandlerId = UUIDUtils.getInstance().generateShortUuid();
        discoveryHandlerDO.setId(discoveryHandlerId);
        discoveryHandlerDO.setDiscoveryId(discoveryId);
        discoveryHandlerDO.setHandler("{}");
        discoveryHandlerDO.setProps("{}");
        discoveryHandlerMapper.insertSelective(discoveryHandlerDO);
        DiscoveryRelDO discoveryRelDO = new DiscoveryRelDO();
        String discoveryRelId = UUIDUtils.getInstance().generateShortUuid();
        discoveryRelDO.setDiscoveryHandlerId(discoveryHandlerId);
        discoveryRelDO.setId(discoveryRelId);
        discoveryRelDO.setSelectorId(selectorId);
        discoveryRelDO.setPluginName(pluginName);
        discoveryRelMapper.insertSelective(discoveryRelDO);
        return discoveryHandlerId;
    }

    private boolean isDefaultLocalDiscovery(final DiscoveryDO discovery, final String pluginName) {
        return Objects.nonNull(discovery) && DiscoveryMode.LOCAL.name().equalsIgnoreCase(discovery.getDiscoveryType())
                && DiscoveryLevel.SELECTOR.getCode().equals(discovery.getDiscoveryLevel())
                && (pluginName + "_default_discovery").equals(discovery.getDiscoveryName());
    }

    @Override
    @Transactional(rollbackFor = Exception.class)
    public ConfigImportResult importData(final List<DiscoveryDTO> discoveryList) {
        if (CollectionUtils.isEmpty(discoveryList)) {
            return ConfigImportResult.success();
        }

        Map<String, List<DiscoveryDO>> pluginDiscoveryMap = discoveryMapper
                .selectAll()
                .stream()
                .collect(Collectors.groupingBy(DiscoveryDO::getPluginName));
        int successCount = 0;
        StringBuilder errorMsgBuilder = new StringBuilder();
        for (DiscoveryDTO discoveryDTO : discoveryList) {
            String pluginName = discoveryDTO.getPluginName();
            String discoveryName = discoveryDTO.getName();
            Set<String> existDiscoveryNameSet = pluginDiscoveryMap
                    .getOrDefault(pluginName, Lists.newArrayList())
                    .stream()
                    .map(DiscoveryDO::getDiscoveryName)
                    .collect(Collectors.toSet());
            if (existDiscoveryNameSet.contains(discoveryName)) {
                errorMsgBuilder
                        .append(discoveryName)
                        .append(",");
                continue;
            }
            String discoveryId = UUIDUtils.getInstance().generateShortUuid();
            discoveryDTO.setId(discoveryId);
            create(discoveryDTO);
            successCount++;

            // import discovery handler data and discovery rel data, every row of a discovery that proxy selectors share
            for (DiscoveryHandlerDTO discoveryHandlerDTO : exportedHandlers(discoveryDTO)) {
                DiscoveryHandlerDO discoveryHandlerDO = DiscoveryTransfer.INSTANCE.mapToDO(discoveryHandlerDTO);
                discoveryHandlerDO.setDiscoveryId(discoveryId);
                discoveryHandlerMapper.insertSelective(discoveryHandlerDO);
            }
            for (DiscoveryRelDTO discoveryRelDTO : exportedRelations(discoveryDTO)) {
                // the archive holds null where a handler has no relation
                if (Objects.nonNull(discoveryRelDTO)) {
                    discoveryRelMapper.insertSelective(DiscoveryTransfer.INSTANCE.mapToDO(discoveryRelDTO));
                }
            }
        }

        if (StringUtils.isNotEmpty(errorMsgBuilder)) {
            errorMsgBuilder.setLength(errorMsgBuilder.length() - 1);
            return ConfigImportResult
                    .fail(successCount, "import fail discovery: " + errorMsgBuilder);
        }
        return ConfigImportResult.success(successCount);
    }
    
    @Override
    @Transactional(rollbackFor = Exception.class)
    public ConfigImportResult importData(final String namespace, final List<DiscoveryDTO> discoveryList, final ConfigsImportContext context) {
        if (CollectionUtils.isEmpty(discoveryList)) {
            return ConfigImportResult.success();
        }
        Map<String, String> discoveryHandlerIdMapping = context.getDiscoveryHandlerIdMapping();
        Map<String, Set<String>> pluginDiscoveryMap = discoveryMapper
                .selectAllByNamespaceId(namespace)
                .stream()
                .collect(Collectors.groupingBy(DiscoveryDO::getPluginName,
                        Collectors.mapping(DiscoveryDO::getDiscoveryName, Collectors.toSet())));
        Map<String, Map<String, String>> importedHandlerIdMap = Maps.newHashMap();
        int successCount = 0;
        StringBuilder errorMsgBuilder = new StringBuilder();
        for (DiscoveryDTO discoveryDTO : discoveryList) {
            String pluginName = discoveryDTO.getPluginName();
            String discoveryName = discoveryDTO.getName();
            Set<String> existDiscoveryNameSet = pluginDiscoveryMap.computeIfAbsent(pluginName, key -> new HashSet<>());
            Map<String, String> importedHandlerIds = importedHandlerIdMap.computeIfAbsent(pluginName, key -> Maps.newHashMap());
            if (existDiscoveryNameSet.contains(discoveryName)) {
                errorMsgBuilder
                        .append(discoveryName)
                        .append(",");
                String importedHandlerId = importedHandlerIds.get(discoveryName);
                if (Objects.nonNull(importedHandlerId)) {
                    // the upstream rows of every handler of the discovery are attached to the handler imported first
                    exportedHandlers(discoveryDTO).forEach(handler -> discoveryHandlerIdMapping.put(handler.getId(), importedHandlerId));
                }
                continue;
            }
            String discoveryId = UUIDUtils.getInstance().generateShortUuid();
            discoveryDTO.setId(discoveryId);
            discoveryDTO.setNamespaceId(namespace);
            if (Objects.isNull(create(discoveryDTO))) {
                continue;
            }
            existDiscoveryNameSet.add(discoveryName);
            successCount++;
            
            // import discovery handler data and discovery rel data, every row of a discovery that proxy selectors share
            String discoveryHandlerId = importBindings(discoveryDTO, discoveryName, context);
            if (Objects.nonNull(discoveryHandlerId)) {
                importedHandlerIds.put(discoveryName, discoveryHandlerId);
            }
        }
        
        if (StringUtils.isNotEmpty(errorMsgBuilder)) {
            errorMsgBuilder.setLength(errorMsgBuilder.length() - 1);
            return ConfigImportResult
                    .fail(successCount, "import fail discovery: " + errorMsgBuilder);
        }
        return ConfigImportResult.success(successCount);
    }

    /**
     * The handler rows an archived discovery carries: every entry of its handler list, or the single handler of an
     * archive written before the list existed.
     *
     * @param discoveryDTO the archived discovery
     * @return the handler rows to import
     */
    private static List<DiscoveryHandlerDTO> exportedHandlers(final DiscoveryDTO discoveryDTO) {
        if (CollectionUtils.isNotEmpty(discoveryDTO.getDiscoveryHandlerList())) {
            return discoveryDTO.getDiscoveryHandlerList().stream().filter(Objects::nonNull).collect(Collectors.toList());
        }
        return Objects.isNull(discoveryDTO.getDiscoveryHandler()) ? Collections.emptyList() : Collections.singletonList(discoveryDTO.getDiscoveryHandler());
    }

    /**
     * The relation rows an archived discovery carries, in the order of {@link #exportedHandlers}: every entry of its
     * relation list, or the single relation of an archive written before the list existed. A relation belongs to the
     * handler at its position; {@link #exportedHandlers} leaves out a handler the archive leaves empty, so the
     * relation at that position is left out with it.
     *
     * @param discoveryDTO the archived discovery
     * @return the relation rows to import, one for each handler row, null where the handler has no relation
     */
    private static List<DiscoveryRelDTO> exportedRelations(final DiscoveryDTO discoveryDTO) {
        List<DiscoveryHandlerDTO> handlerList = discoveryDTO.getDiscoveryHandlerList();
        if (CollectionUtils.isNotEmpty(handlerList)) {
            if (Objects.isNull(discoveryDTO.getDiscoveryRelList())) {
                return Collections.emptyList();
            }
            List<DiscoveryRelDTO> relList = discoveryDTO.getDiscoveryRelList();
            List<DiscoveryRelDTO> relationsOfHandlers = new ArrayList<>(relList.size());
            for (int i = 0; i < relList.size(); i++) {
                if (i >= handlerList.size() || Objects.nonNull(handlerList.get(i))) {
                    relationsOfHandlers.add(relList.get(i));
                }
            }
            return relationsOfHandlers;
        }
        return Objects.isNull(discoveryDTO.getDiscoveryRel()) ? Collections.emptyList() : Collections.singletonList(discoveryDTO.getDiscoveryRel());
    }

    /**
     * Imports every handler row of the discovery and, for each of them, the relation that binds its proxy selector.
     *
     * @param discoveryDTO the archived discovery
     * @param discoveryName the discovery name, for the log
     * @param context the import context that receives the handler id mapping
     * @return the id of the first imported handler, or null when the discovery has none
     */
    private String importBindings(final DiscoveryDTO discoveryDTO, final String discoveryName, final ConfigsImportContext context) {
        List<DiscoveryHandlerDTO> handlerList = exportedHandlers(discoveryDTO);
        List<DiscoveryRelDTO> relList = exportedRelations(discoveryDTO);
        int bindingCount = Math.max(handlerList.size(), relList.size());
        String firstHandlerId = null;
        for (int i = 0; i < bindingCount; i++) {
            String discoveryHandlerId = i < handlerList.size() ? importDiscoveryHandler(handlerList.get(i), discoveryDTO, context) : null;
            if (i == 0) {
                firstHandlerId = discoveryHandlerId;
            }
            if (i < relList.size() && Objects.nonNull(relList.get(i))) {
                importRelation(relList.get(i), discoveryHandlerId, discoveryName, context);
            }
        }
        return firstHandlerId;
    }

    private String importDiscoveryHandler(final DiscoveryHandlerDTO discoveryHandlerDTO, final DiscoveryDTO discoveryDTO,
                                          final ConfigsImportContext context) {
        DiscoveryHandlerDO discoveryHandlerDO = DiscoveryTransfer.INSTANCE.mapToDO(discoveryHandlerDTO);
        discoveryHandlerDO.setDiscoveryId(discoveryDTO.getId());
        String discoveryHandlerId = UUIDUtils.getInstance().generateShortUuid();
        context.getDiscoveryHandlerIdMapping().put(discoveryHandlerDO.getId(), discoveryHandlerId);
        discoveryHandlerDO.setId(discoveryHandlerId);
        discoveryHandlerMapper.insertSelective(discoveryHandlerDO);
        return discoveryHandlerId;
    }

    /**
     * Imports the relation of one imported handler. The relation is skipped when its handler was not imported or
     * when the selector or proxy selector it refers to was not imported into the namespace.
     *
     * @param discoveryRelDTO the archived relation
     * @param discoveryHandlerId the id the handler was imported with, or null when it was not imported
     * @param discoveryName the discovery name, for the log
     * @param context the import context with the selector and proxy selector id mappings
     */
    private void importRelation(final DiscoveryRelDTO discoveryRelDTO, final String discoveryHandlerId, final String discoveryName,
                                final ConfigsImportContext context) {
        DiscoveryRelDO discoveryRelDO = DiscoveryTransfer.INSTANCE.mapToDO(discoveryRelDTO);
        discoveryRelDO.setDiscoveryHandlerId(discoveryHandlerId);
        // rels created for a TCP proxy selector store an empty selector_id ('' in the
        // database, not NULL), so only a non-blank reference is a remappable target;
        // blank references keep their exported shape
        String remappedSelectorId = StringUtils.isBlank(discoveryRelDO.getSelectorId())
                ? discoveryRelDO.getSelectorId() : context.getSelectorIdMapping().get(discoveryRelDO.getSelectorId());
        String remappedProxySelectorId = StringUtils.isBlank(discoveryRelDO.getProxySelectorId())
                ? discoveryRelDO.getProxySelectorId() : context.getProxySelectorIdMapping().get(discoveryRelDO.getProxySelectorId());
        boolean selectorReferenceLost = StringUtils.isNotBlank(discoveryRelDO.getSelectorId()) && Objects.isNull(remappedSelectorId);
        boolean proxySelectorReferenceLost = StringUtils.isNotBlank(discoveryRelDO.getProxySelectorId()) && Objects.isNull(remappedProxySelectorId);
        if (Objects.isNull(discoveryHandlerId) || selectorReferenceLost || proxySelectorReferenceLost) {
            // the relation's target was not imported into this namespace; skip it instead
            // of persisting a row whose selector/proxy-selector reference was nulled by remapping
            LOG.warn("skip discovery rel of discovery [{}]: referenced selector/proxy selector was not imported", discoveryName);
            return;
        }
        discoveryRelDO.setSelectorId(remappedSelectorId);
        discoveryRelDO.setProxySelectorId(remappedProxySelectorId);
        discoveryRelDO.setId(UUIDUtils.getInstance().generateShortUuid());
        discoveryRelMapper.insertSelective(discoveryRelDO);
    }
}

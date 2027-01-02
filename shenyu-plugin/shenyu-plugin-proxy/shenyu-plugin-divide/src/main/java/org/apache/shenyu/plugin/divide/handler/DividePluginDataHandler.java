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

package org.apache.shenyu.plugin.divide.handler;

import com.google.common.collect.ForwardingMap;
import org.apache.shenyu.common.config.contract.ConfigurationContractRegistry;
import org.apache.shenyu.common.config.contract.ConfigurationScope;
import org.apache.shenyu.common.config.contract.ConfigurationValidation;
import org.apache.shenyu.common.config.contract.ConfigurationValidationException;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.canary.CanaryConfig;
import org.apache.shenyu.common.dto.convert.rule.canary.CanaryConfigValidator;
import org.apache.shenyu.common.dto.convert.rule.impl.DivideRuleHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonHandleCache;
import org.apache.shenyu.plugin.base.cache.DivideEligibilityEvidence;
import org.apache.shenyu.plugin.base.cache.MetaDataCache;
import org.apache.shenyu.plugin.base.circuitbreaker.UpstreamCircuitBreaker;
import org.apache.shenyu.plugin.base.condition.data.ParameterDataFactory;
import org.apache.shenyu.plugin.base.condition.judge.PredicateJudgeFactory;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.base.utils.BeanHolder;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.base.utils.UpstreamRoutingContext;
import org.apache.shenyu.plugin.divide.DivideProfileRoutes;

import java.io.Serial;
import java.io.Serializable;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.function.Supplier;

/**
 * The type Divide plugin data handler.
 */
public class DividePluginDataHandler implements PluginDataHandler {
    
    public static final Supplier<CommonHandleCache<String, DivideRuleHandle>> CACHED_HANDLE = new BeanHolder<>(CommonHandleCache::new);
    
    private final DivideEligibilityEvidence evidence;

    private final DivideProfileRoutes profileRoutes;

    private final UpstreamCircuitBreaker circuitBreaker;

    private final DivideStreamRetirement streamRetirement;

    public DividePluginDataHandler() {
        this(null, UpstreamCircuitBreaker.getInstance());
    }

    public DividePluginDataHandler(final DivideEligibilityEvidence evidence) {
        this(evidence, Objects.isNull(evidence) ? UpstreamCircuitBreaker.getInstance() : evidence.getBreaker());
    }

    /**
     * Create a handler bound to the gateway's breaker so selector deletion can retire
     * the breaker state that belongs to the deleted selector.
     *
     * @param evidence optional diagnostic store
     * @param circuitBreaker the gateway's upstream circuit breaker
     */
    public DividePluginDataHandler(final DivideEligibilityEvidence evidence, final UpstreamCircuitBreaker circuitBreaker) {
        this(evidence, DivideProfileRoutes.DEFAULT, circuitBreaker);
    }

    /**
     * Create a handler sharing the Divide plugin's routing policy and breaker.
     *
     * @param evidence optional diagnostic store
     * @param profileRoutes namespace profile policy
     * @param circuitBreaker the gateway's upstream circuit breaker
     */
    public DividePluginDataHandler(final DivideEligibilityEvidence evidence, final DivideProfileRoutes profileRoutes, final UpstreamCircuitBreaker circuitBreaker) {
        this(evidence, profileRoutes, circuitBreaker, null);
    }

    /**
     * Create a handler sharing the Divide plugin's routing policy, breaker, and optional stream retirement coordinator.
     *
     * @param evidence optional diagnostic store
     * @param profileRoutes namespace profile policy
     * @param circuitBreaker the gateway's upstream circuit breaker
     * @param streamRetirement optional stream retirement coordinator
     */
    public DividePluginDataHandler(final DivideEligibilityEvidence evidence, final DivideProfileRoutes profileRoutes,
                                   final UpstreamCircuitBreaker circuitBreaker, final DivideStreamRetirement streamRetirement) {
        this.evidence = evidence;
        this.profileRoutes = Objects.requireNonNull(profileRoutes);
        this.circuitBreaker = Objects.requireNonNull(circuitBreaker);
        this.streamRetirement = streamRetirement;
    }

    @Override
    public void handlerPlugin(final PluginData pluginData) {
        if (Objects.isNull(pluginData)) {
            return;
        }
        if (Boolean.FALSE.equals(pluginData.getEnabled())) {
            if (Objects.isNull(streamRetirement)) {
                profileRoutes.remove(pluginData);
            } else {
                streamRetirement.pluginWithdrawn(pluginData.getNamespaceId(), () -> profileRoutes.remove(pluginData));
            }
            return;
        }
        if (Objects.isNull(streamRetirement)) {
            profileRoutes.update(pluginData);
        } else {
            streamRetirement.pluginUpdated(pluginData, () -> profileRoutes.update(pluginData));
        }
    }

    @Override
    public void removePlugin(final PluginData pluginData) {
        if (Objects.isNull(streamRetirement) || Objects.isNull(pluginData)) {
            profileRoutes.remove(pluginData);
        } else {
            streamRetirement.pluginWithdrawn(pluginData.getNamespaceId(), () -> profileRoutes.remove(pluginData));
        }
    }

    @Override
    public void onPluginSnapshotAbsent(final String namespaceId) {
        if (Objects.nonNull(streamRetirement)) {
            streamRetirement.pluginWithdrawn(namespaceId);
        }
    }

    /**
     * Resolve the immutable retry partition for the labels actually selected by Divide.
     *
     * @param selectorId matched selector
     * @param labels selected labels, including a possible Stable fallback
     * @return a reusable partition, or a snapshot of labels supplied or changed at runtime
     */
    public static UpstreamRoutingContext routingContext(final String selectorId, final Map<String, String> labels) {
        if (labels instanceof SyncedLabels synced && synced.context.matches(selectorId, synced.delegate())) {
            return synced.context;
        }
        return new UpstreamRoutingContext(selectorId, labels);
    }

    @Override
    public void handlerSelector(final SelectorData selectorData) {
        if (Objects.isNull(selectorData) || Objects.isNull(selectorData.getId())) {
            return;
        }
        profileRoutes.registerSelector(selectorData.getId());
        // the update is also need to clean, but there is no way to
        // distinguish between crate and update, so it is always clean
        MetaDataCache.getInstance().clean();
        if (!selectorData.getContinued()) {
            CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(selectorData.getId(), Constants.DEFAULT_RULE), DivideRuleHandle.newInstance());
        }
        if (Objects.nonNull(streamRetirement)) {
            streamRetirement.selectorUpdated(selectorData);
        }
    }

    @Override
    public void removeSelector(final SelectorData selectorData) {
        String selector = selectorData.getId();
        profileRoutes.removeSelector(selector);
        UpstreamCacheManager.getInstance().removeLabelSubsets(selector);
        if (Objects.isNull(evidence)) {
            UpstreamCacheManager.getInstance().removeByKey(selector);
        } else {
            evidence.apply(null, selector, List.of(), () -> UpstreamCacheManager.getInstance().removeByKey(selector));
        }
        circuitBreaker.resetSelector(selector);
        MetaDataCache.getInstance().clean();
        CACHED_HANDLE.get().removeHandle(CacheKeyUtils.INST.getKey(selector, Constants.DEFAULT_RULE));
        if (Objects.nonNull(streamRetirement)) {
            streamRetirement.selectorRemoved(selectorData);
        }
    }

    @Override
    public synchronized void handlerRule(final RuleData ruleData) {
        String previous = profileRoutes.movedFrom(ruleData);
        if (Objects.nonNull(previous)) {
            RuleData old = RuleData.builder().id(ruleData.getId()).selectorId(previous)
                    .pluginName(ruleData.getPluginName()).namespaceId(ruleData.getNamespaceId()).build();
            // A delta upserts the new selector bucket only. Retire the old matcher, handle and label owner together.
            DivideRuleHandle retained = CACHED_HANDLE.get().obtainHandle(CacheKeyUtils.INST.getKey(old));
            BaseDataCache.getInstance().removeRuleData(old);
            removeRule(old);
            if (Objects.isNull(ruleData.getHandle())) {
                if (Objects.isNull(retained) || Objects.isNull(retained.getCanary()) || !retained.getCanary().isEnabled()) {
                    profileRoutes.ruleChanged(ruleData, true);
                } else {
                    applyRule(ruleData, retained);
                }
                notifyRuleRetirement(ruleData);
                return;
            }
        }
        Optional.ofNullable(ruleData.getHandle()).ifPresent(s -> {
            DivideRuleHandle divideRuleHandle;
            try {
                ConfigurationValidation validation = ConfigurationContractRegistry.shared().validate("divide", ConfigurationScope.RULE, "1", s);
                if (validation.status() == ConfigurationValidation.Status.INVALID) {
                    throw new ConfigurationValidationException(validation);
                }
                divideRuleHandle = s.isBlank() ? DivideRuleHandle.newInstance() : CanaryConfigValidator.parseHandle(s);
                if (Objects.nonNull(divideRuleHandle.getCanary())) {
                    try {
                        CanaryConfigValidator.validateExtensions(divideRuleHandle.getCanary(),
                                ParameterDataFactory::newInstance, PredicateJudgeFactory::newInstance);
                    } catch (RuntimeException error) {
                        throw ConfigurationValidationException.bindingUnavailable("divide", ConfigurationScope.RULE, "canary");
                    }
                }
            } catch (IllegalArgumentException ex) {
                profileRoutes.ruleChanged(ruleData, true);
                throw ex;
            }
            applyRule(ruleData, divideRuleHandle);
        });
        notifyRuleRetirement(ruleData);
    }

    private void notifyRuleRetirement(final RuleData ruleData) {
        if (Objects.nonNull(streamRetirement)) {
            streamRetirement.ruleUpdated(ruleData);
        }
    }

    private void applyRule(final RuleData ruleData, final DivideRuleHandle divideRuleHandle) {
        CanaryConfig config = divideRuleHandle.getCanary();
        profileRoutes.ruleChanged(ruleData, Objects.nonNull(config) && config.isEnabled());
        String key = CacheKeyUtils.INST.getKey(ruleData);
        if (Objects.nonNull(config)) {
            String selectorId = ruleData.getSelectorId();
            UpstreamCacheManager.getInstance().registerLabelSubsets(selectorId, key, List.of(config.getStableLabels(), config.getCanaryLabels()));
            config.setStableLabels(new SyncedLabels(selectorId, config.getStableLabels()));
            config.setCanaryLabels(new SyncedLabels(selectorId, config.getCanaryLabels()));
        } else {
            UpstreamCacheManager.getInstance().unregisterLabelSubsets(ruleData.getSelectorId(), key);
        }
        CACHED_HANDLE.get().cachedHandle(key, divideRuleHandle);
        // the update is also need to clean, but there is no way to
        // distinguish between crate and update, so it is always clean
        MetaDataCache.getInstance().clean();
    }

    @Override
    public synchronized void removeRule(final RuleData ruleData) {
        profileRoutes.ruleChanged(ruleData, false);
        String key = CacheKeyUtils.INST.getKey(ruleData);
        UpstreamCacheManager.getInstance().unregisterLabelSubsets(ruleData.getSelectorId(), key);
        CACHED_HANDLE.get().removeHandle(key);
        MetaDataCache.getInstance().clean();
        if (Objects.nonNull(streamRetirement)) {
            streamRetirement.ruleRemoved(ruleData);
        }
    }

    @Override
    public String pluginNamed() {
        return PluginEnum.DIVIDE.getName();
    }

    // Keep the prepared snapshot on the rule itself. Custom decision services still see
    // a mutable Map, including its live entry/key/value views. The snapshot never holds that map.
    private static final class SyncedLabels extends ForwardingMap<String, String> implements Serializable {

        @Serial
        private static final long serialVersionUID = 1L;

        private final Map<String, String> labels;

        private final UpstreamRoutingContext context;

        private SyncedLabels(final String selectorId, final Map<String, String> labels) {
            // A sync delta may move an existing handle to another selector without replacing its labels.
            this.labels = labels instanceof SyncedLabels synced ? synced.delegate() : labels;
            this.context = new UpstreamRoutingContext(selectorId, this.labels);
        }

        @Serial
        private Object writeReplace() {
            return labels;
        }

        @Override
        protected Map<String, String> delegate() {
            return labels;
        }
    }
}

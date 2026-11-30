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

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.canary.CanaryConfigValidator;
import org.apache.shenyu.common.dto.convert.rule.impl.DivideRuleHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.plugin.base.cache.BaseDataCache;
import org.apache.shenyu.plugin.base.cache.CommonHandleCache;
import org.apache.shenyu.plugin.base.cache.DivideEligibilityEvidence;
import org.apache.shenyu.plugin.base.cache.MetaDataCache;
import org.apache.shenyu.plugin.base.condition.data.ParameterDataFactory;
import org.apache.shenyu.plugin.base.condition.judge.PredicateJudgeFactory;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.base.utils.BeanHolder;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.divide.DivideProfileRoutes;

import java.util.List;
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

    public DividePluginDataHandler() {
        this(null);
    }

    public DividePluginDataHandler(final DivideEligibilityEvidence evidence) {
        this(evidence, DivideProfileRoutes.DEFAULT);
    }

    public DividePluginDataHandler(final DivideEligibilityEvidence evidence, final DivideProfileRoutes profileRoutes) {
        this.evidence = evidence;
        this.profileRoutes = profileRoutes;
    }

    @Override
    public void handlerPlugin(final PluginData pluginData) {
        profileRoutes.update(pluginData);
    }

    @Override
    public void removePlugin(final PluginData pluginData) {
        profileRoutes.remove(pluginData);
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
    }

    @Override
    public void removeSelector(final SelectorData selectorData) {
        profileRoutes.removeSelector(selectorData.getId());
        UpstreamCacheManager.getInstance().removeLabelSubsets(selectorData.getId());
        String selector = selectorData.getId();
        if (Objects.isNull(evidence)) {
            UpstreamCacheManager.getInstance().removeByKey(selector);
        } else {
            evidence.apply(null, selector, List.of(), () -> UpstreamCacheManager.getInstance().removeByKey(selector));
        }
        MetaDataCache.getInstance().clean();
        CACHED_HANDLE.get().removeHandle(CacheKeyUtils.INST.getKey(selectorData.getId(), Constants.DEFAULT_RULE));
    }

    @Override
    public synchronized void handlerRule(final RuleData ruleData) {
        String previous = profileRoutes.movedFrom(ruleData);
        if (Objects.nonNull(previous)) {
            RuleData old = RuleData.builder().id(ruleData.getId()).selectorId(previous).pluginName(ruleData.getPluginName()).build();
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
                return;
            }
        }
        Optional.ofNullable(ruleData.getHandle()).ifPresent(s -> {
            DivideRuleHandle divideRuleHandle;
            try {
                divideRuleHandle = s.isBlank() ? DivideRuleHandle.newInstance() : CanaryConfigValidator.parseHandle(s);
                if (Objects.nonNull(divideRuleHandle.getCanary())) {
                    CanaryConfigValidator.validateExtensions(divideRuleHandle.getCanary(),
                            ParameterDataFactory::newInstance, PredicateJudgeFactory::newInstance);
                }
            } catch (IllegalArgumentException ex) {
                profileRoutes.ruleChanged(ruleData, true);
                throw ex;
            }
            applyRule(ruleData, divideRuleHandle);
        });
    }

    private void applyRule(final RuleData ruleData, final DivideRuleHandle divideRuleHandle) {
        profileRoutes.ruleChanged(ruleData, Objects.nonNull(divideRuleHandle.getCanary()) && divideRuleHandle.getCanary().isEnabled());
        String key = CacheKeyUtils.INST.getKey(ruleData);
        if (Objects.nonNull(divideRuleHandle.getCanary())) {
            UpstreamCacheManager.getInstance().registerLabelSubsets(ruleData.getSelectorId(), key,
                    List.of(divideRuleHandle.getCanary().getStableLabels(), divideRuleHandle.getCanary().getCanaryLabels()));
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
    }

    @Override
    public String pluginNamed() {
        return PluginEnum.DIVIDE.getName();
    }

}

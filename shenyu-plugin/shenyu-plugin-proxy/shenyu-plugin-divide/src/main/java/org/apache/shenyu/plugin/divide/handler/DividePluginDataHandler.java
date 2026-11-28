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

import com.google.common.collect.MapMaker;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.canary.CanaryConfigValidator;
import org.apache.shenyu.common.dto.convert.rule.impl.DivideRuleHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.plugin.base.cache.CommonHandleCache;
import org.apache.shenyu.plugin.base.cache.MetaDataCache;
import org.apache.shenyu.plugin.base.condition.data.ParameterDataFactory;
import org.apache.shenyu.plugin.base.condition.judge.PredicateJudgeFactory;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.base.utils.BeanHolder;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.base.utils.UpstreamRoutingContext;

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
    
    // Weak identity keys follow the lifetime of the parsed rule. Values own defensive copies, so
    // retaining a partition for an in-flight retry cannot retain the original rule's label map.
    private static final Map<Map<String, String>, UpstreamRoutingContext> ROUTING_CONTEXTS = new MapMaker().weakKeys().makeMap();

    /**
     * Resolve the immutable retry partition for the labels actually selected by Divide.
     *
     * @param selectorId matched selector
     * @param labels selected labels, including a possible Stable fallback
     * @return a reusable partition, or a snapshot of labels supplied or changed at runtime
     */
    public static UpstreamRoutingContext routingContext(final String selectorId, final Map<String, String> labels) {
        UpstreamRoutingContext context = Objects.isNull(labels) ? null : ROUTING_CONTEXTS.get(labels);
        return Objects.nonNull(context) && context.matches(selectorId, labels) ? context : new UpstreamRoutingContext(selectorId, labels);
    }

    @Override
    public void handlerSelector(final SelectorData selectorData) {
        if (Objects.isNull(selectorData) || Objects.isNull(selectorData.getId())) {
            return;
        }
        // the update is also need to clean, but there is no way to
        // distinguish between crate and update, so it is always clean
        MetaDataCache.getInstance().clean();
        if (!selectorData.getContinued()) {
            CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(selectorData.getId(), Constants.DEFAULT_RULE), DivideRuleHandle.newInstance());
        }
    }

    @Override
    public void removeSelector(final SelectorData selectorData) {
        UpstreamCacheManager.getInstance().removeLabelSubsets(selectorData.getId());
        UpstreamCacheManager.getInstance().removeByKey(selectorData.getId());
        MetaDataCache.getInstance().clean();
        CACHED_HANDLE.get().removeHandle(CacheKeyUtils.INST.getKey(selectorData.getId(), Constants.DEFAULT_RULE));
    }

    @Override
    public void handlerRule(final RuleData ruleData) {
        Optional.ofNullable(ruleData.getHandle()).ifPresent(s -> {
            DivideRuleHandle divideRuleHandle = CanaryConfigValidator.parseHandle(s);
            if (Objects.nonNull(divideRuleHandle.getCanary())) {
                CanaryConfigValidator.validateExtensions(divideRuleHandle.getCanary(),
                        ParameterDataFactory::newInstance, PredicateJudgeFactory::newInstance);
            }
            String key = CacheKeyUtils.INST.getKey(ruleData);
            if (Objects.nonNull(divideRuleHandle.getCanary())) {
                List<Map<String, String>> predicates = List.of(divideRuleHandle.getCanary().getStableLabels(), divideRuleHandle.getCanary().getCanaryLabels());
                UpstreamCacheManager.getInstance().registerLabelSubsets(ruleData.getSelectorId(), key, predicates);
                predicates.forEach(labels -> ROUTING_CONTEXTS.put(labels, new UpstreamRoutingContext(ruleData.getSelectorId(), labels)));
            } else {
                UpstreamCacheManager.getInstance().unregisterLabelSubsets(ruleData.getSelectorId(), key);
            }
            CACHED_HANDLE.get().cachedHandle(key, divideRuleHandle);
            // the update is also need to clean, but there is no way to
            // distinguish between crate and update, so it is always clean
            MetaDataCache.getInstance().clean();
        });
    }

    @Override
    public void removeRule(final RuleData ruleData) {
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

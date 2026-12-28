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

package org.apache.shenyu.plugin.resilience4j.handler;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.Resilience4JHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.base.cache.CommonHandleCache;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.base.utils.BeanHolder;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.resilience4j.factory.Resilience4JRegistryFactory;

import java.util.function.Supplier;

/**
 * Resilience4J rule handle.
 */
public class Resilience4JHandler implements PluginDataHandler {

    public static final Supplier<CommonHandleCache<String, Resilience4JHandle>> CACHED_HANDLE = new BeanHolder<>(CommonHandleCache::new);
    
    @Override
    public void handlerSelector(final SelectorData selectorData) {
        String key = defaultRuleKey(selectorData);
        if (selectorData.getContinued()) {
            // a selector updated to continued no longer runs its default rule: drop the
            // handle and the limiter registered under the default key, as removeSelector does
            evict(key);
        } else {
            CACHED_HANDLE.get().cachedHandle(key, Resilience4JHandle.newDefaultInstance());
        }
    }
    
    @Override
    public void removeSelector(final SelectorData selectorData) {
        // the default rule of a non-continued selector registers a limiter under this key
        evict(defaultRuleKey(selectorData));
    }
    
    @Override
    public void handlerRule(final RuleData ruleData) {
        if (StringUtils.isBlank(ruleData.getHandle())) {
            // a cleared (null or blank) handle must evict the previous rule,
            // not leave it cached and enforcing (#7914)
            removeRule(ruleData);
            return;
        }
        String key = CacheKeyUtils.INST.getKey(ruleData);
        final Resilience4JHandle resilience4JHandle = GsonUtils.getInstance().fromJson(ruleData.getHandle(), Resilience4JHandle.class);
        // resetting the registry on every update is intentional: a rule change must
        // not keep breaker/bulkhead/limiter state built from the previous handle (#7914).
        // Replacing the handle and resetting under the key's lock (see Resilience4JPlugin)
        // keeps a request from registering an entry built from the previous handle again
        CACHED_HANDLE.get().getAllCache().compute(key, (cachedKey, previous) -> {
            Resilience4JRegistryFactory.remove(cachedKey);
            return resilience4JHandle;
        });
    }

    @Override
    public void removeRule(final RuleData ruleData) {
        evict(CacheKeyUtils.INST.getKey(ruleData));
    }

    @Override
    public String pluginNamed() {
        return PluginEnum.RESILIENCE4J.getName();
    }

    private static String defaultRuleKey(final SelectorData selectorData) {
        return CacheKeyUtils.INST.getKey(selectorData.getId(), Constants.DEFAULT_RULE);
    }

    private static void evict(final String key) {
        // remove the handle and reset the registry under the key's lock: a request registers its entries
        // under the same lock (see Resilience4JPlugin), so it either registers before this and is reset
        // here, or finds no handle afterwards and registers nothing
        CACHED_HANDLE.get().getAllCache().compute(key, (cachedKey, handle) -> {
            Resilience4JRegistryFactory.remove(cachedKey);
            return null;
        });
    }
}

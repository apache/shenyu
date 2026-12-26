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

package org.apache.shenyu.plugin.ai.prompt.handler;

import java.util.Map;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.convert.plugin.AiPromptConfig;
import org.apache.shenyu.common.dto.convert.rule.AiPromptHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.Singleton;
import org.apache.shenyu.plugin.ai.prompt.PromptGatewayRegistry;
import org.apache.shenyu.plugin.base.cache.CommonHandleCache;
import org.apache.shenyu.plugin.base.handler.PluginSnapshotDataHandler;
import org.apache.shenyu.plugin.base.utils.BeanHolder;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;

import java.util.Objects;
import java.util.Optional;
import java.util.function.Supplier;

/**
 * The type ai prompt plugin data subscriber.
 */
public class AiPromptPluginDataHandler implements PluginSnapshotDataHandler {

    public static final Supplier<CommonHandleCache<String, AiPromptHandle>> CACHED_HANDLE = new BeanHolder<>(CommonHandleCache::new);
    
    private final PromptGatewayRegistry registry;

    public AiPromptPluginDataHandler() {
        this(new PromptGatewayRegistry(Map.of()));
    }

    public AiPromptPluginDataHandler(final PromptGatewayRegistry registry) {
        this.registry = registry;
    }

    @Override
    public void removePlugin(final PluginData pluginData) {
        registry.remove(pluginData);
    }

    @Override
    public void handlerPlugin(final PluginData pluginData) {
        apply(pluginData, false);
    }

    @Override
    public void onPluginSnapshotAbsent(final String namespaceId) {
        registry.removeNamespace(namespaceId);
    }

    @Override
    public void handlerPluginSnapshot(final PluginData pluginData) {
        apply(pluginData, true);
    }

    private void apply(final PluginData pluginData, final boolean authoritative) {
        if (Objects.isNull(pluginData)) {
            return;
        }
        registry.install(pluginData, authoritative);
        if (pluginData.getEnabled()) {
            AiPromptConfig aiPromptConfig = GsonUtils.getInstance().fromJson(pluginData.getConfig(), AiPromptConfig.class);
            if (Objects.isNull(aiPromptConfig)) {
                return;
            }
            Singleton.INST.single(AiPromptConfig.class, aiPromptConfig);
        }
    }
    
    @Override
    public void handlerRule(final RuleData ruleData) {
        Optional.ofNullable(ruleData.getHandle()).ifPresent(s -> {
            AiPromptHandle aiPromptHandle = GsonUtils.getInstance().fromJson(s, AiPromptHandle.class);
            CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(ruleData), aiPromptHandle);
        });
    }

    @Override
    public void removeRule(final RuleData ruleData) {
        Optional.ofNullable(ruleData.getHandle()).ifPresent(s -> CACHED_HANDLE.get().removeHandle(CacheKeyUtils.INST.getKey(ruleData)));
    }

    @Override
    public String pluginNamed() {
        return PluginEnum.AI_PROMPT.getName();
    }
}

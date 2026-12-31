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

package org.apache.shenyu.plugin.grpc.handler;

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.plugin.GrpcRegisterConfig;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.Singleton;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.grpc.cache.ApplicationConfigCache;
import org.apache.shenyu.plugin.grpc.cache.GrpcClientCache;
import org.apache.shenyu.plugin.grpc.cache.GrpcRetirement;

import java.util.Objects;

/**
 * The type Grpc plugin data handler.
 */
public class GrpcPluginDataHandler implements PluginDataHandler {

    private final GrpcRetirement retirement;

    public GrpcPluginDataHandler() {
        this(null);
    }

    public GrpcPluginDataHandler(final GrpcRetirement retirement) {
        this.retirement = retirement;
    }

    @Override
    public void handlerPlugin(final PluginData pluginData) {
        if (Objects.isNull(pluginData)) {
            return;
        }
        if (!Boolean.TRUE.equals(pluginData.getEnabled())) {
            GrpcClientCache.setEnabled(false);
            return;
        }
        GrpcRegisterConfig config = GsonUtils.getInstance().fromJson(pluginData.getConfig(), GrpcRegisterConfig.class);
        if (Objects.nonNull(config) && !config.equals(Singleton.INST.get(GrpcRegisterConfig.class))) {
            Singleton.INST.single(GrpcRegisterConfig.class, config);
        }
        GrpcClientCache.configureRetirement(Objects.isNull(config) ? new GrpcRegisterConfig() : config);
        GrpcClientCache.setEnabled(true);
    }

    @Override
    public void removePlugin(final PluginData pluginData) {
        GrpcClientCache.removePlugin();
    }

    @Override
    public void handlerSelector(final SelectorData selectorData) {
        if (Objects.isNull(selectorData.getId())) {
            return;
        }
        if (!selectorData.getContinued()) {
            ApplicationConfigCache.getInstance().cacheRuleHandle(CacheKeyUtils.INST.getKey(selectorData.getId(), Constants.DEFAULT_RULE), "{}");
        }
        if (Objects.isNull(retirement)) {
            GrpcClientCache.initGrpcClient(selectorData.getId());
        } else {
            retirement.initialize(selectorData);
        }
    }

    @Override
    public void removeSelector(final SelectorData selectorData) {
        if (Objects.isNull(selectorData.getId())) {
            return;
        }
        ApplicationConfigCache.getInstance().invalidate(selectorData.getId());
    }

    @Override
    public void handlerRule(final RuleData ruleData) {
        ApplicationConfigCache.getInstance().cacheRuleHandle(ruleData.getId(), ruleData.getHandle());
    }

    @Override
    public void removeRule(final RuleData ruleData) {
        ApplicationConfigCache.getInstance().removeRuleHandle(ruleData.getId());
    }

    @Override
    public String pluginNamed() {
        return PluginEnum.GRPC.getName();
    }
}

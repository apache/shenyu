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

package org.apache.shenyu.plugin.jwt.handle;

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.Singleton;
import org.apache.shenyu.plugin.base.cache.CommonHandleCache;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.base.utils.BeanHolder;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.jwt.config.JwtConfig;
import org.apache.shenyu.plugin.jwt.rule.JwtRuleHandle;
import org.apache.shenyu.plugin.jwt.strategy.DefaultJwtPayloadParseStrategy;
import org.apache.shenyu.plugin.jwt.strategy.JwtPayloadParseStrategyFactory;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.function.Supplier;

/**
 * Configuration data of the jwt plugin.
 */
public class JwtPluginDataHandler implements PluginDataHandler {

    public static final Supplier<CommonHandleCache<String, JwtRuleHandle>> CACHED_HANDLE = new BeanHolder<>(CommonHandleCache::new);

    private static final Logger LOG = LoggerFactory.getLogger(JwtPluginDataHandler.class);

    @Override
    public void handlerPlugin(final PluginData pluginData) {
        if (Objects.isNull(pluginData)) {
            return;
        }
        Map<String, String> configMap = Optional.ofNullable(
                GsonUtils.getInstance().toObjectMap(pluginData.getConfig(), String.class))
                .orElse(Collections.emptyMap());
        String secretKey = Optional.ofNullable(configMap.get(Constants.SECRET_KEY)).orElse("");
        String handleType = Optional.ofNullable(configMap.get("handleType")).orElse(JwtPayloadParseStrategyFactory.DEFAULT_HANDLE_TYPE);
        JwtConfig jwtConfig = new JwtConfig();
        jwtConfig.setSecretKey(secretKey);
        jwtConfig.setHandleType(handleType);
        jwtConfig.setResourceMetadataUrl(configMap.get("resourceMetadataUrl"));
        Singleton.INST.single(JwtConfig.class, jwtConfig);
        // an explicitly disabled plugin handles no request, so its key is not reported (the seeded JWT plugin is disabled with a short key);
        // the flag is nullable, and a configuration delivered without it is reported like an enabled one
        if (!Boolean.FALSE.equals(pluginData.getEnabled())) {
            warnIfSecretKeyTooShort(secretKey, handleType);
        }
    }

    private void warnIfSecretKeyTooShort(final String secretKey, final String handleType) {
        // an empty key is answered by JwtPlugin itself; the key is never logged
        if (secretKey.isEmpty() || !usesDefaultParseStrategy(handleType) || DefaultJwtPayloadParseStrategy.verificationKey(secretKey).isPresent()) {
            return;
        }
        LOG.warn("JWT plugin secretKey has {} bytes in UTF-8, which jjwt rejects as too short for HMAC-SHA (RFC 7518 section 3.2 requires at least 256 bits); "
                + "the default strategy answers every token with 401 until a longer key is configured", secretKey.getBytes(StandardCharsets.UTF_8).length);
    }

    private boolean usesDefaultParseStrategy(final String handleType) {
        // the key length limit belongs to the default strategy, which the factory also uses for a blank handleType
        return StringUtils.isBlank(handleType) || JwtPayloadParseStrategyFactory.DEFAULT_HANDLE_TYPE.equals(handleType);
    }

    @Override
    public void removeRule(final RuleData ruleData) {
        CACHED_HANDLE.get().removeHandle(CacheKeyUtils.INST.getKey(ruleData));
    }

    @Override
    public void handlerRule(final RuleData ruleData) {
        Optional.ofNullable(ruleData.getHandle()).ifPresent(ruleHandle -> {
            JwtRuleHandle jwtRuleHandle = JwtRuleHandle.newInstance(ruleHandle);
            CACHED_HANDLE.get().cachedHandle(CacheKeyUtils.INST.getKey(ruleData), jwtRuleHandle);
        });
    }

    @Override
    public String pluginNamed() {
        return PluginEnum.JWT.getName();
    }
}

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

package org.apache.shenyu.plugin.ai.proxy.enhanced.handler;

import com.google.gson.JsonParseException;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.convert.rule.AiEvaluationRouteConfig;
import org.apache.shenyu.common.dto.convert.rule.AiProxyRuleOverrides;
import org.apache.shenyu.common.dto.convert.rule.AiProxyHandle;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiProxyApiKeyCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.evaluation.AiEvaluationSampler;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyConfigValidator;
import org.apache.shenyu.plugin.api.credential.PreparedOutboundCredential;
import org.apache.shenyu.plugin.base.cache.CommonHandleCache;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;

/**
 * this is ai proxy plugin handler.
 */
public class AiProxyPluginHandler implements PluginDataHandler {

    private static final Logger LOG = LoggerFactory.getLogger(AiProxyPluginHandler.class);

    private static final Set<String> VALIDATION_REASONS = Set.of("maxTokens.nonPositive", "temperature.notFinite", "temperature.negative",
            "baseUrl.invalidSyntax", "baseUrl.invalidEndpoint", "provider.unregistered", "protocol.unregistered");

    private final CommonHandleCache<String, AiProxyHandle> selectorCachedHandle = new CommonHandleCache<>();

    private final Map<String, String> warnedEvaluationRates = new ConcurrentHashMap<>();

    private final AiProxyProviderFactory providerFactory;

    private final AiProxyProtocolFactory protocolFactory;

    private final AiSelectorCredentials credentials;

    private volatile AiCommonConfig globalConfig;

    private final ConcurrentMap<String, PublishedRule> rules = new ConcurrentHashMap<>();

    /**
     * Create a handler without registries for programmatic compatibility.
     * Provider and protocol names are checked when requests are prepared.
     * Logs one warning per instance about the missing update-time name checks.
     * Use the registry constructor to also check names before publishing defaults.
     */
    public AiProxyPluginHandler() {
        credentials = null;
        providerFactory = null;
        protocolFactory = null;
        LOG.warn("AI proxy defaults validationMode=withoutRegistries; provider and protocol names are checked only when preparing requests");
    }

    /**
     * Create a handler that validates names against the runtime registries.
     *
     * @param providerFactory registered providers
     * @param protocolFactory registered protocols
     */
    public AiProxyPluginHandler(final AiProxyProviderFactory providerFactory, final AiProxyProtocolFactory protocolFactory) {
        this(providerFactory, protocolFactory, null);
    }

    /**
     * Create a handler with optional deployment-owned credential preparation.
     * @param providerFactory registered providers
     * @param protocolFactory registered protocols
     * @param credentials optional scoped credential registry
     */
    public AiProxyPluginHandler(final AiProxyProviderFactory providerFactory, final AiProxyProtocolFactory protocolFactory, final AiSelectorCredentials credentials) {
        this.credentials = credentials;
        this.providerFactory = Objects.requireNonNull(providerFactory, "providerFactory");
        this.protocolFactory = Objects.requireNonNull(protocolFactory, "protocolFactory");
    }

    @Override
    public void handlerPlugin(final PluginData pluginData) {
        if (Objects.isNull(pluginData)) {
            return;
        }
        if (Boolean.FALSE.equals(pluginData.getEnabled())) {
            if (Objects.nonNull(credentials)) {
                credentials.suspendNamespace(pluginData.getNamespaceId());
            }
            globalConfig = null;
            LOG.info("AI proxy defaults action=disabled pluginId={} namespaceId={}", pluginData.getId(), pluginData.getNamespaceId());
            return;
        }
        if (Objects.nonNull(credentials)) {
            credentials.resumeNamespace(pluginData.getNamespaceId());
        }
        if (StringUtils.isBlank(pluginData.getConfig())) {
            globalConfig = null;
            LOG.info("AI proxy defaults action=cleared reason=blankConfig pluginId={} namespaceId={}", pluginData.getId(), pluginData.getNamespaceId());
            return;
        }
        final AiCommonConfig candidate;
        try {
            candidate = GsonUtils.getInstance().fromJson(pluginData.getConfig(), AiCommonConfig.class);
        } catch (JsonParseException e) {
            LOG.warn("AI proxy defaults action=rejected reason=malformedConfig pluginId={} namespaceId={}", pluginData.getId(), pluginData.getNamespaceId());
            return;
        }
        if (Objects.isNull(candidate)) {
            globalConfig = null;
            LOG.info("AI proxy defaults action=cleared reason=jsonNull pluginId={} namespaceId={}", pluginData.getId(), pluginData.getNamespaceId());
            return;
        }
        try {
            validateConfig(candidate);
        } catch (RuntimeException e) {
            logRejectedConfig(e, pluginData);
            return;
        }
        globalConfig = candidate;
    }

    private void logRejectedConfig(final RuntimeException error, final PluginData pluginData) {
        String reason = error.getMessage();
        if (error instanceof IllegalArgumentException && Objects.nonNull(reason) && VALIDATION_REASONS.contains(reason)) {
            LOG.warn("AI proxy defaults action=rejected reason={} pluginId={} namespaceId={}", reason, pluginData.getId(), pluginData.getNamespaceId());
            return;
        }
        LOG.error("AI proxy defaults action=rejected reason=unexpectedValidationFailure exceptionType={} pluginId={} namespaceId={}",
                error.getClass().getSimpleName(), pluginData.getId(), pluginData.getNamespaceId());
    }

    private void validateConfig(final AiCommonConfig candidate) {
        AiProxyConfigValidator.validate(candidate);
        if (Objects.nonNull(providerFactory) && StringUtils.isNotBlank(candidate.getProvider())) {
            try {
                providerFactory.getProvider(candidate.getProvider());
            } catch (ShenyuException e) {
                throw new IllegalArgumentException("provider.unregistered");
            }
        }
        if (Objects.nonNull(protocolFactory) && StringUtils.isNotBlank(candidate.getProtocol())) {
            try {
                protocolFactory.getProtocol(candidate.getProtocol());
            } catch (ShenyuException e) {
                throw new IllegalArgumentException("protocol.unregistered");
            }
        }
    }

    @Override
    public void removePlugin(final PluginData pluginData) {
        removeCredentials(pluginData);
        globalConfig = null;
        rules.clear();
        LOG.info("AI proxy defaults action=removed pluginId={} namespaceId={}",
                Objects.isNull(pluginData) ? null : pluginData.getId(), Objects.isNull(pluginData) ? null : pluginData.getNamespaceId());
    }

    private void removeCredentials(final PluginData pluginData) {
        if (Objects.nonNull(credentials) && Objects.nonNull(pluginData)) {
            credentials.removeNamespace(pluginData.getNamespaceId());
        }
    }

    /**
     * Look up the handle by namespace and selector when scoped credential management is installed.
     * @param selector trusted selector
     * @return scoped handle, or null when no scoped update was received
     */
    public AiProxyHandle scopedHandle(final SelectorData selector) {
        return Objects.isNull(credentials) ? null : credentials.handle(selector);
    }

    /**
     * Admit a request to the prepared credential scoped to its selector.
     * @param selector trusted selector
     * @param handle exact managed handle observed by the request
     * @param actual effective request-local configuration
     * @return lease on the prepared version
     */
    public PreparedOutboundCredential.Lease acquireCredential(final SelectorData selector, final AiProxyHandle handle, final AiCommonConfig actual) {
        if (Objects.isNull(credentials)) {
            throw new IllegalStateException("AI selector credential is unavailable");
        }
        return credentials.acquire(selector, handle, actual.getProvider(), actual.getBaseUrl());
    }

    /**
     * Return a request-local copy of the latest plugin defaults.
     *
     * @return global configuration, or null when cleared or disabled
     */
    public AiCommonConfig getGlobalConfig() {
        AiCommonConfig snapshot = globalConfig;
        return Objects.isNull(snapshot) ? null : new AiCommonConfig(snapshot);
    }

    @Override
    public void handlerSelector(final SelectorData selectorData) {
        // Do NOT remove AiProxyApiKeyCache here. Admin will push updated AI_PROXY_API_KEY events
        // with refreshed realApiKey after selector changes. Removing here introduces a window of misses.
        if (Objects.isNull(selectorData.getHandle()) || selectorData.getHandle().isEmpty()) {
            if (Objects.nonNull(credentials)) {
                credentials.remove(selectorData);
            }
            // Clear stale cached handle when selector handle is removed/cleared
            selectorCachedHandle
                    .removeHandle(CacheKeyUtils.INST.getKey(selectorData.getId(), Constants.DEFAULT_RULE));
            return;
        }
        String key = CacheKeyUtils.INST.getKey(selectorData.getId(), Constants.DEFAULT_RULE);
        try {
            AiProxyHandle handle = AiProxyHandle.fromSelectorHandle(selectorData.getHandle()).normalize();
            warnInvalidEvaluationRate(selectorData, handle);
            if (Objects.nonNull(credentials)) {
                credentials.update(selectorData, handle);
            }
            selectorCachedHandle.cachedHandle(key, handle);
        } catch (IllegalArgumentException e) {
            if (Objects.nonNull(credentials)) {
                credentials.remove(selectorData);
            }
            selectorCachedHandle.removeHandle(key);
            LOG.warn("AI proxy selector configuration rejected: selectorId={}", selectorData.getId());
        }
    }

    /**
     * Resolve against the exact handle selected for this request even during a sync update.
     *
     * @param selector matched selector
     * @return validated handle, or null for an empty selector
     */
    public AiProxyHandle resolveSelectorHandle(final SelectorData selector) {
        String source = selector.getHandle();
        AiProxyHandle scoped = scopedHandle(selector);
        AiProxyHandle cached = Objects.nonNull(scoped) ? scoped : selectorCachedHandle.obtainHandle(CacheKeyUtils.INST.getKey(selector.getId(), Constants.DEFAULT_RULE));
        if (Objects.nonNull(cached) && cached.matchesSelectorHandle(source)) {
            if (Objects.isNull(source)) {
                cached.validateMode();
            }
            return cached;
        }
        return StringUtils.isEmpty(source) ? null : AiProxyHandle.fromSelectorHandle(source).normalize();
    }

    @Override
    public void removeSelector(final SelectorData selectorData) {
        if (Objects.nonNull(credentials)) {
            credentials.remove(selectorData);
        }
        AiProxyApiKeyCache.getInstance().removeBySelectorId(selectorData.getId());
        warnedEvaluationRates.remove(selectorData.getId());
        selectorCachedHandle
                .removeHandle(CacheKeyUtils.INST.getKey(selectorData.getId(), Constants.DEFAULT_RULE));
        rules.entrySet().removeIf(entry -> Objects.equals(entry.getValue().selectorId(), selectorData.getId()));
    }

    @Override
    public void handlerRule(final RuleData ruleData) {
        try {
            AiProxyRuleOverrides overrides = AiProxyRuleOverrides.parse(ruleData.getHandle());
            if (Objects.nonNull(ruleData.getId())) {
                rules.put(ruleData.getId(), new PublishedRule(ruleData.getSelectorId(), overrides));
            }
        } catch (IllegalArgumentException e) {
            LOG.warn("AI proxy Rule configuration rejected; retaining previous value: ruleId={}", ruleData.getId());
        }
    }

    @Override
    public void removeRule(final RuleData ruleData) {
        if (Objects.nonNull(ruleData.getId())) {
            rules.remove(ruleData.getId());
        }
    }

    /**
     * Read an immutable published Rule value without parsing or copying on the request path.
     * @param selectorId actual selected owner
     * @param ruleId actual matched Rule
     * @return matching generation defaults or no overrides
     */
    public AiProxyRuleOverrides getRuleOverrides(final String selectorId, final String ruleId) {
        PublishedRule value = Objects.isNull(ruleId) ? null : rules.get(ruleId);
        return Objects.nonNull(value) && Objects.equals(selectorId, value.selectorId()) ? value.overrides() : AiProxyRuleOverrides.NONE;
    }

    private void warnInvalidEvaluationRate(final SelectorData selectorData, final AiProxyHandle handle) {
        AiEvaluationRouteConfig evaluation = handle.getEvaluation();
        if (Objects.isNull(evaluation)) {
            return;
        }
        String rate = evaluation.getSampleRate();
        if (AiEvaluationSampler.isValidRate(rate)) {
            warnedEvaluationRates.remove(selectorData.getId());
            return;
        }
        // log once per selector and bad value; the request path never throws for a bad rate
        if (!rate.equals(warnedEvaluationRates.put(selectorData.getId(), rate))) {
            LOG.warn("AI evaluation sampleRate '{}' of selector {} is outside [0, 1]; sampling stays disabled for this route",
                    rate, selectorData.getId());
        }
    }

    @Override
    public String pluginNamed() {
        return PluginEnum.AI_PROXY.getName();
    }

    /**
     * Gets selector cached handle.
     *
     * @return the selector cached handle
     */
    public CommonHandleCache<String, AiProxyHandle> getSelectorCachedHandle() {
        return selectorCachedHandle;
    }

    private record PublishedRule(String selectorId, AiProxyRuleOverrides overrides) {
    }
}

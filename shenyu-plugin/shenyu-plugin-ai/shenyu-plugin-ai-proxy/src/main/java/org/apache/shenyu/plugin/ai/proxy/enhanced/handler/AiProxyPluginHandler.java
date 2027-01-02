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

import com.google.gson.JsonElement;
import com.google.gson.JsonParseException;
import com.google.gson.JsonParser;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.dto.convert.rule.AiEvaluationRouteConfig;
import org.apache.shenyu.common.dto.convert.rule.AiModelRoutingPolicy;
import org.apache.shenyu.common.dto.convert.rule.AiProxyHandle;
import org.apache.shenyu.common.dto.convert.rule.AiProxyRuleOverrides;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.plugin.ai.common.config.AiCommonConfig;
import org.apache.shenyu.plugin.ai.proxy.enhanced.cache.AiProxyApiKeyCache;
import org.apache.shenyu.plugin.ai.proxy.enhanced.evaluation.AiEvaluationSampler;
import org.apache.shenyu.plugin.ai.proxy.enhanced.protocol.AiProxyProtocolFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProviderCapabilities;
import org.apache.shenyu.plugin.ai.proxy.enhanced.provider.AiProxyProviderFactory;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.AiProxyConfigValidator;
import org.apache.shenyu.plugin.api.credential.PreparedOutboundCredential;
import org.apache.shenyu.plugin.base.cache.CommonHandleCache;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.Collections;
import java.util.HashMap;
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

    private final Map<SelectorOwner, Boolean> routedSelectors = new ConcurrentHashMap<>();

    private final AiStreamRetirement streamRetirement;

    // Legacy plugin and selector rows can both have a null namespace.
    private final Map<String, AiCommonConfig> defaultsByNamespace = Collections.synchronizedMap(new HashMap<>());

    private final ConcurrentMap<String, PublishedRule> rules = new ConcurrentHashMap<>();

    /**
     * Create a handler without registries for programmatic compatibility.
     * Provider and protocol names are checked when requests are prepared.
     * Logs one warning per instance about the missing update-time name checks.
     * Use the registry constructor to also check names before publishing defaults.
     */
    public AiProxyPluginHandler() {
        credentials = null;
        streamRetirement = null;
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
        this(providerFactory, protocolFactory, credentials, null);
    }

    /**
     * Create a handler with optional stream retirement on configuration changes.
     * @param providerFactory registered providers
     * @param protocolFactory registered protocols
     * @param credentials optional scoped credentials
     * @param streamRetirement optional gateway stream registry
     */
    public AiProxyPluginHandler(final AiProxyProviderFactory providerFactory, final AiProxyProtocolFactory protocolFactory,
                                final AiSelectorCredentials credentials, final AiStreamRetirement streamRetirement) {
        this.streamRetirement = streamRetirement;
        this.credentials = credentials;
        this.providerFactory = Objects.requireNonNull(providerFactory, "providerFactory");
        this.protocolFactory = Objects.requireNonNull(protocolFactory, "protocolFactory");
    }

    /**
     * Get the instance that receives stream retirement notifications.
     * @return stream registry, or null when disabled
     */
    public AiStreamRetirement getStreamRetirement() {
        return streamRetirement;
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
            onPluginSnapshotAbsent(pluginData.getNamespaceId());
            LOG.info("AI proxy defaults action=disabled pluginId={} namespaceId={}", pluginData.getId(), pluginData.getNamespaceId());
            return;
        }
        if (Objects.nonNull(credentials)) {
            credentials.resumeNamespace(pluginData.getNamespaceId());
        }
        if (StringUtils.isBlank(pluginData.getConfig())) {
            publishDefaults(pluginData, null);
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
            publishDefaults(pluginData, null);
            LOG.info("AI proxy defaults action=cleared reason=jsonNull pluginId={} namespaceId={}", pluginData.getId(), pluginData.getNamespaceId());
            return;
        }
        try {
            validateConfig(candidate);
        } catch (RuntimeException e) {
            logRejectedConfig(e, pluginData);
            return;
        }
        publishDefaults(pluginData, candidate);
    }

    private void publishDefaults(final PluginData plugin, final AiCommonConfig candidate) {
        String namespace = plugin.getNamespaceId();
        if (Objects.isNull(streamRetirement)) {
            storeDefaults(namespace, candidate);
            return;
        }
        streamRetirement.updateDefaults(namespace, false, () -> {
            AiCommonConfig previous = storeDefaults(namespace, candidate);
            // AiCommonConfig.equals omits structured output and evaluation settings.
            return !GsonUtils.getGson().toJsonTree(previous).equals(GsonUtils.getGson().toJsonTree(candidate));
        });
    }

    private AiCommonConfig storeDefaults(final String namespace, final AiCommonConfig candidate) {
        return Objects.isNull(candidate) ? defaultsByNamespace.remove(namespace) : defaultsByNamespace.put(namespace, candidate);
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
    public synchronized void removePlugin(final PluginData pluginData) {
        if (Objects.nonNull(pluginData)) {
            routedSelectors.keySet().removeIf(owner -> Objects.equals(owner.namespace(), pluginData.getNamespaceId()));
            onPluginSnapshotAbsent(pluginData.getNamespaceId());
        } else {
            defaultsByNamespace.clear();
        }
        removeCredentials(pluginData);
        rules.clear();
        LOG.info("AI proxy defaults action=removed pluginId={} namespaceId={}",
                Objects.isNull(pluginData) ? null : pluginData.getId(), Objects.isNull(pluginData) ? null : pluginData.getNamespaceId());
    }

    @Override
    public void onPluginSnapshotAbsent(final String namespaceId) {
        if (Objects.isNull(streamRetirement)) {
            defaultsByNamespace.remove(namespaceId);
        } else {
            streamRetirement.updateDefaults(namespaceId, true, () -> Objects.nonNull(defaultsByNamespace.remove(namespaceId)));
        }
    }

    @Override
    public void handlerRule(final RuleData rule) {
        if (Boolean.FALSE.equals(rule.getEnabled())) {
            removeRule(rule);
            return;
        }
        try {
            AiProxyRuleOverrides overrides = AiProxyRuleOverrides.parse(rule.getHandle());
            if (Objects.nonNull(rule.getId())) {
                rules.put(rule.getId(), new PublishedRule(rule.getSelectorId(), overrides));
            }
        } catch (IllegalArgumentException e) {
            LOG.warn("AI proxy Rule configuration rejected; retaining previous value: ruleId={}", rule.getId());
        }
    }

    @Override
    public void removeRule(final RuleData rule) {
        if (Objects.nonNull(rule.getId())) {
            rules.remove(rule.getId());
        }
        if (Objects.nonNull(streamRetirement)) {
            streamRetirement.ruleRemoved(rule);
        }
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
        Boolean ready = routedSelectors.get(SelectorOwner.of(selector));
        if (Boolean.FALSE.equals(ready) || Boolean.TRUE.equals(ready) && Objects.isNull(credentials)) {
            throw AiModelTargetCredentials.unavailable();
        }
        return Objects.isNull(credentials) ? null : credentials.handle(selector);
    }

    /**
     * Capture the verified virtual-model policy and target bindings for an admitted selector.
     * @param selector selected configuration owner
     * @param handle observed scoped handle
     * @return one immutable policy revision with target-bound credential admission
     */
    public AiModelTargetCredentials routing(final SelectorData selector, final AiProxyHandle handle) {
        if (Objects.isNull(credentials)) {
            throw AiModelTargetCredentials.unavailable();
        }
        return credentials.routing(selector, handle);
    }

    /**
     * Verify the effective discovery protocol before filtering the routing snapshot.
     * @param selector matched selector
     * @param handle admitted handle
     * @param protocol resolved client protocol
     * @return routing snapshot for a registered protocol
     */
    public AiModelTargetCredentials discoveryRouting(final SelectorData selector, final AiProxyHandle handle, final String protocol) {
        AiModelTargetCredentials snapshot = routing(selector, handle);
        try {
            protocolFactory.getProtocol(protocol);
        } catch (ShenyuException unknownProtocol) {
            throw AiModelTargetCredentials.unavailable();
        }
        return snapshot;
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
     * Return plugin defaults for callers managing a single namespace.
     *
     * @return a copy of the sole configuration, or null when absent or ambiguous
     */
    public AiCommonConfig getGlobalConfig() {
        synchronized (defaultsByNamespace) {
            return defaultsByNamespace.size() == 1 ? new AiCommonConfig(defaultsByNamespace.values().iterator().next()) : null;
        }
    }

    /**
     * Read the last accepted plugin defaults for a matched selector.
     * @param namespaceId selector namespace
     * @return a request-local copy, or null when absent, cleared or disabled
     */
    public AiCommonConfig getGlobalConfig(final String namespaceId) {
        AiCommonConfig snapshot = defaultsByNamespace.get(namespaceId);
        return Objects.isNull(snapshot) ? null : new AiCommonConfig(snapshot);
    }

    @Override
    public synchronized void handlerSelector(final SelectorData selectorData) {
        // Do NOT remove AiProxyApiKeyCache here. Admin will push updated AI_PROXY_API_KEY events
        // with refreshed realApiKey after selector changes. Removing here introduces a window of misses.
        if (Boolean.FALSE.equals(selectorData.getEnabled())) {
            withdrawSelector(selectorData);
        }
        SelectorOwner owner = SelectorOwner.of(selectorData);
        String key = CacheKeyUtils.INST.getKey(selectorData.getId(), Constants.DEFAULT_RULE);
        String raw = selectorData.getHandle();
        if (StringUtils.isEmpty(raw)) {
            clearSelectorHandle(selectorData, owner, key, routedSelectors.containsKey(owner));
            if (Objects.nonNull(streamRetirement)) {
                streamRetirement.selectorChanged(selectorData, true);
            }
            return;
        }
        final AiProxyHandle aiProxyHandle;
        try {
            aiProxyHandle = parseSelectorHandle(raw, owner);
            warnInvalidEvaluationRate(selectorData, aiProxyHandle);
        } catch (RuntimeException error) {
            clearSelectorHandle(selectorData, owner, key, routedSelectors.containsKey(owner) || raw.contains("modelRouting"));
            withdrawSelector(selectorData);
            LOG.warn("AI proxy selector configuration rejected: selectorId={}", selectorData.getId());
            return;
        }
        if (Objects.isNull(aiProxyHandle.getModelRouting()) && routedSelectors.containsKey(owner)) {
            return;
        }
        if (Objects.nonNull(credentials) && !credentials.update(selectorData, aiProxyHandle)) {
            return;
        }
        if (Objects.nonNull(aiProxyHandle.getModelRouting())) {
            routedSelectors.put(owner, true);
        }
        selectorCachedHandle.cachedHandle(key, aiProxyHandle);
        if (Objects.nonNull(streamRetirement)) {
            streamRetirement.selectorChanged(selectorData, Objects.nonNull(aiProxyHandle.getModelRouting()));
        }
    }

    private AiProxyHandle parseSelectorHandle(final String raw, final SelectorOwner owner) {
        JsonElement wire = JsonParser.parseString(raw);
        boolean routed = wire.isJsonObject() && wire.getAsJsonObject().has("modelRouting");
        if (routed) {
            routedSelectors.putIfAbsent(owner, false);
        }
        AiModelRoutingPolicy policy = routed ? AiModelRoutingPolicy.fromHandle(raw) : null;
        validateModelProviders(policy);
        AiProxyHandle handle = AiProxyHandle.fromSelectorHandle(raw);
        handle.setModelRouting(policy);
        return handle.normalize();
    }

    private void clearSelectorHandle(final SelectorData selector, final SelectorOwner owner, final String key, final boolean routed) {
        if (routed) {
            rejectRouting(selector, owner);
        } else if (Objects.nonNull(credentials)) {
            credentials.remove(selector);
        }
        selectorCachedHandle.removeHandle(key);
    }

    private void withdrawSelector(final SelectorData selector) {
        if (Objects.nonNull(streamRetirement)) {
            streamRetirement.selectorRemoved(selector);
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
        // A routed selector keeps its last admitted policy when a stale or unversioned update is ignored.
        if (Objects.nonNull(scoped) && Objects.nonNull(scoped.getModelRouting())) {
            return scoped;
        }
        AiProxyHandle cached = Objects.nonNull(scoped) ? scoped : selectorCachedHandle.obtainHandle(CacheKeyUtils.INST.getKey(selector.getId(), Constants.DEFAULT_RULE));
        if (Objects.nonNull(cached) && cached.matchesSelectorHandle(source)) {
            if (Objects.isNull(source)) {
                cached.validateMode();
            }
            return cached;
        }
        return StringUtils.isEmpty(source) ? null : AiProxyHandle.fromSelectorHandle(source).normalize();
    }

    private void validateModelProviders(final AiModelRoutingPolicy policy) {
        if (Objects.isNull(policy) || Objects.isNull(providerFactory)) {
            return;
        }
        policy.targets().values().forEach(target -> {
            AiProviderCapabilities adapter = providerFactory.getProvider(target.provider()).capabilities();
            if (!adapter.protocols().containsAll(target.protocols())) {
                throw AiModelTargetCredentials.unavailable();
            }
            target.protocols().forEach(protocolFactory::getProtocol);
            for (AiProviderCapabilities.Feature feature : AiProviderCapabilities.Feature.values()) {
                if (target.capabilities().contains(feature.name()) && !adapter.features().contains(feature)) {
                    throw AiModelTargetCredentials.unavailable();
                }
            }
        });
    }

    private void rejectRouting(final SelectorData selector, final SelectorOwner owner) {
        routedSelectors.put(owner, false);
        if (Objects.nonNull(credentials)) {
            credentials.invalidateRouting(selector);
        }
    }

    @Override
    public synchronized void removeSelector(final SelectorData selectorData) {
        withdrawSelector(selectorData);
        routedSelectors.remove(SelectorOwner.of(selectorData));
        if (Objects.nonNull(credentials)) {
            credentials.remove(selectorData);
        }
        AiProxyApiKeyCache.getInstance().removeBySelectorId(selectorData.getId());
        warnedEvaluationRates.remove(selectorData.getId());
        selectorCachedHandle
                .removeHandle(CacheKeyUtils.INST.getKey(selectorData.getId(), Constants.DEFAULT_RULE));
        rules.entrySet().removeIf(entry -> Objects.equals(entry.getValue().selectorId(), selectorData.getId()));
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

    private record SelectorOwner(String namespace, String selector) {
        private static SelectorOwner of(final SelectorData selector) {
            return new SelectorOwner(selector.getNamespaceId(), selector.getId());
        }
    }
}

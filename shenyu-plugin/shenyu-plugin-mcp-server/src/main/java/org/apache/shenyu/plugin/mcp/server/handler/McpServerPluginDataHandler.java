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

package org.apache.shenyu.plugin.mcp.server.handler;

import org.apache.commons.collections4.CollectionUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.loadbalancer.cache.UpstreamCacheManager;
import org.apache.shenyu.plugin.base.cache.CommonHandleCache;
import org.apache.shenyu.plugin.base.cache.MetaDataCache;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.base.utils.BeanHolder;
import org.apache.shenyu.plugin.base.utils.CacheKeyUtils;
import org.apache.shenyu.plugin.mcp.server.manager.ShenyuMcpServerManager;
import org.apache.shenyu.plugin.mcp.server.model.McpServerToolParameter;
import org.apache.shenyu.plugin.mcp.server.model.ShenyuMcpServer;
import org.apache.shenyu.plugin.mcp.server.model.ShenyuMcpServerTool;
import org.apache.shenyu.plugin.mcp.server.utils.JsonSchemaUtil;

import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;
import java.util.function.Supplier;
import java.util.stream.Collectors;

/**
 * The type McpServer plugin data handler.
 * Handler mutations are serialized before calling the manager, whose tool registration blocks.
 */
public class McpServerPluginDataHandler implements PluginDataHandler {

    public static final Supplier<CommonHandleCache<String, ShenyuMcpServer>> CACHED_SERVER = new BeanHolder<>(
            CommonHandleCache::new);

    public static final Supplier<CommonHandleCache<String, ShenyuMcpServerTool>> CACHED_TOOL = new BeanHolder<>(
            CommonHandleCache::new);

    private static final String SLASH = "/";

    private static final String STAR = "/**";
    
    private static final String STREAMABLE_HTTP_PATH = "/streamablehttp";

    private final ShenyuMcpServerManager shenyuMcpServerManager;

    private final McpSessionRetirement sessionRetirement;

    private final ConcurrentMap<String, RuleData> rules = new ConcurrentHashMap<>();

    private final ConcurrentMap<String, ToolRegistration> registrations = new ConcurrentHashMap<>();

    private final ConcurrentMap<String, SelectorOwner> selectorOwners = new ConcurrentHashMap<>();

    public McpServerPluginDataHandler(
            final ShenyuMcpServerManager shenyuMcpServerManager) {
        this(shenyuMcpServerManager, null);
    }

    /**
     * Create a handler with an optional bounded session retirement coordinator.
     *
     * @param shenyuMcpServerManager the MCP server manager
     * @param sessionRetirement optional session retirement coordinator
     */
    public McpServerPluginDataHandler(
            final ShenyuMcpServerManager shenyuMcpServerManager,
            final McpSessionRetirement sessionRetirement) {
        this.shenyuMcpServerManager = shenyuMcpServerManager;
        this.sessionRetirement = sessionRetirement;
    }

    @Override
    public synchronized void handlerPlugin(final PluginData pluginData) {
        if (Objects.isNull(sessionRetirement) || Objects.isNull(pluginData)) {
            return;
        }
        if (Boolean.FALSE.equals(pluginData.getEnabled())) {
            withdrawNamespace(pluginData.getNamespaceId());
            return;
        }
        sessionRetirement.pluginUpdated(pluginData);
    }

    @Override
    public synchronized void removePlugin(final PluginData pluginData) {
        if (Objects.nonNull(sessionRetirement) && Objects.nonNull(pluginData)) {
            withdrawNamespace(pluginData.getNamespaceId());
        }
    }

    @Override
    public synchronized void onPluginSnapshotAbsent(final String namespaceId) {
        if (Objects.nonNull(sessionRetirement)) {
            withdrawNamespace(namespaceId);
        }
    }

    private void withdrawNamespace(final String namespaceId) {
        List<String> affectedSelectors = selectorOwners.entrySet().stream()
                .filter(entry -> Objects.equals(namespaceId, entry.getValue().namespaceId()))
                .map(Map.Entry::getKey)
                .collect(Collectors.toList());
        List<SelectorOwner> removedOwners = affectedSelectors.stream()
                .map(selectorId -> {
                    CACHED_SERVER.get().removeHandle(selectorId);
                    return selectorOwners.remove(selectorId);
                })
                .filter(Objects::nonNull)
                .collect(Collectors.toList());
        // Abort tracked requests before closing transports so uncommitted Streamable HTTP calls return 503.
        sessionRetirement.pluginWithdrawn(namespaceId);
        for (SelectorOwner owner : removedOwners) {
            if (StringUtils.isNotBlank(owner.path())) {
                shenyuMcpServerManager.forceRemoveMcpServer(owner.path());
            }
        }
    }

    @Override
    public synchronized void handlerSelector(final SelectorData selectorData) {
        if (Objects.isNull(selectorData) || Objects.isNull(selectorData.getId())) {
            return;
        }
        if (Objects.nonNull(sessionRetirement) && Boolean.FALSE.equals(selectorData.getEnabled())) {
            withdrawDisabledSelector(selectorData);
            return;
        }

        if (CollectionUtils.isEmpty(selectorData.getConditionList())) {
            return;
        }

        String uri = extractSelectorUri(selectorData);
        if (StringUtils.isBlank(uri)) {
            return;
        }
        String path = normalizeSelectorPath(uri);
        if (StringUtils.isBlank(path)) {
            return;
        }
        ShenyuMcpServer shenyuMcpServer = StringUtils.isBlank(selectorData.getHandle())
                ? ShenyuMcpServer.newInstance()
                : GsonUtils.getInstance().fromJson(selectorData.getHandle(), ShenyuMcpServer.class);
        // a handle which names no message endpoint takes the default one, as a blank handle does: the plugin
        // compares the request URI with the endpoint, which fails for null and matches every URI when blank
        if (StringUtils.isBlank(shenyuMcpServer.getMessageEndpoint())) {
            shenyuMcpServer.setMessageEndpoint(ShenyuMcpServer.DEFAULT_MESSAGE_ENDPOINT);
        }
        shenyuMcpServer.setPath(path);
        // when the selector moves to another path, close the server registered for the old
        // one, otherwise its routes and transports stay alive under the previous endpoint
        ShenyuMcpServer previousServer = CACHED_SERVER.get().obtainHandle(selectorData.getId());
        final boolean pathMoved = Objects.nonNull(previousServer) && StringUtils.isNotBlank(previousServer.getPath())
                && !previousServer.getPath().equals(path);
        // when only the message endpoint changed, the transport keeps advertising the old
        // one (it is built at construction and immutable), so the server must be rebuilt
        // around the new endpoint; existing SSE sessions end and clients reconnect (#8044)
        final boolean endpointMoved = Objects.nonNull(previousServer) && !pathMoved
                && !Objects.equals(previousServer.getMessageEndpoint(), shenyuMcpServer.getMessageEndpoint());
        // removal is idempotent, so it must not be gated on the manager still knowing
        // the previous path: a server that escaped a previous teardown would otherwise
        // keep advertising the stale endpoint (#8044)
        if ((pathMoved || endpointMoved) && StringUtils.isNotBlank(previousServer.getPath())) {
            retirePreviousServer(selectorData, previousServer.getPath());
        }
        CACHED_SERVER.get().cachedHandle(
                selectorData.getId(),
                shenyuMcpServer);
        selectorOwners.put(selectorData.getId(), new SelectorOwner(selectorData.getNamespaceId(), path));
        String messageEndpoint = shenyuMcpServer.getMessageEndpoint();
        final boolean serverCreated = !shenyuMcpServerManager.hasMcpServer(path);
        // Get or create McpServer for this URI
        if (serverCreated) {
            shenyuMcpServerManager.getOrCreateMcpServerTransport(path, messageEndpoint);
        }
        if (StringUtils.isNotBlank(path)) {
            shenyuMcpServerManager.getOrCreateStreamableHttpTransport(path + STREAMABLE_HTTP_PATH);
        }

        // Sync groups can arrive in either order after restart. Replay rules once their server exists.
        if (serverCreated || pathMoved || endpointMoved) {
            rules.values().stream().filter(rule -> selectorData.getId().equals(rule.getSelectorId()))
                    .forEach(this::registerTool);
        }

        if (Objects.nonNull(sessionRetirement)) {
            sessionRetirement.selectorUpdated(selectorData);
        }

        // the update is also need to clean, but there is no way to
        // distinguish between crate and update, so it is always clean
        MetaDataCache.getInstance().clean();
    }

    private void retirePreviousServer(final SelectorData selectorData, final String previousPath) {
        if (Objects.isNull(sessionRetirement)) {
            shenyuMcpServerManager.removeMcpServer(previousPath);
            return;
        }
        ShenyuMcpServerManager.RetiredMcpServer detached = shenyuMcpServerManager.detachMcpServer(previousPath);
        sessionRetirement.retireServer(selectorData.getNamespaceId(), selectorData.getId(), detached, false);
    }

    private void withdrawDisabledSelector(final SelectorData selectorData) {
        ShenyuMcpServer previousServer = CACHED_SERVER.get().obtainHandle(selectorData.getId());
        SelectorOwner owner = selectorOwners.remove(selectorData.getId());
        String path = resolveRemovalPath(selectorData, previousServer, owner);
        CACHED_SERVER.get().removeHandle(selectorData.getId());
        sessionRetirement.selectorRemoved(selectorData);
        if (StringUtils.isNotBlank(path)) {
            shenyuMcpServerManager.forceRemoveMcpServer(path);
        }
        MetaDataCache.getInstance().clean();
    }

    private String resolveRemovalPath(final SelectorData selectorData, final ShenyuMcpServer cachedServer,
                                      final SelectorOwner owner) {
        String path = normalizeSelectorPath(extractSelectorUri(selectorData));
        if (StringUtils.isNotBlank(path)) {
            return path;
        }
        if (Objects.nonNull(cachedServer) && StringUtils.isNotBlank(cachedServer.getPath())) {
            return cachedServer.getPath();
        }
        return Objects.isNull(owner) ? null : owner.path();
    }

    @Override
    public synchronized void removeSelector(final SelectorData selectorData) {
        if (Objects.isNull(selectorData) || Objects.isNull(selectorData.getId())) {
            return;
        }
        UpstreamCacheManager.getInstance().removeByKey(selectorData.getId());
        MetaDataCache.getInstance().clean();
        CACHED_TOOL.get().removeHandle(CacheKeyUtils.INST.getKey(selectorData.getId(), Constants.DEFAULT_RULE));
        List<RuleData> removedRules = rules.values().stream().filter(rule -> selectorData.getId().equals(rule.getSelectorId()))
                .collect(Collectors.toList());
        removedRules.forEach(rule -> {
            rules.remove(rule.getId());
            registrations.remove(rule.getId());
            CACHED_TOOL.get().removeHandle(CacheKeyUtils.INST.getKey(rule));
        });

        ShenyuMcpServer previousServer = CACHED_SERVER.get().obtainHandle(selectorData.getId());
        SelectorOwner owner = selectorOwners.remove(selectorData.getId());
        String path = resolveRemovalPath(selectorData, previousServer, owner);

        CACHED_SERVER.get().removeHandle(selectorData.getId());

        if (Objects.nonNull(sessionRetirement)) {
            sessionRetirement.selectorRemoved(selectorData);
            if (StringUtils.isNotBlank(path)) {
                shenyuMcpServerManager.forceRemoveMcpServer(path);
            }
            return;
        }
        if (StringUtils.isNotBlank(path) && shenyuMcpServerManager.hasMcpServer(path)) {
            shenyuMcpServerManager.removeMcpServer(path);
        }
    }

    @Override
    public synchronized void handlerRule(final RuleData ruleData) {
        if (Objects.isNull(ruleData)) {
            return;
        }
        if (Objects.nonNull(ruleData.getId())) {
            RuleData previous = rules.get(ruleData.getId());
            RuleData snapshot = RuleData.builder().id(ruleData.getId()).selectorId(ruleData.getSelectorId())
                    .name(ruleData.getName()).enabled(ruleData.getEnabled()).handle(ruleData.getHandle()).build();
            // an enabled -> disabled update arrives here, not through removeRule, so the tool
            // registered while the rule was enabled has to be revoked explicitly
            if (isRegistered(previous) && Boolean.FALSE.equals(snapshot.getEnabled())) {
                unregisterTool(previous);
                MetaDataCache.getInstance().clean();
            }
            registerTool(snapshot);
            rules.put(snapshot.getId(), snapshot);
            notifyRuleRetirement(ruleData);
            return;
        }
        registerTool(ruleData);
        notifyRuleRetirement(ruleData);
    }

    private void notifyRuleRetirement(final RuleData ruleData) {
        if (Objects.nonNull(sessionRetirement)) {
            sessionRetirement.ruleUpdated(ruleData);
        }
    }

    private boolean isRegistered(final RuleData ruleData) {
        return Objects.nonNull(ruleData) && !Boolean.FALSE.equals(ruleData.getEnabled());
    }

    private void registerTool(final RuleData ruleData) {
        if (Boolean.FALSE.equals(ruleData.getEnabled())) {
            return;
        }
        Optional.ofNullable(ruleData.getHandle()).ifPresent(s -> {
            ShenyuMcpServerTool mcpServerTool = GsonUtils.getInstance().fromJson(s, ShenyuMcpServerTool.class);
            List<McpServerToolParameter> parameters = mcpServerTool.getParameters();

            // Create JSON schema from parameters
            String inputSchema = JsonSchemaUtil.createParameterSchema(parameters);
            ShenyuMcpServer server = CACHED_SERVER.get().obtainHandle(ruleData.getSelectorId());
            if (Objects.nonNull(server) && StringUtils.isNotBlank(server.getPath())) {
                String toolName = effectiveToolName(ruleData, mcpServerTool);
                revokeRenamedRegistration(ruleData.getId(), server.getPath(), toolName);
                shenyuMcpServerManager.addTool(server.getPath(), toolName,
                        mcpServerTool.getDescription(),
                        mcpServerTool.getRequestConfig(),
                        inputSchema);
                trackRegistration(ruleData, server.getPath(), toolName);
            }
            CACHED_TOOL.get().cachedHandle(CacheKeyUtils.INST.getKey(ruleData), mcpServerTool);
            // An update can change the metadata used by the tool.
            MetaDataCache.getInstance().clean();
        });
    }

    /**
     * Revoke the registration applied for this rule when its effective server path or tool name
     * changed, so a rename or a move does not leave the previous name registered next to the new
     * one. The applied identity is tracked separately from the newest desired rule definition.
     *
     * @param ruleId     the rule id
     * @param serverPath the server path the rule resolves to now
     * @param toolName   the effective tool name now
     */
    private void revokeRenamedRegistration(final String ruleId, final String serverPath, final String toolName) {
        if (Objects.isNull(ruleId)) {
            return;
        }
        ToolRegistration applied = registrations.get(ruleId);
        if (Objects.nonNull(applied) && !applied.hasIdentity(serverPath, toolName)) {
            removeTrackedRegistration(ruleId);
        }
    }

    private void trackRegistration(final RuleData ruleData, final String serverPath, final String toolName) {
        if (Objects.nonNull(ruleData.getId()) && StringUtils.isNotBlank(toolName)) {
            registrations.put(ruleData.getId(), new ToolRegistration(ruleData.getSelectorId(), serverPath, toolName));
        }
    }

    private boolean removeTrackedRegistration(final String ruleId) {
        ToolRegistration applied = Objects.isNull(ruleId) ? null : registrations.get(ruleId);
        if (Objects.isNull(applied)) {
            return false;
        }
        if (StringUtils.isNotBlank(applied.getToolName())) {
            shenyuMcpServerManager.removeTool(applied.getServerPath(), applied.getToolName());
        }
        registrations.remove(ruleId);
        CACHED_TOOL.get().removeHandle(CacheKeyUtils.INST.getKey(applied.getSelectorId(), ruleId));
        return true;
    }

    private String effectiveToolName(final RuleData ruleData, final ShenyuMcpServerTool tool) {
        return StringUtils.isBlank(tool.getName()) ? ruleData.getName() : tool.getName();
    }

    /**
     * Revoke whatever this rule has registered. The applied identity is authoritative because a
     * renamed or moved rule no longer matches what an incoming handle describes; the passed rule
     * data is only a fallback for rules that were never registered against a server.
     *
     * @param ruleData the rule to revoke
     */
    private void unregisterTool(final RuleData ruleData) {
        if (removeTrackedRegistration(ruleData.getId())) {
            return;
        }
        Optional.ofNullable(ruleData.getHandle()).ifPresent(s -> {
            ShenyuMcpServerTool mcpServerTool = GsonUtils.getInstance().fromJson(s, ShenyuMcpServerTool.class);
            ShenyuMcpServer server = CACHED_SERVER.get().obtainHandle(ruleData.getSelectorId());
            if (Objects.nonNull(server) && StringUtils.isNotBlank(server.getPath())) {
                shenyuMcpServerManager.removeTool(server.getPath(), effectiveToolName(ruleData, mcpServerTool));
            }
            CACHED_TOOL.get().removeHandle(CacheKeyUtils.INST.getKey(ruleData));
        });
    }

    @Override
    public synchronized void removeRule(final RuleData ruleData) {
        if (Objects.isNull(ruleData)) {
            return;
        }
        // Stop selector replay on delete even if unregistering the applied registration fails.
        if (Objects.nonNull(ruleData.getId())) {
            rules.remove(ruleData.getId());
        }
        unregisterTool(ruleData);
        if (Objects.nonNull(sessionRetirement)) {
            sessionRetirement.ruleRemoved(ruleData);
        }
        MetaDataCache.getInstance().clean();
    }

    @Override
    public String pluginNamed() {
        return PluginEnum.MCP_SERVER.getName();
    }

    private String extractSelectorUri(final SelectorData selectorData) {
        if (Objects.isNull(selectorData) || CollectionUtils.isEmpty(selectorData.getConditionList())) {
            return null;
        }
        return selectorData.getConditionList().stream()
                .filter(condition -> Constants.URI.equals(condition.getParamType()))
                .map(ConditionData::getParamValue)
                .findFirst()
                .orElse(null);
    }

    private String normalizeSelectorPath(final String selectorUri) {
        if (StringUtils.isBlank(selectorUri)) {
            return selectorUri;
        }
        String path = StringUtils.removeEnd(selectorUri, STAR);
        path = StringUtils.removeEnd(path, SLASH);
        return StringUtils.defaultIfBlank(path, SLASH);
    }

    /**
     * The registration this handler actually applied for one rule: the server path and tool name
     * present in the SDK server, kept apart from the newest desired rule definition so a later
     * update or deletion can tell what still has to be revoked.
     */
    private static final class ToolRegistration {

        private final String selectorId;

        private final String serverPath;

        private final String toolName;

        ToolRegistration(final String selectorId, final String serverPath, final String toolName) {
            this.selectorId = selectorId;
            this.serverPath = serverPath;
            this.toolName = toolName;
        }

        private String getSelectorId() {
            return selectorId;
        }

        private String getServerPath() {
            return serverPath;
        }

        private String getToolName() {
            return toolName;
        }

        private boolean hasIdentity(final String candidateServerPath, final String candidateToolName) {
            return Objects.equals(serverPath, candidateServerPath) && Objects.equals(toolName, candidateToolName);
        }
    }

    private record SelectorOwner(String namespaceId, String path) {
    }

}

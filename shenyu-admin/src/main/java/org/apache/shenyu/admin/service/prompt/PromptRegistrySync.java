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

package org.apache.shenyu.admin.service.prompt;

import org.apache.shenyu.admin.listener.DataChangedEvent;
import org.apache.shenyu.admin.listener.GatewayDataChangedListener;
import org.apache.shenyu.admin.listener.websocket.WebsocketCollector;
import org.apache.shenyu.admin.listener.websocket.WebsocketDataChangedListener;
import org.apache.shenyu.admin.mapper.NamespacePluginRelMapper;
import org.apache.shenyu.admin.mapper.PluginMapper;
import org.apache.shenyu.admin.model.entity.PluginDO;
import org.apache.shenyu.admin.model.vo.NamespacePluginVO;
import org.apache.shenyu.admin.transfer.PluginTransfer;
import org.apache.shenyu.admin.utils.PluginAnchorOrderUtils;
import org.apache.shenyu.common.ai.prompt.PromptManifest;
import org.apache.shenyu.common.ai.prompt.PromptReleaseSnapshot;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.ConfigGroupEnum;
import org.apache.shenyu.common.enums.DataEventTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;
import org.apache.shenyu.common.utils.PluginOrderResolver;
import org.springframework.context.ApplicationContext;
import org.springframework.http.HttpStatus;
import org.springframework.stereotype.Component;
import org.springframework.web.server.ResponseStatusException;

import java.util.List;
import java.util.Map;
import java.util.Objects;

/** Server-owned projection for both ordinary plugin updates and authoritative namespace refresh. */
@Component
public class PromptRegistrySync {

    private final PromptRegistryStore store;

    private final PluginMapper plugins;

    private final NamespacePluginRelMapper namespaces;

    private final ApplicationContext context;

    private final PromptRegistryPolicy policy;

    public PromptRegistrySync(final PromptRegistryStore store, final PluginMapper plugins, final NamespacePluginRelMapper namespaces,
                              final ApplicationContext context, final PromptRegistryPolicy policy) {
        this.store = store;
        this.plugins = plugins;
        this.namespaces = namespaces;
        this.context = context;
        this.policy = policy;
    }

    /**
     * Read one complete snapshot without joining independently mutable rows.
     *
     * @param namespace gateway namespace identifier
     * @return current complete snapshot, or null before first publication
     */
    public PromptReleaseSnapshot snapshot(final String namespace) {
        PromptRegistryStore.Entry entry = store.find(key(namespace));
        return Objects.isNull(entry) ? null : entry.as(PromptReleaseSnapshot.class);
    }

    /**
     * Attach an authoritative projection to an aiPrompt row. User-editable config is independent.
     *
     * @param plugin namespace plugin data
     */
    public void project(final PluginData plugin) {
        if (PluginEnum.AI_PROMPT.getName().equals(plugin.getName()) && Objects.nonNull(plugin.getNamespaceId()) && policy.getNamespaces().containsKey(plugin.getNamespaceId())) {
            PromptRegistryStore.Entry entry = store.find(key(plugin.getNamespaceId()));
            if (Objects.nonNull(entry) && !policy.getConfirmedNonWebsocketNamespaces().contains(plugin.getNamespaceId()) && hasNonWebsocketListener(listeners())) {
                PromptReleaseSnapshot unavailable = PromptReleaseSnapshot.suspended(plugin.getNamespaceId(), entry.generation());
                plugin.setPromptRegistry(GsonUtils.getGson().toJson(unavailable));
                return;
            }
            plugin.setPromptRegistry(Objects.isNull(entry) ? null : entry.content());
        } else {
            plugin.setPromptRegistry(null);
        }
    }

    void save(final PromptReleaseSnapshot snapshot) {
        PromptReleaseSnapshot.checkSize(GsonUtils.getGson().toJson(snapshot));
        store.replace(key(snapshot.namespaceId()), snapshot.generation() - 1, snapshot);
    }

    void requireTransport(final String namespace, final boolean allowOffline) {
        if (!fleetCompatible(namespace, allowOffline)) {
            throw new ResponseStatusException(HttpStatus.SERVICE_UNAVAILABLE, "Prompt release requires a compatible gateway fleet");
        }
    }

    private boolean fleetCompatible(final String namespace, final boolean allowOffline) {
        List<GatewayDataChangedListener> listeners = listeners();
        boolean nonWebsocket = hasNonWebsocketListener(listeners);
        boolean confirmed = nonWebsocket && policy.getConfirmedNonWebsocketNamespaces().contains(namespace);
        return !listeners.isEmpty() && (!nonWebsocket || confirmed) && WebsocketCollector.acceptsPromptReleases(namespace, allowOffline || confirmed);
    }

    private List<GatewayDataChangedListener> listeners() {
        return context.getBeanProvider(GatewayDataChangedListener.class).stream().toList();
    }

    private static boolean hasNonWebsocketListener(final List<GatewayDataChangedListener> listeners) {
        return listeners.stream().anyMatch(listener -> !(listener instanceof WebsocketDataChangedListener));
    }

    void publish(final PromptReleaseSnapshot snapshot) {
        PluginDO plugin = plugins.selectByName(PluginEnum.AI_PROMPT.getName());
        PromptManifest.require(Objects.nonNull(plugin));
        NamespacePluginVO row = namespaces.selectByPluginIdAndNamespaceId(plugin.getId(), snapshot.namespaceId());
        PromptManifest.require(Objects.nonNull(row) && Boolean.TRUE.equals(row.getEnabled()));
        Map<String, Integer> effectiveSorts = Map.of();
        if (Objects.equals(row.getSort(), PluginOrderResolver.DEFERRED_ORDER)) {
            effectiveSorts = PluginAnchorOrderUtils.resolveEffectiveSorts(namespaces.selectAllByNamespaceId(snapshot.namespaceId()).stream()
                    .map(pluginRow -> PluginAnchorOrderUtils.row(pluginRow.getName(), pluginRow.getSort(), pluginRow.getSortAfter(), pluginRow.getSortBefore()))
                    .toList());
        }
        PluginData data = PluginTransfer.INSTANCE.mapToData(row, effectiveSorts);
        data.setPromptRegistry(GsonUtils.getGson().toJson(snapshot));
        context.publishEvent(new DataChangedEvent(ConfigGroupEnum.PLUGIN, DataEventTypeEnum.UPDATE, List.of(data), snapshot.namespaceId()));
    }

    private static PromptRegistryStore.Key key(final String namespace) {
        return new PromptRegistryStore.Key("snapshot", namespace, "", "", "");
    }
}

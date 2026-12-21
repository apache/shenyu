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

package org.apache.shenyu.common.graph;

import com.google.gson.JsonArray;
import org.apache.commons.codec.digest.DigestUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.GraphBranchData;
import org.apache.shenyu.common.dto.GraphData;
import org.apache.shenyu.common.dto.GraphNodeData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.GraphNodeTypeEnum;
import org.apache.shenyu.common.enums.PluginEnum;
import org.apache.shenyu.common.utils.GsonUtils;

import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.stream.Collectors;

/**
 * Imports a legacy plugin catalog into a linear {@link GraphData}.
 *
 * <p>This gives operators a migration path from the {@code PluginData.sort}-ordered chain to an
 * explicit graph: the produced graph is a single common prefix of {@code PLUGIN} nodes followed by one
 * {@code END} node. Supply the runtime plugin orders to reproduce the gateway fallback for missing
 * sort values. Plugins whose name matches the
 * mandatory global/auth class (see {@code docs/plugin-graph-compatibility-audit.md}, issue #7994) are
 * marked {@code required} so the fail-closed semantics of the legacy chain are preserved.</p>
 *
 * @since 2.7.3
 */
public final class LegacyChainImporter {

    /**
     * the node id of the terminal END node produced by the importer.
     */
    public static final String END_NODE_ID = "end";

    private static final Set<String> MANDATORY_PLUGINS = Set.of(
            PluginEnum.GLOBAL.getName(),
            PluginEnum.SIGN.getName(),
            PluginEnum.JWT.getName(),
            PluginEnum.OAUTH2.getName(),
            PluginEnum.CASDOOR.getName(),
            PluginEnum.WAF.getName(),
            PluginEnum.KEY_AUTH.getName(),
            PluginEnum.BASIC_AUTH.getName());

    private LegacyChainImporter() {
    }

    /**
     * Import an ordered legacy plugin chain into a linear graph definition.
     *
     * <p>Disabled plugins and entries without a name are dropped; the remainder are ordered by
     * {@link PluginData#getSort()} ascending. Entries without a sort value are placed last.</p>
     *
     * @param plugins     the legacy plugins (need not be pre-sorted)
     * @param namespaceId the namespace to bind the graph to
     * @param graphId     the stable graph identity
     * @param revision    the revision number to publish
     * @return a linear graph of the ordered plugins
     */
    public static GraphData importLinearChain(final List<PluginData> plugins, final String namespaceId,
                                              final String graphId, final long revision) {
        return importLinearChain(plugins, namespaceId, graphId, revision, Map.of());
    }

    /**
     * Import using the installed plugins' runtime orders when their configured sort is absent.
     * Entries with neither order sort last. Equal effective orders preserve the supplied catalog order.
     *
     * @param plugins the legacy catalog in encounter order
     * @param namespaceId target namespace
     * @param graphId graph identity
     * @param revision revision number
     * @param runtimeOrders plugin name to the installed plugin's getOrder() value
     * @return a linear graph of the ordered plugins
     */
    public static GraphData importLinearChain(final List<PluginData> plugins, final String namespaceId, final String graphId,
                                              final long revision, final Map<String, Integer> runtimeOrders) {
        Objects.requireNonNull(plugins, "plugins");
        Objects.requireNonNull(runtimeOrders, "runtimeOrders");
        final List<PluginData> ordered = orderEnabled(plugins, runtimeOrders);
        final List<GraphNodeData> nodes = new ArrayList<>();
        for (int i = 0; i < ordered.size(); i++) {
            nodes.add(pluginNode(ordered.get(i), i, ordered.size()));
        }
        nodes.add(endNode());
        final GraphData graph = new GraphData();
        graph.setSchemaVersion(Constants.PLUGIN_GRAPH_SCHEMA_VERSION);
        graph.setNamespaceId(namespaceId);
        graph.setGraphId(graphId);
        graph.setRevision(revision);
        graph.setEntryNodeId(ordered.isEmpty() ? END_NODE_ID : nodeId(0));
        graph.setNodes(nodes);
        graph.setContentHash(contentHash(graph));
        return graph;
    }

    /**
     * Fingerprint the execution definition independently of its publication revision.
     * Fixed-position JSON arrays distinguish nulls and embedded delimiters. Node IDs define
     * topology, while branch and condition encounter order controls evaluation.
     *
     * @param graph the graph whose content to fingerprint
     * @return lowercase SHA-256 of the UTF-8 JSON representation
     */
    public static String contentHash(final GraphData graph) {
        final JsonArray content = new JsonArray();
        if (Objects.nonNull(graph)) {
            content.add(graph.getSchemaVersion());
            content.add(graph.getNamespaceId());
            content.add(graph.getGraphId());
            content.add(StringUtils.defaultIfBlank(graph.getDeploymentBinding(), null));
            content.add(graph.getEntryNodeId());
            if (Objects.nonNull(graph.getNodes())) {
                graph.getNodes().stream().sorted(Comparator.comparing(GraphNodeData::getNodeId))
                        .map(LegacyChainImporter::nodeContent).forEachOrdered(content::add);
            }
        }
        return DigestUtils.sha256Hex(GsonUtils.getInstance().toJson(content));
    }

    private static JsonArray nodeContent(final GraphNodeData node) {
        final JsonArray content = new JsonArray();
        content.add(node.getNodeId());
        content.add(node.getType());
        content.add(node.getPluginName());
        content.add(node.getNext());
        content.add(node.getDefaultTarget());
        content.add(node.isRequired());
        if (Objects.nonNull(node.getConditions())) {
            for (GraphBranchData branch : node.getConditions()) {
                content.add(branchContent(branch));
            }
        }
        return content;
    }

    private static JsonArray branchContent(final GraphBranchData branch) {
        final JsonArray content = new JsonArray();
        content.add(branch.getTarget());
        content.add(branch.getMatchMode());
        if (Objects.nonNull(branch.getConditions())) {
            for (ConditionData condition : branch.getConditions()) {
                final JsonArray fields = new JsonArray();
                fields.add(condition.getParamType());
                fields.add(condition.getOperator());
                fields.add(condition.getParamName());
                fields.add(condition.getParamValue());
                content.add(fields);
            }
        }
        return content;
    }

    private static List<PluginData> orderEnabled(final List<PluginData> plugins, final Map<String, Integer> runtimeOrders) {
        return plugins.stream()
                .filter(Objects::nonNull)
                .filter(plugin -> !Boolean.FALSE.equals(plugin.getEnabled()))
                .filter(plugin -> StringUtils.isNotBlank(plugin.getName()))
                .sorted(Comparator.comparingInt(plugin -> Objects.nonNull(plugin.getSort()) ? plugin.getSort()
                        : Objects.requireNonNullElse(runtimeOrders.get(plugin.getName()), Integer.MAX_VALUE)))
                .collect(Collectors.toList());
    }

    private static GraphNodeData pluginNode(final PluginData plugin, final int index, final int total) {
        final GraphNodeData node = new GraphNodeData();
        node.setNodeId(nodeId(index));
        node.setType(GraphNodeTypeEnum.PLUGIN.getName());
        node.setPluginName(plugin.getName());
        node.setRequired(MANDATORY_PLUGINS.contains(plugin.getName()));
        node.setNext(index == total - 1 ? END_NODE_ID : nodeId(index + 1));
        return node;
    }

    private static GraphNodeData endNode() {
        final GraphNodeData node = new GraphNodeData();
        node.setNodeId(END_NODE_ID);
        node.setType(GraphNodeTypeEnum.END.getName());
        return node;
    }

    private static String nodeId(final int index) {
        return "n" + index;
    }
}

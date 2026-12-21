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

import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.GraphBranchData;
import org.apache.shenyu.common.dto.GraphData;
import org.apache.shenyu.common.dto.GraphNodeData;
import org.apache.shenyu.common.dto.PluginData;
import org.apache.shenyu.common.enums.GraphNodeTypeEnum;
import org.junit.jupiter.api.Test;

import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Set;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.contains;
import static org.hamcrest.Matchers.empty;
import static org.hamcrest.Matchers.is;
import static org.hamcrest.Matchers.not;

/**
 * Test case for {@link LegacyChainImporter}.
 */
public class LegacyChainImporterTest {

    private static final Set<String> PLUGINS = Set.of("global", "sign", "divide", "response");

    private final GraphValidator validator = new GraphValidator(PLUGINS);

    @Test
    public void testImportReproducesLegacySortOrder() {
        final List<PluginData> plugins = Arrays.asList(
                plugin("divide", 200, true),
                plugin("global", -1, true),
                plugin("response", 420, true),
                plugin("sign", 20, true));
        final GraphData graph = LegacyChainImporter.importLinearChain(plugins, "ns-test", "g-import", 7L);

        assertThat(graph.getSchemaVersion(), is(Constants.PLUGIN_GRAPH_SCHEMA_VERSION));
        assertThat(graph.getNamespaceId(), is("ns-test"));
        assertThat(graph.getGraphId(), is("g-import"));
        assertThat(graph.getRevision(), is(7L));
        assertThat(graph.getEntryNodeId(), is("n0"));

        final List<GraphNodeData> nodes = graph.getNodes();
        assertThat(nodes.size(), is(5));
        assertThat(nodes.get(0).getPluginName(), is("global"));
        assertThat(nodes.get(0).isRequired(), is(true));
        assertThat(nodes.get(0).getNext(), is("n1"));
        assertThat(nodes.get(1).getPluginName(), is("sign"));
        assertThat(nodes.get(1).isRequired(), is(true));
        assertThat(nodes.get(2).getPluginName(), is("divide"));
        assertThat(nodes.get(2).isRequired(), is(false));
        assertThat(nodes.get(3).getPluginName(), is("response"));
        assertThat(nodes.get(3).getNext(), is(LegacyChainImporter.END_NODE_ID));
        assertThat(nodes.get(4).getType(), is(GraphNodeTypeEnum.END.getName()));
    }

    @Test
    public void testRuntimeOrderIsUsedOnlyWhenSortIsMissing() {
        final PluginData missing = plugin("custom", 0, true);
        missing.setSort(null);
        final List<PluginData> plugins = List.of(plugin("sign", 20, true), missing, plugin("divide", 10, true));
        final GraphData withCatalog = LegacyChainImporter.importLinearChain(plugins, "ns", "graph", 1L, Map.of("custom", 10, "sign", 0));
        assertThat(withCatalog.getNodes().stream().map(GraphNodeData::getPluginName).toList(), contains("custom", "divide", "sign", null));
        final GraphData withoutCatalog = LegacyChainImporter.importLinearChain(plugins, "ns", "graph", 1L);
        assertThat(withoutCatalog.getNodes().stream().map(GraphNodeData::getPluginName).toList(), contains("divide", "sign", "custom", null));
    }

    @Test
    public void testImportSkipsDisabledPlugins() {
        final List<PluginData> plugins = Arrays.asList(
                plugin("global", -1, true),
                plugin("sign", 20, false),
                plugin("divide", 200, true));
        final GraphData graph = LegacyChainImporter.importLinearChain(plugins, "ns-test", "g-import", 1L);
        assertThat(graph.getNodes().size(), is(3));
        assertThat(graph.getNodes().get(1).getPluginName(), is("divide"));
    }

    @Test
    public void testImportEmptyChainYieldsSingleEnd() {
        final GraphData graph = LegacyChainImporter.importLinearChain(Collections.emptyList(), "ns-test", "g-empty", 1L);
        assertThat(graph.getEntryNodeId(), is(LegacyChainImporter.END_NODE_ID));
        assertThat(graph.getNodes().size(), is(1));
        assertThat(graph.getNodes().get(0).getType(), is(GraphNodeTypeEnum.END.getName()));
        assertThat(validator.validate(graph), is(empty()));
    }

    @Test
    public void testImportedGraphPassesValidationAndCompiles() {
        final List<PluginData> plugins = Arrays.asList(
                plugin("global", -1, true),
                plugin("sign", 20, true),
                plugin("divide", 200, true),
                plugin("response", 420, true));
        final GraphData graph = LegacyChainImporter.importLinearChain(plugins, "ns-test", "g-import", 1L);
        assertThat(validator.validate(graph), is(empty()));
        final GraphPlan plan = new GraphCompiler(validator).compile(graph);
        assertThat(plan.getEntryNodeId(), is("n0"));
        assertThat(plan.getSuccessors("n3"), is(Collections.singletonList(LegacyChainImporter.END_NODE_ID)));
    }

    @Test
    public void testContentHashIsDeterministicAndContentSensitive() {
        final List<PluginData> plugins = Arrays.asList(plugin("global", -1, true), plugin("divide", 200, true));
        final GraphData first = LegacyChainImporter.importLinearChain(plugins, "ns-test", "g-import", 1L);
        final GraphData second = LegacyChainImporter.importLinearChain(plugins, "ns-test", "g-import", 1L);
        assertThat(first.getContentHash(), is(second.getContentHash()));

        final GraphData changed = LegacyChainImporter.importLinearChain(
                Arrays.asList(plugin("global", -1, true), plugin("response", 420, true)), "ns-test", "g-import", 1L);
        assertThat(changed.getContentHash(), is(not(first.getContentHash())));
    }

    @Test
    public void testHashPinsCanonicalFormatAndIgnoresRevisionAndNodeOrder() {
        final GraphData graph = LegacyChainImporter.importLinearChain(List.of(plugin("global", 1, true)), "ns", "g", 1L);
        final String hash = graph.getContentHash();
        assertThat(hash, is("0bf1c07dc221373e5d34a729ae4e690c998a3df065f4f37bf24334a8bdbad37e"));
        Collections.reverse(graph.getNodes());
        graph.setRevision(2L);
        graph.setContentHash("ignored");
        graph.setDeploymentBinding(" ");
        assertThat(LegacyChainImporter.contentHash(graph), is(hash));
        graph.setDeploymentBinding("blue");
        assertThat(LegacyChainImporter.contentHash(graph), is(not(hash)));
        graph.setDeploymentBinding(null);
        graph.setEntryNodeId("end");
        assertThat(LegacyChainImporter.contentHash(graph), is(not(hash)));
    }

    @Test
    public void testHashPreservesBranchOrderMatchModeAndConditionFields() {
        final GraphData graph = LegacyChainImporter.importLinearChain(List.of(), "ns", "g", 1L);
        final ConditionData condition = new ConditionData();
        condition.setParamType("header");
        condition.setOperator("match");
        condition.setParamName("x-tenant");
        condition.setParamValue("a|b");
        final GraphBranchData first = new GraphBranchData(List.of(condition), 0, "end");
        final GraphBranchData second = new GraphBranchData(List.of(condition), 1, "end");
        final GraphNodeData route = new GraphNodeData();
        route.setNodeId("choice");
        route.setType(GraphNodeTypeEnum.CHOICE.getName());
        route.setDefaultTarget("end");
        route.setConditions(List.of(first, second));
        graph.getNodes().add(route);
        graph.setEntryNodeId("choice");
        final String hash = LegacyChainImporter.contentHash(graph);
        route.setConditions(List.of(second, first));
        assertThat(LegacyChainImporter.contentHash(graph), is(not(hash)));
        route.setConditions(List.of(first, second));
        first.setMatchMode(1);
        assertThat(LegacyChainImporter.contentHash(graph), is(not(hash)));
        first.setMatchMode(0);
        condition.setParamName("x-tenant|a");
        condition.setParamValue("b");
        assertThat(LegacyChainImporter.contentHash(graph), is(not(hash)));
        condition.setParamName("x-tenant");
        condition.setParamValue("a|b");
        assertThat(LegacyChainImporter.contentHash(graph), is(hash));
    }

    private PluginData plugin(final String name, final int sort, final boolean enabled) {
        return PluginData.builder().id(name).name(name).role("0").enabled(enabled).sort(sort).build();
    }
}

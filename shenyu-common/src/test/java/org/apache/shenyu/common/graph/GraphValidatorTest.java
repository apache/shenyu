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
import org.apache.shenyu.common.enums.GraphNodeTypeEnum;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.NullAndEmptySource;
import org.junit.jupiter.params.provider.NullSource;
import org.junit.jupiter.params.provider.ValueSource;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Set;

import static org.hamcrest.MatcherAssert.assertThat;
import static org.hamcrest.Matchers.contains;
import static org.hamcrest.Matchers.containsString;
import static org.hamcrest.Matchers.empty;
import static org.hamcrest.Matchers.hasItem;
import static org.hamcrest.Matchers.in;
import static org.hamcrest.Matchers.is;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.clearInvocations;
import static org.mockito.Mockito.mockingDetails;
import static org.mockito.Mockito.spy;

/**
 * Test case for {@link GraphValidator}.
 */
public class GraphValidatorTest {

    private static final Set<String> PLUGINS = Set.of(
            "global", "sign", "divide", "response", "grpc", "mock", "rewrite", "uri");

    private final GraphValidator validator = new GraphValidator(PLUGINS);

    @Test
    public void testNullGraphRejected() {
        assertThat(validator.validate(null), hasItem(containsString("must not be null")));
    }

    @Test
    public void testValidLinearGraph() {
        final GraphData graph = linearGraph();
        assertThat(validator.validate(graph), is(empty()));
    }

    @Test
    public void testValidChoiceGraph() {
        final GraphData graph = choiceGraph();
        assertThat(validator.validate(graph), is(empty()));
    }

    @Test
    public void testUnsupportedSchemaVersion() {
        final GraphData graph = linearGraph();
        graph.setSchemaVersion(2);
        assertThat(validator.validate(graph), hasItem(containsString("unsupported schemaVersion")));
    }

    @Test
    public void testBlankIdentityRejected() {
        final GraphData graph = linearGraph();
        graph.setGraphId(" ");
        graph.setNamespaceId(null);
        graph.setEntryNodeId("");
        final List<String> violations = validator.validate(graph);
        assertThat(violations, hasItem(containsString("graphId must not be blank")));
        assertThat(violations, hasItem(containsString("namespaceId must not be blank")));
        assertThat(violations, hasItem(containsString("entryNodeId must not be blank")));
    }

    @ParameterizedTest
    @NullAndEmptySource
    @ValueSource(strings = " ")
    public void testMissingEntryReportsValidationError(final String entry) {
        final GraphData graph = graph(entry, end("end"));
        assertThat(validator.validate(graph), contains("entryNodeId must not be blank"));
        final GraphValidationException ex = assertThrows(GraphValidationException.class, () -> new GraphCompiler(validator).compile(graph));
        assertThat(ex.getViolations(), contains("entryNodeId must not be blank"));
    }

    @Test
    public void testEmptyNodesRejected() {
        final GraphData graph = linearGraph();
        graph.setNodes(Collections.emptyList());
        assertThat(validator.validate(graph), hasItem(containsString("nodes must not be empty")));
    }

    @Test
    public void testDuplicateNodeIdRejected() {
        final GraphData graph = graph("n0",
                plugin("n0", "global", "n1"),
                plugin("n0", "sign", "end"),
                end("end"));
        assertThat(validator.validate(graph), hasItem(containsString("duplicate nodeId 'n0'")));
    }

    @Test
    public void testUnknownNodeTypeRejected() {
        final GraphNodeData bad = new GraphNodeData();
        bad.setNodeId("n1");
        bad.setType("SWITCH");
        final GraphData graph = graph("n0", plugin("n0", "global", "n1"), bad, end("end"));
        assertThat(validator.validate(graph), hasItem(containsString("unknown type 'SWITCH'")));
    }

    @Test
    public void testEntryReferencesMissingNode() {
        final GraphData graph = linearGraph();
        graph.setEntryNodeId("ghost");
        assertThat(validator.validate(graph), hasItem(containsString("entryNodeId 'ghost' does not reference a node")));
    }

    @Test
    public void testDanglingPluginNextRejected() {
        final GraphData graph = graph("n0",
                plugin("n0", "global", "ghost"),
                end("end"));
        assertThat(validator.validate(graph), hasItem(containsString("successor 'next' -> unknown node 'ghost'")));
    }

    @Test
    public void testChoiceWithoutDefaultTargetRejected() {
        final GraphNodeData choice = choice("c", null, branch("n1", condition("req_method", "GET")));
        final GraphData graph = graph("n0",
                plugin("n0", "global", "c"),
                choice,
                plugin("n1", "divide", "end"),
                end("end"));
        assertThat(validator.validate(graph), hasItem(containsString("must declare a defaultTarget")));
    }

    @Test
    public void testMissingEntryStillReportsInvalidChoiceReferences() {
        final GraphData graph = graph("missing", choice("route", "fallback", branch("target", condition("req_method", "GET"))));
        final List<String> violations = validator.validate(graph);
        assertThat(violations, hasItem(containsString("entryNodeId 'missing' does not reference a node")));
        assertThat(violations, hasItem(containsString("branch target 'target' -> unknown node")));
        assertThat(violations, hasItem(containsString("defaultTarget 'fallback' -> unknown node")));
    }

    @Test
    public void testChoiceBranchUnknownTargetRejected() {
        final GraphNodeData choice = choice("c", "n1", branch("ghost", condition("req_method", "GET")));
        final GraphData graph = graph("n0",
                plugin("n0", "global", "c"),
                choice,
                plugin("n1", "divide", "end"),
                end("end"));
        assertThat(validator.validate(graph), hasItem(containsString("branch target 'ghost' -> unknown node")));
    }

    @ParameterizedTest
    @NullAndEmptySource
    public void testBranchesRequireConditions(final List<ConditionData> conditions) {
        final GraphNodeData choice = choice("route", "default",
                new GraphBranchData(conditions, 0, "and"), new GraphBranchData(conditions, 1, "or"));
        final GraphData graph = graph("route", choice, end("and"), end("or"), end("default"));
        final GraphValidationException ex = assertThrows(GraphValidationException.class, () -> new GraphCompiler(validator).compile(graph));
        assertThat(ex.getViolations(), contains("branch to 'and' on CHOICE node 'route' must declare at least one condition",
                "branch to 'or' on CHOICE node 'route' must declare at least one condition"));
    }

    @ParameterizedTest
    @NullSource
    @ValueSource(ints = {-1, 2})
    public void testInvalidMatchModeRejectedDuringCompilation(final Integer mode) {
        final GraphBranchData branch = branch("end", condition("req_method", "GET"));
        branch.setMatchMode(mode);
        final GraphData graph = graph("route", choice("route", "end", branch), end("end"));
        final GraphValidationException ex = assertThrows(GraphValidationException.class, () -> new GraphCompiler(validator).compile(graph));
        assertThat(ex.getViolations(), contains("branch to 'end' on CHOICE node 'route' has invalid matchMode " + mode + " (expected 0 or 1)"));
    }

    @Test
    public void testNullConditionRejectedBeforeBinding() {
        final GraphData graph = graph("route", choice("route", "end", branch("end", (ConditionData) null)), end("end"));
        assertThat(validator.validate(graph), contains("branch to 'end' on CHOICE node 'route' contains a null condition"));
    }

    @Test
    public void testDuplicateBranchesRejected() {
        final GraphNodeData choice = choice("c", "n1",
                branch("n1", condition("req_method", "GET")),
                branch("n1", condition("req_method", "GET")));
        final GraphData graph = graph("n0",
                plugin("n0", "global", "c"),
                choice,
                plugin("n1", "divide", "end"),
                end("end"));
        assertThat(validator.validate(graph), hasItem(containsString("duplicate branch")));
    }

    @Test
    public void testCycleRejected() {
        final GraphData graph = graph("n0",
                plugin("n0", "global", "n1"),
                plugin("n1", "divide", "n0"));
        assertCycleViolation(graph, "n0 -> n1 -> n0", "n1 -> n0 -> n1");
    }

    @Test
    public void testCyclePathExcludesPrefixAndDownstreamNodes() {
        final GraphData graph = graph("prefix", end("tail"),
                plugin("prefix", "global", "a"), plugin("a", "sign", "b"), plugin("b", "divide", "route"),
                choice("route", "tail", branch("a", condition("req_method", "GET"))));
        assertCycleViolation(graph, "a -> b -> route -> a", "b -> route -> a -> b", "route -> a -> b -> route");
    }

    @Test
    public void testReportsOneOfTwoIndependentCycles() {
        final GraphData graph = graph("entry", choice("entry", "left", branch("right", condition("req_method", "GET"))),
                plugin("left", "mock", "left"), plugin("right", "sign", "other"), plugin("other", "divide", "right"));
        assertCycleViolation(graph, "left -> left", "right -> other -> right", "other -> right -> other");
    }

    @Test
    public void testOverlappingCyclesReportOneClosedPath() {
        final GraphData graph = graph("join", choice("join", "left", branch("right", condition("req_method", "GET"))),
                plugin("left", "mock", "join"), plugin("right", "divide", "join"));
        assertCycleViolation(graph, "join -> left -> join", "left -> join -> left", "join -> right -> join", "right -> join -> right");
    }

    @Test
    public void testUnreachableNodeRejected() {
        final GraphData graph = graph("n0",
                plugin("n0", "global", "end"),
                plugin("orphan", "mock", "end"),
                end("end"));
        assertThat(validator.validate(graph), hasItem(containsString("node 'orphan' is not reachable")));
    }

    @Test
    public void testNoPathToEndRejected() {
        final GraphData graph = graph("n0",
                plugin("n0", "global", "n1"),
                plugin("n1", "divide", null));
        final List<String> violations = validator.validate(graph);
        assertThat(violations, hasItem(containsString("must have exactly one successor")));
    }

    @Test
    public void testSharedDeadEndIsCheckedIndependentlyOfIncomingPaths() {
        final GraphNodeData tail = spy(plugin("tail", "response", null));
        validator.validate(graph("tail", tail));
        final int callsWithOnePath = mockingDetails(tail).getInvocations().size();
        clearInvocations(tail);
        final GraphNodeData route = choice("route", "left", branch("right", condition("req_method", "GET")));
        final GraphData graph = graph("route", route, plugin("left", "mock", "tail"), plugin("right", "divide", "tail"), tail, end("orphan"));
        final List<String> violations = validator.validate(graph);
        assertThat(violations, hasItem(containsString("has no path terminating at an END node")));
        assertThat(violations, hasItem(containsString("node 'orphan' is not reachable")));
        assertThat(mockingDetails(tail).getInvocations().size(), is(callsWithOnePath));
    }

    @Test
    public void testDisconnectedCycleIsStillReported() {
        final GraphData graph = graph("end", end("end"), plugin("loop", "mock", "loop"));
        final List<String> violations = validator.validate(graph);
        assertThat(violations, hasItem("graph 'g-test' contains a cycle: loop -> loop"));
        assertThat(violations, hasItem(containsString("node 'loop' is not reachable")));
    }

    @Test
    public void testPluginWithoutNameRejected() {
        final GraphData graph = graph("n0",
                plugin("n0", null, "end"),
                end("end"));
        assertThat(validator.validate(graph), hasItem(containsString("must bind a pluginName")));
    }

    @Test
    public void testEndNodeWithNextRejected() {
        final GraphNodeData badEnd = end("end");
        badEnd.setNext("n0");
        final GraphData graph = graph("n0", plugin("n0", "global", "end"), badEnd);
        assertThat(validator.validate(graph), hasItem(containsString("END node 'end' must not declare a successor")));
    }

    @Test
    public void testRequiredPluginMissingFromCatalogFailsClosed() {
        final GraphNodeData required = plugin("n0", "global", "end");
        required.setRequired(true);
        final GraphData graph = graph("n0", required, end("end"));
        final GraphValidator emptyCatalog = new GraphValidator(Set.of());
        assertThat(emptyCatalog.validate(graph), hasItem(containsString("required PLUGIN node 'n0' binds plugin 'global' which is not installed")));
    }

    @Test
    public void testOptionalPluginMissingFromCatalogRejected() {
        final GraphData graph = graph("n0", plugin("n0", "unknownPlugin", "end"), end("end"));
        assertThat(validator.validate(graph), hasItem(containsString("which is not installed")));
    }

    @Test
    public void testDuplicatePluginOnPathRejected() {
        final GraphNodeData choice = choice("c", "n2",
                branch("n1", condition("req_method", "GET")));
        final GraphData graph = graph("n0",
                plugin("n0", "divide", "c"),
                choice,
                plugin("n1", "divide", "end"),
                plugin("n2", "mock", "end"),
                end("end"));
        assertThat(validator.validate(graph), hasItem(containsString("executes plugin 'divide' more than once")));
    }

    @Test
    public void testPluginIdentityAcrossChoiceAndConvergence() {
        final GraphNodeData route = choice("route", "left", branch("right", condition("req_method", "GET")));
        final GraphNodeData right = plugin("right", "mock", "join");
        final GraphNodeData join = plugin("join", "response", "end");
        final GraphData graph = graph("route", join, end("end"), right, plugin("left", "mock", "join"), route);
        assertThat(validator.validate(graph), is(empty()));

        right.setPluginName("response");
        assertThat(validator.validate(graph), hasItem(containsString("node 'join' executes plugin 'response' more than once")));
    }

    @Test
    public void testLongestIncomingPathAtConvergence() {
        final GraphNodeData route = choice("route", "join", branch("extra", condition("req_method", "GET")));
        final GraphData graph = graph("route", end("end"), plugin("join", "response", "end"), route, plugin("extra", "mock", "join"));
        assertThat(new GraphValidator(GraphLimits.builder().maxPathLength(4).build(), PLUGINS).validate(graph), is(empty()));
        assertThat(new GraphValidator(GraphLimits.builder().maxPathLength(3).build(), PLUGINS).validate(graph),
                hasItem(containsString("path of length 4 exceeding max 3")));
    }

    @Test
    public void testMaxNodesLimit() {
        final GraphValidator small = new GraphValidator(GraphLimits.builder().maxNodes(2).build(), PLUGINS);
        assertThat(small.validate(linearGraph()), hasItem(containsString("exceeding max 2")));
    }

    @Test
    public void testMaxOutDegreeLimit() {
        final GraphValidator small = new GraphValidator(GraphLimits.builder().maxOutDegree(1).build(), PLUGINS);
        final GraphNodeData choice = choice("c", "n3",
                branch("n1", condition("req_method", "GET")),
                branch("n2", condition("req_method", "POST")));
        final GraphData graph = graph("n0",
                plugin("n0", "global", "c"),
                choice,
                plugin("n1", "divide", "end"),
                plugin("n2", "mock", "end"),
                plugin("n3", "uri", "end"),
                end("end"));
        assertThat(small.validate(graph), hasItem(containsString("exceeding max out-degree 1")));
    }

    @Test
    public void testDefaultTargetConsumesAnOutgoingEdge() {
        final GraphData graph = graph("c", choice("c", "end", branch("end", condition("req_method", "GET"))), end("end"));
        final GraphValidator small = new GraphValidator(GraphLimits.builder().maxOutDegree(1).build(), PLUGINS);
        assertThat(small.validate(graph), hasItem(containsString("2 edges, exceeding max out-degree 1")));
    }

    @Test
    public void testInvalidBranchWithinBudgetStillReportsCycle() {
        final GraphData graph = graph("c", choice("c", "end", branch("c")), end("end"));
        final List<String> violations = validator.validate(graph);
        assertThat(violations, hasItem(containsString("must declare at least one condition")));
        assertThat(violations, hasItem(containsString("contains a cycle: c -> c")));
    }

    @Test
    public void testNamedLimitsCaptureIndependentSnapshots() {
        final GraphLimits.Builder builder = GraphLimits.builder().maxNodes(11).maxEdges(12).maxConditionsPerGraph(13)
                .maxOutDegree(14).maxConditionsPerBranch(15).maxPathLength(16).maxForkRecursionDepth(17)
                .maxRetainedRevisions(18).maxGraphsPerNamespace(19);
        final GraphLimits limits = builder.build();
        assertThat(builder.maxNodes(1).build().getMaxNodes(), is(1));
        assertThat(limits.getMaxNodes(), is(11));
        assertThat(limits.getMaxEdges(), is(12));
        assertThat(limits.getMaxConditionsPerGraph(), is(13));
        assertThat(limits.getMaxOutDegree(), is(14));
        assertThat(limits.getMaxConditionsPerBranch(), is(15));
        assertThat(limits.getMaxPathLength(), is(16));
        assertThat(limits.getMaxForkRecursionDepth(), is(17));
        assertThat(limits.getMaxRetainedRevisions(), is(18));
        assertThat(limits.getMaxGraphsPerNamespace(), is(19));
        assertThat(GraphLimits.builder().maxNodes(1).build().getMaxEdges(), is(GraphLimits.DEFAULT_MAX_EDGES));
    }

    @Test
    public void testGraphWideBudgetsCountAllDeclaredEdgesAndConditions() {
        final GraphData graph = graph("start", plugin("start", "global", "first"),
                choice("first", "end", branch("second", condition("req_method", "GET"), condition("uri", "/x"))),
                choice("second", "end", branch("end", condition("req_method", "POST"))), end("end"));
        final GraphLimits defaults = GraphLimits.defaults();
        assertThat(defaults.getMaxEdges(), is(512));
        assertThat(defaults.getMaxConditionsPerGraph(), is(1024));
        assertThat(new GraphValidator(GraphLimits.builder().maxEdges(5).maxConditionsPerGraph(3).build(), PLUGINS).validate(graph), is(empty()));
        final List<String> violations = new GraphValidator(GraphLimits.builder().maxEdges(4).maxConditionsPerGraph(2).build(), PLUGINS).validate(graph);
        assertThat(violations, hasItem("graph 'g-test' has 5 edges, exceeding max 4"));
        assertThat(violations, hasItem("graph 'g-test' has 3 conditions, exceeding max 2"));
    }

    @Test
    public void testMaxConditionsPerBranchLimit() {
        final GraphValidator small = new GraphValidator(GraphLimits.builder().maxConditionsPerBranch(1).build(), PLUGINS);
        final GraphNodeData choice = choice("c", "n1",
                branch("n1", condition("req_method", "GET"), condition("uri", "/x")));
        final GraphData graph = graph("n0",
                plugin("n0", "global", "c"),
                choice,
                plugin("n1", "divide", "end"),
                end("end"));
        assertThat(small.validate(graph), hasItem(containsString("exceeding max 1")));
    }

    @Test
    public void testMaxPathLengthLimit() {
        final GraphValidator small = new GraphValidator(GraphLimits.builder().maxPathLength(2).build(), PLUGINS);
        assertThat(small.validate(linearGraph()), hasItem(containsString("exceeding max 2")));
    }

    @Test
    public void testValidateOrThrowRaises() {
        final GraphData graph = linearGraph();
        graph.setEntryNodeId("ghost");
        final GraphValidationException ex = assertThrows(GraphValidationException.class, () -> validator.validateOrThrow(graph));
        assertThat(ex.getViolations(), hasItem(containsString("does not reference a node")));
    }

    @Test
    public void testValidateOrThrowPassesForValidGraph() {
        validator.validateOrThrow(linearGraph());
        validator.validateOrThrow(choiceGraph());
    }

    private void assertCycleViolation(final GraphData graph, final String... possiblePaths) {
        final GraphValidationException ex = assertThrows(GraphValidationException.class, () -> new GraphCompiler(validator).compile(graph));
        final List<String> messages = Arrays.stream(possiblePaths).map(path -> "graph '" + graph.getGraphId() + "' contains a cycle: " + path).toList();
        assertThat(ex.getViolations(), contains(in(messages)));
    }

    private GraphData linearGraph() {
        return graph("n0",
                plugin("n0", "global", "n1", true),
                plugin("n1", "sign", "n2", true),
                plugin("n2", "divide", "n3"),
                plugin("n3", "response", "end"),
                end("end"));
    }

    private GraphData choiceGraph() {
        final GraphNodeData choice = choice("c", "n2", branch("n1", condition("req_method", "grpc")));
        return graph("n0",
                plugin("n0", "global", "c", true),
                choice,
                plugin("n1", "grpc", "n3"),
                plugin("n2", "divide", "n3"),
                plugin("n3", "response", "end"),
                end("end"));
    }

    private GraphData graph(final String entry, final GraphNodeData... nodes) {
        final GraphData graph = new GraphData();
        graph.setSchemaVersion(Constants.PLUGIN_GRAPH_SCHEMA_VERSION);
        graph.setNamespaceId("ns-test");
        graph.setGraphId("g-test");
        graph.setRevision(1L);
        graph.setContentHash("hash");
        graph.setEntryNodeId(entry);
        graph.setNodes(new ArrayList<>(Arrays.asList(nodes)));
        return graph;
    }

    private GraphNodeData plugin(final String id, final String pluginName, final String next) {
        return plugin(id, pluginName, next, false);
    }

    private GraphNodeData plugin(final String id, final String pluginName, final String next, final boolean required) {
        final GraphNodeData node = new GraphNodeData();
        node.setNodeId(id);
        node.setType(GraphNodeTypeEnum.PLUGIN.getName());
        node.setPluginName(pluginName);
        node.setNext(next);
        node.setRequired(required);
        return node;
    }

    private GraphNodeData end(final String id) {
        final GraphNodeData node = new GraphNodeData();
        node.setNodeId(id);
        node.setType(GraphNodeTypeEnum.END.getName());
        return node;
    }

    private GraphNodeData choice(final String id, final String defaultTarget, final GraphBranchData... branches) {
        final GraphNodeData node = new GraphNodeData();
        node.setNodeId(id);
        node.setType(GraphNodeTypeEnum.CHOICE.getName());
        node.setDefaultTarget(defaultTarget);
        node.setConditions(new ArrayList<>(Arrays.asList(branches)));
        return node;
    }

    private GraphBranchData branch(final String target, final ConditionData... conditions) {
        return new GraphBranchData(new ArrayList<>(Arrays.asList(conditions)), 0, target);
    }

    private ConditionData condition(final String paramType, final String paramValue) {
        final ConditionData data = new ConditionData();
        data.setParamType(paramType);
        data.setOperator("match");
        data.setParamValue(paramValue);
        return data;
    }
}

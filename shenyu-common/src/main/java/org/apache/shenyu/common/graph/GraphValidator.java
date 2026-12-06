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

import org.apache.commons.collections4.MapUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.GraphBranchData;
import org.apache.shenyu.common.dto.GraphData;
import org.apache.shenyu.common.dto.GraphNodeData;
import org.apache.shenyu.common.enums.GraphNodeTypeEnum;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.BitSet;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.stream.Collectors;

/**
 * Validates a {@link GraphData} against the Phase-1 contract before it may be compiled.
 *
 * <p>Validation is fail-closed and reports every violation at once (each naming the offending node id
 * or plugin name). It enforces the rules derived in {@code docs/plugin-graph-compatibility-audit.md}
 * (issue #7994) section 5: header/schema integrity, unique node ids, resource limits, per-type node
 * shape, installed-plugin catalog resolution, CHOICE determinism, reference integrity, acyclicity,
 * reachability, and path-wise checks (bounded length, no plugin executed twice on a path, termination
 * at an {@code END} node).</p>
 *
 * @since 2.7.2
 */
public final class GraphValidator {

    /**
     * The schema major version accepted in Phase 1.
     *
     * @deprecated use {@link Constants#PLUGIN_GRAPH_SCHEMA_VERSION}
     */
    @Deprecated
    public static final int SUPPORTED_SCHEMA_VERSION = Constants.PLUGIN_GRAPH_SCHEMA_VERSION;

    private final GraphLimits limits;

    private final Set<String> installedPlugins;

    /**
     * Instantiates a new GraphValidator with the default limits.
     *
     * @param installedPlugins the names of plugins installed in the runtime catalog
     */
    public GraphValidator(final Set<String> installedPlugins) {
        this(GraphLimits.defaults(), installedPlugins);
    }

    /**
     * Instantiates a new GraphValidator.
     *
     * @param limits           the resource limits to enforce
     * @param installedPlugins the names of plugins installed in the runtime catalog
     */
    public GraphValidator(final GraphLimits limits, final Set<String> installedPlugins) {
        this.limits = Objects.requireNonNull(limits, "limits");
        this.installedPlugins = Objects.requireNonNull(installedPlugins, "installedPlugins");
    }

    /**
     * Validate a graph, returning all violations.
     *
     * @param graph the graph to validate
     * @return the ordered, de-duplicated list of violations; empty when the graph is valid
     */
    public List<String> validate(final GraphData graph) {
        final List<String> violations = new ArrayList<>();
        if (Objects.isNull(graph)) {
            violations.add("graph must not be null");
            return violations;
        }
        validateHeader(graph, violations);
        final Map<String, GraphNodeData> byId = indexNodes(graph, violations);
        if (MapUtils.isEmpty(byId)) {
            return dedupe(violations);
        }
        final boolean withinLimits = validateLimits(graph, byId, violations);
        validateNodeShape(byId, violations);
        if (withinLimits) {
            validateChoiceBranches(byId, violations);
        }
        if (validateReferences(graph, byId, violations) && withinLimits) {
            validateTopology(graph, byId, violations);
        }
        return dedupe(violations);
    }

    /**
     * Validate a graph or throw.
     *
     * @param graph the graph to validate
     * @throws GraphValidationException when the graph has at least one violation
     */
    public void validateOrThrow(final GraphData graph) {
        final List<String> violations = validate(graph);
        if (!violations.isEmpty()) {
            throw new GraphValidationException(violations);
        }
    }

    private List<String> dedupe(final List<String> violations) {
        return violations.stream().distinct().collect(Collectors.toList());
    }

    private void validateHeader(final GraphData graph, final List<String> violations) {
        if (graph.getSchemaVersion() != Constants.PLUGIN_GRAPH_SCHEMA_VERSION) {
            violations.add("unsupported schemaVersion " + graph.getSchemaVersion() + ", expected " + Constants.PLUGIN_GRAPH_SCHEMA_VERSION);
        }
        if (StringUtils.isBlank(graph.getGraphId())) {
            violations.add("graphId must not be blank");
        }
        if (StringUtils.isBlank(graph.getNamespaceId())) {
            violations.add("namespaceId must not be blank");
        }
        if (Objects.isNull(graph.getNodes()) || graph.getNodes().isEmpty()) {
            violations.add("nodes must not be empty");
        }
        if (StringUtils.isBlank(graph.getEntryNodeId())) {
            violations.add("entryNodeId must not be blank");
        }
    }

    private Map<String, GraphNodeData> indexNodes(final GraphData graph, final List<String> violations) {
        final Map<String, GraphNodeData> byId = new LinkedHashMap<>();
        if (Objects.isNull(graph.getNodes())) {
            return byId;
        }
        for (GraphNodeData node : graph.getNodes()) {
            if (Objects.isNull(node) || StringUtils.isBlank(node.getNodeId())) {
                violations.add("every node must have a non-blank nodeId");
                continue;
            }
            if (byId.containsKey(node.getNodeId())) {
                violations.add("duplicate nodeId '" + node.getNodeId() + "'");
                continue;
            }
            if (!GraphNodeTypeEnum.isValidName(node.getType())) {
                violations.add("node '" + node.getNodeId() + "' has unknown type '" + node.getType() + "'");
            }
            byId.put(node.getNodeId(), node);
        }
        return byId;
    }

    private boolean validateLimits(final GraphData graph, final Map<String, GraphNodeData> byId, final List<String> violations) {
        final int initialViolations = violations.size();
        checkGraphLimit(graph.getGraphId(), "nodes", graph.getNodes().size(), limits.getMaxNodes(), violations);
        long edges = 0;
        long conditions = 0;
        for (GraphNodeData node : byId.values()) {
            if (GraphTopology.isPlugin(node) && StringUtils.isNotBlank(node.getNext())) {
                edges++;
            } else if (GraphTopology.isChoice(node)) {
                final long branches = Objects.isNull(node.getConditions()) ? 0 : node.getConditions().size();
                final long outgoing = branches + (StringUtils.isBlank(node.getDefaultTarget()) ? 0 : 1);
                edges += outgoing;
                if (outgoing > limits.getMaxOutDegree()) {
                    violations.add("CHOICE node '%s' has %d edges, exceeding max out-degree %d".formatted(node.getNodeId(), outgoing, limits.getMaxOutDegree()));
                }
                conditions += validateBranchConditionCount(node, violations);
            }
        }
        checkGraphLimit(graph.getGraphId(), "edges", edges, limits.getMaxEdges(), violations);
        checkGraphLimit(graph.getGraphId(), "conditions", conditions, limits.getMaxConditionsPerGraph(), violations);
        return violations.size() == initialViolations;
    }

    private void checkGraphLimit(final String graphId, final String resource, final long count, final int maximum, final List<String> violations) {
        if (count > maximum) {
            violations.add("graph '%s' has %d %s, exceeding max %d".formatted(graphId, count, resource, maximum));
        }
    }

    private long validateBranchConditionCount(final GraphNodeData node, final List<String> violations) {
        if (Objects.isNull(node.getConditions())) {
            return 0;
        }
        long total = 0;
        for (GraphBranchData branch : node.getConditions()) {
            if (Objects.isNull(branch)) {
                continue;
            }
            final int conditions = Objects.isNull(branch.getConditions()) ? 0 : branch.getConditions().size();
            total += conditions;
            if (conditions > limits.getMaxConditionsPerBranch()) {
                violations.add("branch to '" + branch.getTarget() + "' on CHOICE node '" + node.getNodeId() + "' has "
                        + conditions + " conditions, exceeding max " + limits.getMaxConditionsPerBranch());
            }
        }
        return total;
    }

    private void validateNodeShape(final Map<String, GraphNodeData> byId, final List<String> violations) {
        for (GraphNodeData node : byId.values()) {
            if (GraphTopology.isPlugin(node)) {
                validatePluginNode(node, violations);
            } else if (GraphTopology.isChoice(node)) {
                validateChoiceNode(node, violations);
            } else if (GraphTopology.isEnd(node)) {
                validateEndNode(node, violations);
            }
        }
    }

    private void validatePluginNode(final GraphNodeData node, final List<String> violations) {
        if (StringUtils.isBlank(node.getPluginName())) {
            violations.add("PLUGIN node '" + node.getNodeId() + "' must bind a pluginName");
        } else if (!installedPlugins.contains(node.getPluginName())) {
            violations.add((node.isRequired() ? "required " : "") + "PLUGIN node '" + node.getNodeId()
                    + "' binds plugin '" + node.getPluginName() + "' which is not installed (fail closed)");
        }
        if (StringUtils.isBlank(node.getNext())) {
            violations.add("PLUGIN node '" + node.getNodeId() + "' must have exactly one successor 'next'");
        }
    }

    private void validateChoiceNode(final GraphNodeData node, final List<String> violations) {
        if (Objects.isNull(node.getConditions()) || node.getConditions().isEmpty()) {
            violations.add("CHOICE node '" + node.getNodeId() + "' must declare at least one branch");
        }
        if (StringUtils.isBlank(node.getDefaultTarget())) {
            violations.add("CHOICE node '" + node.getNodeId() + "' must declare a defaultTarget (selection must be total)");
        }
    }

    private void validateEndNode(final GraphNodeData node, final List<String> violations) {
        if (StringUtils.isNotBlank(node.getNext())) {
            violations.add("END node '" + node.getNodeId() + "' must not declare a successor 'next'");
        }
        if (Objects.nonNull(node.getConditions()) && !node.getConditions().isEmpty()) {
            violations.add("END node '" + node.getNodeId() + "' must not declare branches");
        }
    }

    private void validateChoiceBranches(final Map<String, GraphNodeData> byId, final List<String> violations) {
        for (GraphNodeData node : byId.values()) {
            if (!GraphTopology.isChoice(node) || Objects.isNull(node.getConditions())) {
                continue;
            }
            final Set<GraphBranchData> seen = new HashSet<>();
            for (GraphBranchData branch : node.getConditions()) {
                if (Objects.isNull(branch)) {
                    continue;
                }
                if (Objects.isNull(branch.getConditions()) || branch.getConditions().isEmpty()) {
                    violations.add("branch to '" + branch.getTarget() + "' on CHOICE node '" + node.getNodeId() + "' must declare at least one condition");
                }
                if (!seen.add(branch)) {
                    violations.add("CHOICE node '" + node.getNodeId() + "' declares a duplicate branch to '"
                            + branch.getTarget() + "' (ambiguous authoring)");
                }
            }
        }
    }

    private boolean validateReferences(final GraphData graph, final Map<String, GraphNodeData> byId, final List<String> violations) {
        final int initialViolations = violations.size();
        if (StringUtils.isNotBlank(graph.getEntryNodeId()) && !byId.containsKey(graph.getEntryNodeId())) {
            violations.add("entryNodeId '" + graph.getEntryNodeId() + "' does not reference a node");
        }
        for (GraphNodeData node : byId.values()) {
            if (GraphTopology.isPlugin(node) && StringUtils.isNotBlank(node.getNext()) && !byId.containsKey(node.getNext())) {
                violations.add("PLUGIN node '" + node.getNodeId() + "' successor 'next' -> unknown node '" + node.getNext() + "'");
            }
            if (GraphTopology.isChoice(node)) {
                validateChoiceReferences(node, byId, violations);
            }
        }
        return byId.containsKey(graph.getEntryNodeId()) && violations.size() == initialViolations;
    }

    private void validateChoiceReferences(final GraphNodeData node, final Map<String, GraphNodeData> byId, final List<String> violations) {
        if (Objects.nonNull(node.getConditions())) {
            for (GraphBranchData branch : node.getConditions()) {
                if (Objects.isNull(branch) || StringUtils.isBlank(branch.getTarget()) || !byId.containsKey(branch.getTarget())) {
                    final String target = Objects.isNull(branch) ? null : branch.getTarget();
                    violations.add("CHOICE node '" + node.getNodeId() + "' branch target '" + target + "' -> unknown node");
                }
            }
        }
        if (StringUtils.isNotBlank(node.getDefaultTarget()) && !byId.containsKey(node.getDefaultTarget())) {
            violations.add("CHOICE node '" + node.getNodeId() + "' defaultTarget '" + node.getDefaultTarget() + "' -> unknown node");
        }
    }

    private void validateTopology(final GraphData graph, final Map<String, GraphNodeData> byId, final List<String> violations) {
        final Map<String, List<String>> successors = new LinkedHashMap<>();
        byId.forEach((id, node) -> successors.put(id, GraphTopology.successorsOf(node)));
        validateReachability(graph.getEntryNodeId(), successors, violations);
        final List<String> order = topologicalOrder(successors);
        if (order.size() != byId.size()) {
            violations.add("graph '" + graph.getGraphId() + "' contains a cycle: " + describeCycle(successors, order));
            return;
        }
        validatePaths(graph, byId, successors, order, violations);
    }

    private List<String> topologicalOrder(final Map<String, List<String>> successors) {
        final Map<String, Integer> inDegree = new LinkedHashMap<>();
        successors.keySet().forEach(id -> inDegree.put(id, 0));
        successors.values().forEach(targets -> targets.forEach(target -> inDegree.merge(target, 1, Integer::sum)));
        final Deque<String> ready = new ArrayDeque<>();
        inDegree.forEach((id, count) -> {
            if (count == 0) {
                ready.add(id);
            }
        });
        final List<String> order = new ArrayList<>();
        while (!ready.isEmpty()) {
            final String id = ready.remove();
            order.add(id);
            for (String next : successors.get(id)) {
                if (inDegree.merge(next, -1, Integer::sum) == 0) {
                    ready.add(next);
                }
            }
        }
        return order;
    }

    private String describeCycle(final Map<String, List<String>> successors, final List<String> order) {
        final Set<String> remaining = new LinkedHashSet<>(successors.keySet());
        order.forEach(remaining::remove);
        // Every remaining node has a remaining predecessor, including nodes downstream of the cycle.
        final Map<String, String> predecessor = new HashMap<>();
        for (String id : remaining) {
            for (String next : successors.get(id)) {
                predecessor.putIfAbsent(next, id);
            }
        }
        String current = remaining.iterator().next();
        final Set<String> seen = new HashSet<>();
        while (seen.add(current)) {
            current = predecessor.get(current);
        }
        // The repeated node is on the cycle. Prepend each predecessor to report the edges in forward order.
        final String start = current;
        final Deque<String> cycle = new ArrayDeque<>();
        do {
            cycle.addFirst(current);
            current = predecessor.get(current);
        } while (!start.equals(current));
        cycle.addFirst(start);
        return String.join(" -> ", cycle);
    }

    private void validateReachability(final String entry, final Map<String, List<String>> successors, final List<String> violations) {
        final Set<String> reachable = new HashSet<>();
        final Deque<String> pending = new ArrayDeque<>();
        pending.add(entry);
        while (!pending.isEmpty()) {
            final String id = pending.remove();
            if (reachable.add(id)) {
                pending.addAll(successors.get(id));
            }
        }
        for (String id : successors.keySet()) {
            if (!reachable.contains(id)) {
                violations.add("node '" + id + "' is not reachable from entryNodeId '" + entry + "'");
            }
        }
    }

    private void validatePaths(final GraphData graph, final Map<String, GraphNodeData> byId, final Map<String, List<String>> successors,
                               final List<String> order, final List<String> violations) {
        final Map<String, PathState> paths = new HashMap<>();
        final Map<String, Integer> pluginIndices = new HashMap<>();
        paths.put(graph.getEntryNodeId(), new PathState());
        boolean reachedEnd = false;
        for (String id : order) {
            final PathState path = paths.get(id);
            if (Objects.isNull(path)) {
                continue;
            }
            final GraphNodeData node = byId.get(id);
            if (GraphTopology.isPlugin(node) && StringUtils.isNotBlank(node.getPluginName())) {
                final int index = pluginIndices.computeIfAbsent(node.getPluginName(), name -> pluginIndices.size());
                if (path.plugins.get(index)) {
                    violations.add("path to node '" + id + "' executes plugin '" + node.getPluginName() + "' more than once");
                }
                path.plugins.set(index);
            }
            if (GraphTopology.isEnd(node)) {
                reachedEnd = true;
                if (path.length > limits.getMaxPathLength()) {
                    violations.add("graph '" + graph.getGraphId() + "' has a path of length " + path.length
                            + " exceeding max " + limits.getMaxPathLength() + " at END node '" + id + "'");
                }
            }
            for (String next : successors.get(id)) {
                paths.computeIfAbsent(next, key -> new PathState()).includePredecessor(path);
            }
        }
        if (!reachedEnd) {
            violations.add("graph '" + graph.getGraphId() + "' has no path terminating at an END node");
        }
    }

    private static final class PathState {

        private int length = 1;

        private final BitSet plugins = new BitSet();

        private void includePredecessor(final PathState predecessor) {
            length = Math.max(length, predecessor.length + 1);
            plugins.or(predecessor.plugins);
        }
    }
}

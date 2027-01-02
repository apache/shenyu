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

package org.apache.shenyu.common.utils;

import org.apache.commons.lang3.StringUtils;

import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.Comparator;
import java.util.Deque;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.PriorityQueue;
import java.util.Set;
import java.util.TreeMap;

/**
 * Resolves plugin execution order from sortAfter and sortBefore constraints.
 *
 * <p>Shared by admin (gatekeeping and pre-computation) and gateway (resolving deferred
 * plugins against its complete enabled plugin chain).</p>
 */
public final class PluginOrderResolver {

    /**
     * Marker for a plugin whose order is driven by anchors and cannot be resolved by admin.
     */
    public static final int DEFERRED_ORDER = 0;

    private PluginOrderResolver() {
    }

    /**
     * Create a resolver node.
     *
     * @param name             plugin name
     * @param fixedOrder       authoritative order, or null when the order must be computed
     * @param tieBreakOrder    order used as tie breaker when effective orders are equal
     * @param sortAfter        names this plugin should run after
     * @param sortBefore       names this plugin should run before
     * @return resolver node
     */
    public static Node node(final String name, final Integer fixedOrder, final int tieBreakOrder,
                            final Collection<String> sortAfter, final Collection<String> sortBefore) {
        return new Node(name, fixedOrder, tieBreakOrder, sortAfter, sortBefore);
    }

    /**
     * Resolve effective orders for the given plugin nodes.
     *
     * @param nodes                 plugin nodes
     * @param deferOnUnknownTarget  whether an anchor target outside the node set defers the dependent plugin
     * @return resolution result
     */
    public static Result resolve(final Collection<Node> nodes, final boolean deferOnUnknownTarget) {
        Map<String, Node> byName = new LinkedHashMap<>();
        for (Node node : nodes) {
            if (Objects.nonNull(node) && StringUtils.isNotBlank(node.getName())) {
                byName.put(node.getName(), node);
            }
        }
        Map<String, Set<String>> after = new HashMap<>();
        Map<String, Set<String>> before = new HashMap<>();
        Set<String> unknownTargets = new HashSet<>();
        for (Node node : byName.values()) {
            after.put(node.getName(), normalize(node.getSortAfter(), byName.keySet()));
            before.put(node.getName(), normalize(node.getSortBefore(), byName.keySet()));
            if (deferOnUnknownTarget && hasUnknownTarget(node, byName.keySet())) {
                unknownTargets.add(node.getName());
            }
        }
        Map<String, Set<String>> successors = successorGraph(byName.keySet(), after, before);
        Map<String, Set<String>> predecessors = predecessorGraph(byName.keySet(), successors);
        Map<String, Integer> indices = new HashMap<>();
        int index = 0;
        for (String name : byName.keySet()) {
            indices.put(name, index++);
        }
        ConstraintGraph graph = new ConstraintGraph(byName, successors, predecessors, indices);
        List<String> topological = topologicalOrder(byName.keySet(), successors);
        if (topological.size() != byName.size()) {
            Set<String> remaining = new LinkedHashSet<>(byName.keySet());
            remaining.removeAll(topological);
            return Result.failed(remaining, Collections.emptySet());
        }
        return assignOrders(graph, unknownTargets, topological, deferOnUnknownTarget);
    }

    private static Set<String> normalize(final Collection<String> targets, final Set<String> present) {
        Set<String> result = new LinkedHashSet<>();
        if (Objects.isNull(targets)) {
            return result;
        }
        for (String target : targets) {
            if (StringUtils.isNotBlank(target) && present.contains(target)) {
                result.add(target);
            }
        }
        return result;
    }

    private static boolean hasUnknownTarget(final Node node, final Set<String> present) {
        return containsUnknown(node.getSortAfter(), present) || containsUnknown(node.getSortBefore(), present);
    }

    private static boolean containsUnknown(final Collection<String> targets, final Set<String> present) {
        if (Objects.isNull(targets)) {
            return false;
        }
        for (String target : targets) {
            if (StringUtils.isNotBlank(target) && !present.contains(target)) {
                return true;
            }
        }
        return false;
    }

    private static Map<String, Set<String>> successorGraph(final Set<String> names,
                                                           final Map<String, Set<String>> after,
                                                           final Map<String, Set<String>> before) {
        Map<String, Set<String>> successors = new LinkedHashMap<>();
        for (String name : names) {
            successors.put(name, new LinkedHashSet<>());
        }
        for (String name : names) {
            for (String target : after.get(name)) {
                successors.get(target).add(name);
            }
            for (String target : before.get(name)) {
                successors.get(name).add(target);
            }
        }
        return successors;
    }

    private static Map<String, Set<String>> predecessorGraph(final Set<String> names,
                                                             final Map<String, Set<String>> successors) {
        Map<String, Set<String>> predecessors = new LinkedHashMap<>();
        for (String name : names) {
            predecessors.put(name, new LinkedHashSet<>());
        }
        for (String source : names) {
            for (String target : successors.get(source)) {
                predecessors.get(target).add(source);
            }
        }
        return predecessors;
    }

    private static List<String> topologicalOrder(final Set<String> names,
                                                 final Map<String, Set<String>> successors) {
        Map<String, Integer> indegree = new HashMap<>();
        for (String name : names) {
            indegree.put(name, 0);
        }
        for (String source : names) {
            for (String target : successors.get(source)) {
                indegree.compute(target, (key, value) -> value + 1);
            }
        }
        Deque<String> queue = new ArrayDeque<>();
        for (String name : names) {
            if (indegree.get(name) == 0) {
                queue.addLast(name);
            }
        }
        List<String> result = new ArrayList<>(names.size());
        while (!queue.isEmpty()) {
            String current = queue.removeFirst();
            result.add(current);
            for (String dependent : successors.get(current)) {
                int remaining = indegree.get(dependent) - 1;
                indegree.put(dependent, remaining);
                if (remaining == 0) {
                    queue.addLast(dependent);
                }
            }
        }
        return result;
    }

    private static Result assignOrders(final ConstraintGraph graph,
                                       final Set<String> unknownTargets,
                                       final List<String> topological,
                                       final boolean deferOnUnknownTarget) {
        Map<String, Integer> effective = new LinkedHashMap<>();
        Set<String> deferred = new LinkedHashSet<>(unknownTargets);
        assignFixedOrders(graph.byName(), topological, effective);
        Set<String> failed = assignDeferredOrders(graph, topological, effective, deferred);
        for (String name : topological) {
            if (!effective.containsKey(name)) {
                if (deferOnUnknownTarget) {
                    deferred.add(name);
                } else {
                    failed.add(name);
                }
            }
        }
        if (!failed.isEmpty()) {
            return Result.failed(failed, Collections.emptySet());
        }
        Set<String> violated = violatedOrders(graph, effective);
        if (!violated.isEmpty()) {
            return Result.failed(violated, Collections.emptySet());
        }
        List<String> ordered = orderedPlugins(graph, effective);
        Set<String> sequenceViolated = violatedSequence(graph, effective, ordered);
        if (!sequenceViolated.isEmpty()) {
            return Result.failed(sequenceViolated, Collections.emptySet());
        }
        return Result.solved(effective, deferred, ordered);
    }

    private static void assignFixedOrders(final Map<String, Node> byName,
                                          final List<String> topological,
                                          final Map<String, Integer> effective) {
        for (String name : topological) {
            Node node = byName.get(name);
            if (Objects.nonNull(node.getFixedOrder()) && node.getFixedOrder() != DEFERRED_ORDER) {
                effective.put(name, node.getFixedOrder());
            }
        }
    }

    private static Set<String> assignDeferredOrders(final ConstraintGraph graph,
                                                     final List<String> topological,
                                                     final Map<String, Integer> effective,
                                                     final Set<String> deferred) {
        Set<String> failed = new LinkedHashSet<>();
        for (String name : topological) {
            if (effective.containsKey(name) || deferred.contains(name)) {
                continue;
            }
            if (hasUnassignedPredecessor(graph.predecessors().get(name), effective)) {
                continue;
            }
            Integer minAfter = maxAssignedOrder(graph.predecessors().get(name), effective);
            Integer maxBefore = minAssignedOrder(graph.successors().get(name), effective);
            if (Objects.nonNull(minAfter) && Objects.nonNull(maxBefore) && minAfter > maxBefore) {
                failed.add(name);
                continue;
            }
            int chosen = Objects.nonNull(minAfter) ? minAfter
                    : Objects.nonNull(maxBefore) ? maxBefore : DEFERRED_ORDER;
            effective.put(name, chosen);
        }
        return failed;
    }

    private static boolean hasUnassignedPredecessor(final Set<String> predecessors,
                                                    final Map<String, Integer> effective) {
        for (String predecessor : predecessors) {
            if (!effective.containsKey(predecessor)) {
                return true;
            }
        }
        return false;
    }

    private static Integer maxAssignedOrder(final Set<String> names,
                                            final Map<String, Integer> effective) {
        Integer max = null;
        for (String name : names) {
            Integer order = effective.get(name);
            if (Objects.nonNull(order)) {
                max = Objects.isNull(max) ? order : Math.max(max, order);
            }
        }
        return max;
    }

    private static Integer minAssignedOrder(final Set<String> names,
                                            final Map<String, Integer> effective) {
        Integer min = null;
        for (String name : names) {
            Integer order = effective.get(name);
            if (Objects.nonNull(order)) {
                min = Objects.isNull(min) ? order : Math.min(min, order);
            }
        }
        return min;
    }

    private static Set<String> violatedOrders(final ConstraintGraph graph,
                                              final Map<String, Integer> effective) {
        Set<String> violated = new LinkedHashSet<>();
        for (Map.Entry<String, Integer> entry : effective.entrySet()) {
            for (String target : graph.successors().get(entry.getKey())) {
                Integer targetOrder = effective.get(target);
                if (Objects.nonNull(targetOrder) && entry.getValue() > targetOrder) {
                    violated.add(entry.getKey());
                }
            }
        }
        return violated;
    }

    private static List<String> orderedPlugins(final ConstraintGraph graph,
                                               final Map<String, Integer> effective) {
        Map<Integer, List<String>> groups = new TreeMap<>();
        for (String name : effective.keySet()) {
            groups.computeIfAbsent(effective.get(name), key -> new ArrayList<>()).add(name);
        }
        List<String> ordered = new ArrayList<>(effective.size());
        for (List<String> group : groups.values()) {
            ordered.addAll(orderEqualGroup(graph, group));
        }
        return ordered;
    }

    private static List<String> orderEqualGroup(final ConstraintGraph graph, final List<String> group) {
        if (group.size() == 1) {
            return new ArrayList<>(group);
        }
        Set<String> members = new LinkedHashSet<>(group);
        Map<String, Integer> indegree = new HashMap<>();
        for (String name : group) {
            int count = 0;
            for (String predecessor : graph.predecessors().get(name)) {
                if (members.contains(predecessor)) {
                    count++;
                }
            }
            indegree.put(name, count);
        }
        PriorityQueue<String> ready = new PriorityQueue<>(Comparator
                .comparingInt((String name) -> graph.byName().get(name).getTieBreakOrder())
                .thenComparingInt(name -> graph.nodeIndices().get(name)));
        for (String name : group) {
            if (indegree.get(name) == 0) {
                ready.add(name);
            }
        }
        List<String> ordered = new ArrayList<>(group.size());
        while (!ready.isEmpty()) {
            String current = ready.poll();
            ordered.add(current);
            for (String successor : graph.successors().get(current)) {
                if (!members.contains(successor)) {
                    continue;
                }
                int remaining = indegree.get(successor) - 1;
                indegree.put(successor, remaining);
                if (remaining == 0) {
                    ready.add(successor);
                }
            }
        }
        return ordered;
    }

    private static Set<String> violatedSequence(final ConstraintGraph graph,
                                                final Map<String, Integer> effective,
                                                final List<String> ordered) {
        Map<String, Integer> positions = new HashMap<>();
        for (int i = 0; i < ordered.size(); i++) {
            positions.put(ordered.get(i), i);
        }
        Set<String> violated = new LinkedHashSet<>();
        for (String source : effective.keySet()) {
            Integer position = positions.get(source);
            if (Objects.isNull(position)) {
                violated.add(source);
                continue;
            }
            for (String target : graph.successors().get(source)) {
                if (Objects.isNull(effective.get(target))) {
                    continue;
                }
                Integer targetPosition = positions.get(target);
                if (Objects.isNull(targetPosition) || position >= targetPosition) {
                    violated.add(source);
                }
            }
        }
        return violated;
    }

    private record ConstraintGraph(Map<String, Node> byName,
                                   Map<String, Set<String>> successors,
                                   Map<String, Set<String>> predecessors,
                                   Map<String, Integer> nodeIndices) {
    }

    /**
     * Immutable input node describing one plugin's fixed order and anchor constraints.
     */
    public static final class Node {

        private final String name;

        private final Integer fixedOrder;

        private final int tieBreakOrder;

        private final Set<String> sortAfter;

        private final Set<String> sortBefore;

        private Node(final String name, final Integer fixedOrder, final int tieBreakOrder,
                     final Collection<String> sortAfter, final Collection<String> sortBefore) {
            this.name = name;
            this.fixedOrder = fixedOrder;
            this.tieBreakOrder = tieBreakOrder;
            this.sortAfter = Objects.isNull(sortAfter) ? Collections.emptySet() : new LinkedHashSet<>(sortAfter);
            this.sortBefore = Objects.isNull(sortBefore) ? Collections.emptySet() : new LinkedHashSet<>(sortBefore);
        }

        /**
         * Gets plugin name.
         *
         * @return plugin name
         */
        public String getName() {
            return name;
        }

        /**
         * Gets fixed order.
         *
         * @return fixed order, or null when it must be computed
         */
        public Integer getFixedOrder() {
            return fixedOrder;
        }

        /**
         * Gets tie break order.
         *
         * @return tie break order
         */
        public int getTieBreakOrder() {
            return tieBreakOrder;
        }

        /**
         * Gets sortAfter targets.
         *
         * @return sortAfter targets
         */
        public Set<String> getSortAfter() {
            return sortAfter;
        }

        /**
         * Gets sortBefore targets.
         *
         * @return sortBefore targets
         */
        public Set<String> getSortBefore() {
            return sortBefore;
        }
    }

    /**
     * Immutable resolution result.
     */
    public static final class Result {

        private final Map<String, Integer> effectiveOrders;

        private final Set<String> deferredPlugins;

        private final Set<String> cyclePlugins;

        private final List<String> orderedPlugins;

        private Result(final Map<String, Integer> effectiveOrders, final Set<String> deferredPlugins,
                       final Set<String> cyclePlugins, final List<String> orderedPlugins) {
            this.effectiveOrders = Collections.unmodifiableMap(new LinkedHashMap<>(effectiveOrders));
            this.deferredPlugins = Collections.unmodifiableSet(new LinkedHashSet<>(deferredPlugins));
            this.cyclePlugins = Collections.unmodifiableSet(new LinkedHashSet<>(cyclePlugins));
            this.orderedPlugins = Collections.unmodifiableList(new ArrayList<>(orderedPlugins));
        }

        private static Result solved(final Map<String, Integer> effectiveOrders, final Set<String> deferredPlugins,
                                     final List<String> orderedPlugins) {
            return new Result(effectiveOrders, deferredPlugins, Collections.emptySet(), orderedPlugins);
        }

        private static Result failed(final Set<String> cyclePlugins, final Set<String> deferredPlugins) {
            return new Result(Collections.emptyMap(), deferredPlugins, cyclePlugins, Collections.emptyList());
        }

        /**
         * Whether the constraint graph is acyclic and all assigned constraints hold.
         *
         * @return true when solved
         */
        public boolean isSolved() {
            return cyclePlugins.isEmpty();
        }

        /**
         * Gets effective orders for resolved plugins.
         *
         * @return effective orders keyed by plugin name
         */
        public Map<String, Integer> getEffectiveOrders() {
            return effectiveOrders;
        }

        /**
         * Gets resolver plugins in deterministic execution order.
         *
         * @return ordered plugin names
         */
        public List<String> getOrderedPlugins() {
            return orderedPlugins;
        }

        /**
         * Gets plugin names whose order must be resolved by the gateway.
         *
         * @return deferred plugin names
         */
        public Set<String> getDeferredPlugins() {
            return deferredPlugins;
        }

        /**
         * Gets plugin names involved in a cycle or unsatisfied constraints.
         *
         * @return failing plugin names
         */
        public Set<String> getCyclePlugins() {
            return cyclePlugins;
        }
    }
}

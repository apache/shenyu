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
import java.util.Set;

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
        ConstraintGraph graph = new ConstraintGraph(byName, after, before);
        List<String> topological = topologicalOrder(byName.keySet(), after, before);
        if (topological.size() != byName.size()) {
            Set<String> remaining = new LinkedHashSet<>(byName.keySet());
            remaining.removeAll(topological);
            return Result.failed(remaining, Collections.emptySet());
        }
        return assignOrders(graph, unknownTargets, topological);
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

    private static List<String> topologicalOrder(final Set<String> names,
                                                 final Map<String, Set<String>> after,
                                                 final Map<String, Set<String>> before) {
        Map<String, Integer> indegree = new HashMap<>();
        Map<String, Set<String>> outgoing = new HashMap<>();
        for (String name : names) {
            indegree.put(name, 0);
            outgoing.put(name, new LinkedHashSet<>());
        }
        addAnchorEdges(names, after, before, outgoing, indegree);
        return drainReadyNodes(names, outgoing, indegree);
    }

    private static void addAnchorEdges(final Set<String> names,
                                       final Map<String, Set<String>> after,
                                       final Map<String, Set<String>> before,
                                       final Map<String, Set<String>> outgoing,
                                       final Map<String, Integer> indegree) {
        for (String name : names) {
            for (String target : after.get(name)) {
                addEdge(target, name, outgoing, indegree);
            }
            for (String target : before.get(name)) {
                addEdge(name, target, outgoing, indegree);
            }
        }
    }

    private static void addEdge(final String source, final String target,
                                final Map<String, Set<String>> outgoing,
                                final Map<String, Integer> indegree) {
        if (outgoing.get(source).add(target)) {
            indegree.compute(target, (key, value) -> value + 1);
        }
    }

    private static List<String> drainReadyNodes(final Set<String> names,
                                                final Map<String, Set<String>> outgoing,
                                                final Map<String, Integer> indegree) {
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
            enqueueNewlyReady(current, outgoing, indegree, queue);
        }
        return result;
    }

    private static void enqueueNewlyReady(final String current,
                                          final Map<String, Set<String>> outgoing,
                                          final Map<String, Integer> indegree,
                                          final Deque<String> queue) {
        for (String dependent : outgoing.get(current)) {
            int remaining = indegree.get(dependent) - 1;
            indegree.put(dependent, remaining);
            if (remaining == 0) {
                queue.addLast(dependent);
            }
        }
    }

    private static Result assignOrders(final ConstraintGraph graph,
                                       final Set<String> unknownTargets,
                                       final List<String> topological) {
        Map<String, Integer> effective = new LinkedHashMap<>();
        Set<String> deferred = new LinkedHashSet<>(unknownTargets);
        assignFixedOrders(graph.byName(), topological, effective);
        relaxUnassignedOrders(graph, topological, effective, deferred);
        for (String name : topological) {
            if (!effective.containsKey(name)) {
                deferred.add(name);
            }
        }
        Set<String> violated = violatedConstraints(graph, effective);
        if (!violated.isEmpty()) {
            return Result.failed(violated, Collections.emptySet());
        }
        return Result.solved(effective, deferred);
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

    private static void relaxUnassignedOrders(final ConstraintGraph graph,
                                              final List<String> topological,
                                              final Map<String, Integer> effective,
                                              final Set<String> deferred) {
        List<String> passes = new ArrayList<>(topological);
        List<String> reverse = new ArrayList<>(topological);
        Collections.reverse(reverse);
        passes.addAll(reverse);
        for (int pass = 0; pass < topological.size(); pass++) {
            boolean changed = propagateOrders(passes, graph, effective, deferred);
            if (!changed && !seedUnassigned(topological, graph, effective, deferred)) {
                break;
            }
        }
    }

    private static boolean propagateOrders(final List<String> passes,
                                           final ConstraintGraph graph,
                                           final Map<String, Integer> effective,
                                           final Set<String> deferred) {
        boolean changed = false;
        for (String name : passes) {
            if (effective.containsKey(name) || deferred.contains(name)) {
                continue;
            }
            Integer computed = computeOrder(name, graph.after().get(name), graph.before().get(name), graph, effective);
            if (Objects.nonNull(computed)) {
                effective.put(name, computed);
                changed = true;
            }
        }
        return changed;
    }

    private static boolean seedUnassigned(final List<String> topological,
                                          final ConstraintGraph graph,
                                          final Map<String, Integer> effective,
                                          final Set<String> deferred) {
        for (String name : topological) {
            if (effective.containsKey(name) || deferred.contains(name)) {
                continue;
            }
            if (graph.after().get(name).stream().allMatch(effective::containsKey)) {
                Integer maxAfter = maxTarget(graph.after().get(name), effective);
                Integer minBefore = minTarget(graph.before().get(name), effective);
                effective.put(name, candidates(maxAfter, minBefore)[0]);
                return true;
            }
        }
        return false;
    }

    private static Integer computeOrder(final String name,
                                        final Set<String> afterTargets,
                                        final Set<String> beforeTargets,
                                        final ConstraintGraph graph,
                                        final Map<String, Integer> effective) {
        Integer maxAfter = maxTarget(afterTargets, effective);
        Integer minBefore = minTarget(beforeTargets, effective);
        if (Objects.equals(maxAfter, Integer.MIN_VALUE) || Objects.equals(minBefore, Integer.MAX_VALUE)) {
            return null;
        }
        for (int candidate : candidates(maxAfter, minBefore)) {
            effective.put(name, candidate);
            if (violatedConstraints(graph, effective).isEmpty()) {
                return candidate;
            }
        }
        effective.remove(name);
        return null;
    }

    private static int[] candidates(final Integer maxAfter, final Integer minBefore) {
        if (Objects.isNull(maxAfter) && Objects.isNull(minBefore)) {
            return new int[]{DEFERRED_ORDER};
        }
        if (Objects.isNull(minBefore)) {
            return maxAfter == Integer.MAX_VALUE ? new int[]{maxAfter} : new int[]{maxAfter + 1, maxAfter};
        }
        if (Objects.isNull(maxAfter)) {
            return minBefore == Integer.MIN_VALUE ? new int[]{minBefore} : new int[]{minBefore - 1, minBefore};
        }
        Set<Integer> values = new LinkedHashSet<>();
        if (maxAfter < Integer.MAX_VALUE) {
            values.add(maxAfter + 1);
        }
        values.add(maxAfter + (minBefore - maxAfter) / 2);
        if (minBefore > Integer.MIN_VALUE) {
            values.add(minBefore - 1);
        }
        values.add(maxAfter);
        values.add(minBefore);
        return values.stream().mapToInt(Integer::intValue).toArray();
    }

    private static Integer maxTarget(final Set<String> targets, final Map<String, Integer> effective) {
        if (targets.isEmpty()) {
            return null;
        }
        Integer max = null;
        for (String target : targets) {
            Integer order = effective.get(target);
            if (Objects.isNull(order)) {
                return Integer.MIN_VALUE;
            }
            max = Objects.isNull(max) ? order : Math.max(max, order);
        }
        return max;
    }

    private static Integer minTarget(final Set<String> targets, final Map<String, Integer> effective) {
        if (targets.isEmpty()) {
            return null;
        }
        Integer min = null;
        for (String target : targets) {
            Integer order = effective.get(target);
            if (Objects.isNull(order)) {
                return Integer.MAX_VALUE;
            }
            min = Objects.isNull(min) ? order : Math.min(min, order);
        }
        return min;
    }

    private static Set<String> violatedConstraints(final ConstraintGraph graph,
                                                   final Map<String, Integer> effective) {
        List<String> sorted = new ArrayList<>(effective.keySet());
        sorted.sort(Comparator.<String>comparingInt(effective::get)
                .thenComparingInt(name -> graph.byName().get(name).getTieBreakOrder()));
        Map<String, Integer> positions = new HashMap<>();
        for (int i = 0; i < sorted.size(); i++) {
            positions.put(sorted.get(i), i);
        }
        Set<String> violated = new LinkedHashSet<>();
        for (String name : effective.keySet()) {
            int position = positions.get(name);
            for (String target : graph.after().get(name)) {
                if (effective.containsKey(target) && positions.get(target) >= position) {
                    violated.add(name);
                }
            }
            for (String target : graph.before().get(name)) {
                if (effective.containsKey(target) && position >= positions.get(target)) {
                    violated.add(name);
                }
            }
        }
        return violated;
    }

    private record ConstraintGraph(Map<String, Node> byName,
                                   Map<String, Set<String>> after,
                                   Map<String, Set<String>> before) {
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

        private Result(final Map<String, Integer> effectiveOrders, final Set<String> deferredPlugins, final Set<String> cyclePlugins) {
            this.effectiveOrders = Collections.unmodifiableMap(new LinkedHashMap<>(effectiveOrders));
            this.deferredPlugins = Collections.unmodifiableSet(new LinkedHashSet<>(deferredPlugins));
            this.cyclePlugins = Collections.unmodifiableSet(new LinkedHashSet<>(cyclePlugins));
        }

        private static Result solved(final Map<String, Integer> effectiveOrders, final Set<String> deferredPlugins) {
            return new Result(effectiveOrders, deferredPlugins, Collections.emptySet());
        }

        private static Result failed(final Set<String> cyclePlugins, final Set<String> deferredPlugins) {
            return new Result(Collections.emptyMap(), deferredPlugins, cyclePlugins);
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

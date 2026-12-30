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

import org.apache.shenyu.common.dto.PluginData;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test Cases for PluginOrderResolver.
 */
public final class PluginOrderResolverTest {

    @Test
    public void testMultiPresentAndMultiAbsentTargets() {
        List<PluginOrderResolver.Node> nodes = List.of(
                fixed("a", 10), fixed("b", 20), fixed("c", 30),
                anchored("x", Set.of("a", "b", "d", "f"), Set.of()));
        PluginOrderResolver.Result result = PluginOrderResolver.resolve(nodes, false);
        assertTrue(result.isSolved());
        assertEquals(21, result.getEffectiveOrders().get("x"));
        assertEquals(List.of("a", "b", "x", "c"), orderedNames(result.getEffectiveOrders(), nodes));
    }

    @Test
    public void testBeforeTargetsAndDuplicateOrders() {
        List<PluginOrderResolver.Node> nodes = List.of(
                fixed("a", 10), fixed("b", 20), fixed("c", 30),
                anchored("x", Set.of("a"), Set.of("b", "d")),
                anchored("y", Set.of("a"), Set.of("b", "f")));
        PluginOrderResolver.Result result = PluginOrderResolver.resolve(nodes, false);
        assertTrue(result.isSolved());
        assertEquals(result.getEffectiveOrders().get("x"), result.getEffectiveOrders().get("y"));
        assertEquals(List.of("a", "x", "y", "b", "c"), orderedNames(result.getEffectiveOrders(), nodes));
    }

    @Test
    public void testChainedAnchorDependencies() {
        List<PluginOrderResolver.Node> nodes = List.of(
                fixed("a", 10), anchored("b", Set.of("a"), Set.of()),
                anchored("c", Set.of("b"), Set.of()), anchored("d", Set.of(), Set.of("c")));
        PluginOrderResolver.Result result = PluginOrderResolver.resolve(nodes, false);
        assertTrue(result.isSolved());
        assertEquals(List.of("a", "b", "d", "c"), orderedNames(result.getEffectiveOrders(), nodes));
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("cycleCases")
    public void testCyclesAreRejected(final String name, final List<PluginOrderResolver.Node> nodes,
                                      final Set<String> expectedCycleMembers) {
        PluginOrderResolver.Result result = PluginOrderResolver.resolve(nodes, false);
        assertFalse(result.isSolved(), name);
        assertTrue(result.getEffectiveOrders().isEmpty(), name);
        assertTrue(result.getCyclePlugins().containsAll(expectedCycleMembers),
                name + " reported " + result.getCyclePlugins());
    }

    private static Stream<Arguments> cycleCases() {
        return Stream.of(
                Arguments.of("after-3-cycle", List.of(
                        anchored("a", Set.of("b"), Set.of()),
                        anchored("b", Set.of("c"), Set.of()),
                        anchored("c", Set.of("a"), Set.of())), Set.of("a", "b", "c")),
                Arguments.of("after-2-cycle", List.of(
                        anchored("a", Set.of("b"), Set.of()),
                        anchored("b", Set.of("a"), Set.of())), Set.of("a", "b")),
                Arguments.of("after-self-loop", List.of(
                        anchored("a", Set.of("a"), Set.of())), Set.of("a")),
                Arguments.of("after-cycle-with-fixed-node", List.of(
                        fixed("f", 10), anchored("a", Set.of("b"), Set.of()),
                        anchored("b", Set.of("c"), Set.of()), anchored("c", Set.of("a"), Set.of())),
                        Set.of("a", "b", "c")),
                Arguments.of("after-cycle-with-dependent", List.of(
                        anchored("a", Set.of("b"), Set.of()),
                        anchored("b", Set.of("a"), Set.of()),
                        anchored("c", Set.of("a"), Set.of())), Set.of("a", "b")),
                Arguments.of("before-2-cycle", List.of(
                        anchored("a", Set.of(), Set.of("b")),
                        anchored("b", Set.of(), Set.of("a"))), Set.of("a", "b")),
                Arguments.of("before-3-cycle", List.of(
                        anchored("a", Set.of(), Set.of("b")),
                        anchored("b", Set.of(), Set.of("c")),
                        anchored("c", Set.of(), Set.of("a"))), Set.of("a", "b", "c")),
                Arguments.of("before-self-loop", List.of(
                        anchored("a", Set.of(), Set.of("a"))), Set.of("a")),
                Arguments.of("before-cycle-with-fixed-node", List.of(
                        fixed("f", 10), anchored("a", Set.of(), Set.of("b")),
                        anchored("b", Set.of(), Set.of("a"))), Set.of("a", "b")),
                Arguments.of("mixed-opposing-2-cycle", List.of(
                        anchored("a", Set.of("b"), Set.of("b")),
                        anchored("b", Set.of(), Set.of())), Set.of("a", "b")),
                Arguments.of("mixed-self-loop", List.of(
                        anchored("a", Set.of("a"), Set.of("a"))), Set.of("a")),
                Arguments.of("mixed-cycle-with-fixed-node", List.of(
                        fixed("f", 10),
                        anchored("a", Set.of("c"), Set.of("b")),
                        anchored("b", Set.of(), Set.of("c")),
                        anchored("c", Set.of("b"), Set.of())), Set.of("a", "b", "c")),
                Arguments.of("multiple-independent-cycles", List.of(
                        anchored("a", Set.of("b"), Set.of()),
                        anchored("b", Set.of("a"), Set.of()),
                        anchored("c", Set.of(), Set.of("d")),
                        anchored("d", Set.of(), Set.of("c"))), Set.of("a", "b", "c", "d")));
    }

    @Test
    public void testBeforeAfterCompatibleEdgeIsNotACycle() {
        List<PluginOrderResolver.Node> nodes = List.of(
                PluginOrderResolver.node("a", null, 20, Set.of(), Set.of("b")),
                PluginOrderResolver.node("b", null, 10, Set.of("a"), Set.of()));
        PluginOrderResolver.Result result = PluginOrderResolver.resolve(nodes, false);
        assertTrue(result.isSolved());
        assertEquals(List.of("a", "b"), orderedNames(result.getEffectiveOrders(), nodes));
    }

    @Test
    public void testAfterBeforeCompatibleEdgeIsNotACycle() {
        List<PluginOrderResolver.Node> nodes = List.of(
                PluginOrderResolver.node("a", null, 10, Set.of("b"), Set.of()),
                PluginOrderResolver.node("b", null, 20, Set.of(), Set.of("a")));
        PluginOrderResolver.Result result = PluginOrderResolver.resolve(nodes, false);
        assertTrue(result.isSolved());
        assertEquals(List.of("b", "a"), orderedNames(result.getEffectiveOrders(), nodes));
    }

    @Test
    public void testDuplicateEdgeAcrossAfterAndBeforeIsSolved() {
        List<PluginOrderResolver.Node> nodes = List.of(
                fixed("a", 10), anchored("b", Set.of("a"), Set.of("c")),
                anchored("c", Set.of("b"), Set.of()));
        PluginOrderResolver.Result result = PluginOrderResolver.resolve(nodes, false);
        assertTrue(result.isSolved());
        assertEquals(List.of("a", "b", "c"), orderedNames(result.getEffectiveOrders(), nodes));
    }

    @Test
    public void testEmptySingleAndAllFixedNodes() {
        assertTrue(PluginOrderResolver.resolve(Collections.emptyList(), false).isSolved());
        assertTrue(PluginOrderResolver.resolve(Collections.emptyList(), false).getEffectiveOrders().isEmpty());
        List<PluginOrderResolver.Node> single = List.of(anchored("a", Set.of(), Set.of()));
        PluginOrderResolver.Result singleResult = PluginOrderResolver.resolve(single, false);
        assertTrue(singleResult.isSolved());
        assertEquals(0, singleResult.getEffectiveOrders().get("a"));
        List<PluginOrderResolver.Node> allFixed = List.of(fixed("a", 10), fixed("b", 20));
        PluginOrderResolver.Result fixedResult = PluginOrderResolver.resolve(allFixed, false);
        assertTrue(fixedResult.isSolved());
        assertEquals(Map.of("a", 10, "b", 20), fixedResult.getEffectiveOrders());
    }

    @Test
    public void testBlankAndNullTargetsAreIgnored() {
        List<PluginOrderResolver.Node> nodes = List.of(
                PluginOrderResolver.node("a", null, 0, null, Set.of(" ", "")),
                anchored("b", Set.of("a", " "), null));
        PluginOrderResolver.Result result = PluginOrderResolver.resolve(nodes, false);
        assertTrue(result.isSolved());
        assertEquals(List.of("a", "b"), orderedNames(result.getEffectiveOrders(), nodes));
    }

    @Test
    public void testIntegerBoundariesDoNotOverflow() {
        List<PluginOrderResolver.Node> maxNodes = List.of(
                fixed("a", Integer.MAX_VALUE), anchored("x", Set.of("a"), Set.of()));
        assertFalse(PluginOrderResolver.resolve(maxNodes, false).isSolved());
        List<PluginOrderResolver.Node> minNodes = List.of(
                fixed("b", Integer.MIN_VALUE), anchored("y", Set.of(), Set.of("b")));
        assertFalse(PluginOrderResolver.resolve(minNodes, false).isSolved());
    }

    @Test
    public void testIntervalSolvedByDuplicateOrderAndTieBreak() {
        List<PluginOrderResolver.Node> nodes = List.of(
                fixed("a", 10), fixed("b", 11), anchored("x", Set.of("a"), Set.of("b")));
        PluginOrderResolver.Result result = PluginOrderResolver.resolve(nodes, false);
        assertTrue(result.isSolved());
        assertEquals(11, result.getEffectiveOrders().get("x"));
        assertEquals(List.of("a", "x", "b"), orderedNames(result.getEffectiveOrders(), nodes));
    }

    @Test
    public void testUnsatisfiableIntervalFails() {
        List<PluginOrderResolver.Node> nodes = List.of(
                fixed("a", 10),
                PluginOrderResolver.node("b", 11, -1, Set.of(), Set.of()),
                anchored("x", Set.of("a"), Set.of("b")));
        assertFalse(PluginOrderResolver.resolve(nodes, false).isSolved());
    }

    @Test
    public void testUnknownTargetDefersTransitivelyInAdminMode() {
        List<PluginOrderResolver.Node> nodes = List.of(
                fixed("a", 10),
                anchored("y", Set.of("a", "global"), Set.of()),
                anchored("x", Set.of("y"), Set.of()));
        PluginOrderResolver.Result admin = PluginOrderResolver.resolve(nodes, true);
        assertTrue(admin.isSolved());
        assertEquals(Set.of("x", "y"), admin.getDeferredPlugins());
        assertTrue(admin.getEffectiveOrders().containsKey("a"));
        PluginOrderResolver.Result gateway = PluginOrderResolver.resolve(List.of(
                fixed("a", 10), fixed("global", -1),
                anchored("y", Set.of("a", "global"), Set.of()),
                anchored("x", Set.of("y"), Set.of())), false);
        assertTrue(gateway.isSolved());
        assertTrue(gateway.getEffectiveOrders().get("y") > 10);
        assertTrue(gateway.getEffectiveOrders().get("x") > gateway.getEffectiveOrders().get("y"));
    }

    @Test
    public void testPluginDataAnchorsEqualityAndDefaults() {
        PluginData first = PluginData.builder().name("x").sort(0).build();
        PluginData second = PluginData.builder().name("x").sort(0).build();
        assertEquals(first, second);
        assertNull(first.getSortAfter());
        second.setSortAfter(Set.of("a"));
        assertFalse(first.equals(second));
    }

    private static PluginOrderResolver.Node fixed(final String name, final int order) {
        return PluginOrderResolver.node(name, order, order, Set.of(), Set.of());
    }

    private static PluginOrderResolver.Node anchored(final String name, final Set<String> after, final Set<String> before) {
        return PluginOrderResolver.node(name, null, 0, after, before);
    }

    private static List<String> orderedNames(final Map<String, Integer> orders, final List<PluginOrderResolver.Node> nodes) {
        return nodes.stream()
                .map(PluginOrderResolver.Node::getName)
                .sorted((left, right) -> {
                    int compare = Integer.compare(orders.get(left), orders.get(right));
                    if (compare != 0) {
                        return compare;
                    }
                    int leftTie = nodes.stream().filter(node -> node.getName().equals(left)).findFirst()
                            .map(PluginOrderResolver.Node::getTieBreakOrder).orElse(0);
                    int rightTie = nodes.stream().filter(node -> node.getName().equals(right)).findFirst()
                            .map(PluginOrderResolver.Node::getTieBreakOrder).orElse(0);
                    return Integer.compare(leftTie, rightTie);
                })
                .toList();
    }
}

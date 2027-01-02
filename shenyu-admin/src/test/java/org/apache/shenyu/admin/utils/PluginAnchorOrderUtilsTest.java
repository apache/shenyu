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

package org.apache.shenyu.admin.utils;

import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Map;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test Cases for PluginAnchorOrderUtils.
 */
class PluginAnchorOrderUtilsTest {

    @Test
    void testNormalizeTargetsFiltersBlanks() {
        assertEquals(Set.of("a", "b"), PluginAnchorOrderUtils.normalizeTargets(Set.of("a", " ", "b")));
        assertTrue(PluginAnchorOrderUtils.normalizeTargets(null).isEmpty());
    }

    @Test
    void testValidateMutualExclusion() {
        PluginAnchorOrderUtils.validate(20, null, null);
        PluginAnchorOrderUtils.validate(0, Set.of("a"), null);
        assertThrows(ShenyuAdminException.class, () -> PluginAnchorOrderUtils.validate(20, Set.of("a"), null));
        assertThrows(ShenyuAdminException.class, () -> PluginAnchorOrderUtils.validate(0, null, null));
    }

    @Test
    void testResolveEffectiveSortsAndDeferredFallback() {
        List<PluginAnchorOrderUtils.Row> rows = List.of(
                PluginAnchorOrderUtils.row("a", 10, null, null),
                PluginAnchorOrderUtils.row("b", 20, null, null),
                PluginAnchorOrderUtils.row("x", 0, Set.of("a", "b", "missing"), null),
                PluginAnchorOrderUtils.row("y", 0, Set.of("a", "global"), null),
                PluginAnchorOrderUtils.row("z", 0, Set.of("a", "b"), null));
        Map<String, Integer> sorts = PluginAnchorOrderUtils.resolveEffectiveSorts(rows);
        assertTrue(sorts.get("z") >= 20);
        assertFalse(sorts.containsKey("x"));
        assertFalse(sorts.containsKey("y"));
        PluginAnchorOrderUtils.validateNoCycle(rows);
    }

    @Test
    void testRejectsCycles() {
        List<PluginAnchorOrderUtils.Row> rows = List.of(
                PluginAnchorOrderUtils.row("a", 0, Set.of("b"), null),
                PluginAnchorOrderUtils.row("b", 0, Set.of("c"), null),
                PluginAnchorOrderUtils.row("c", 0, Set.of("a"), null));
        ShenyuAdminException ex = assertThrows(ShenyuAdminException.class,
                () -> PluginAnchorOrderUtils.validateNoCycle(rows));
        assertTrue(ex.getMessage().contains("a"));
    }

    @Test
    void testRejectsBeforeCycle() {
        List<PluginAnchorOrderUtils.Row> rows = List.of(
                PluginAnchorOrderUtils.row("a", 0, null, Set.of("b")),
                PluginAnchorOrderUtils.row("b", 0, null, Set.of("a")));
        assertThrows(ShenyuAdminException.class, () -> PluginAnchorOrderUtils.validateNoCycle(rows));
    }

    @Test
    void testRejectsCycleWithUnknownTarget() {
        List<PluginAnchorOrderUtils.Row> rows = List.of(
                PluginAnchorOrderUtils.row("a", 0, Set.of("b"), null),
                PluginAnchorOrderUtils.row("b", 0, Set.of("a", "global"), null));
        assertThrows(ShenyuAdminException.class, () -> PluginAnchorOrderUtils.validateNoCycle(rows));
    }

    @Test
    void testCompatibleDuplicateEdgeIsSolved() {
        List<PluginAnchorOrderUtils.Row> rows = List.of(
                PluginAnchorOrderUtils.row("a", 10, null, null),
                PluginAnchorOrderUtils.row("b", 0, Set.of("a"), null),
                PluginAnchorOrderUtils.row("c", 0, null, Set.of("b")));
        Map<String, Integer> sorts = PluginAnchorOrderUtils.resolveEffectiveSorts(rows);
        assertTrue(sorts.get("c") <= sorts.get("b"));
        assertTrue(sorts.get("b") >= 10);
        PluginAnchorOrderUtils.validateNoCycle(rows);
    }
}

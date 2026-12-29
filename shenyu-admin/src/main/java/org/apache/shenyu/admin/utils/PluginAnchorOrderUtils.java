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

import org.apache.commons.lang3.StringUtils;
import org.apache.shenyu.admin.exception.ShenyuAdminException;
import org.apache.shenyu.common.utils.PluginOrderResolver;

import java.util.Collection;
import java.util.Collections;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Validation and effective-order resolution for plugin sortAfter/sortBefore anchors.
 */
public final class PluginAnchorOrderUtils {

    private static final int MANUAL_SORT_MIN = 1;

    private PluginAnchorOrderUtils() {
    }

    /**
     * Normalize anchor target names by dropping null and blank entries.
     *
     * @param targets anchor target names
     * @return target names without blank entries
     */
    public static Set<String> normalizeTargets(final Collection<String> targets) {
        if (Objects.isNull(targets)) {
            return Collections.emptySet();
        }
        Set<String> result = new LinkedHashSet<>();
        for (String target : targets) {
            if (StringUtils.isNotBlank(target)) {
                result.add(target.trim());
            }
        }
        return result;
    }

    /**
     * Validate that sort is 0 if and only if anchors are configured.
     *
     * @param sort       configured sort
     * @param sortAfter  after targets
     * @param sortBefore before targets
     */
    public static void validate(final Integer sort, final Collection<String> sortAfter, final Collection<String> sortBefore) {
        boolean hasAnchors = !normalizeTargets(sortAfter).isEmpty() || !normalizeTargets(sortBefore).isEmpty();
        boolean dynamic = Objects.nonNull(sort) && sort == PluginOrderResolver.DEFERRED_ORDER;
        if (hasAnchors != dynamic) {
            throw new ShenyuAdminException("A plugin with sortAfter/sortBefore must use sort=0, and a plugin with sort=0 must declare anchors");
        }
    }

    /**
     * Reject anchor configurations that contain a cycle or unsatisfiable constraints.
     *
     * @param rows plugin rows in one namespace
     */
    public static void validateNoCycle(final Collection<Row> rows) {
        PluginOrderResolver.Result result = PluginOrderResolver.resolve(toNodes(rows), true);
        if (!result.isSolved()) {
            throw new ShenyuAdminException("Plugin sortAfter/sortBefore constraints are unsatisfiable for plugins: " + result.getCyclePlugins());
        }
    }

    /**
     * Resolve effective sort values for anchored plugins in one namespace.
     *
     * @param rows plugin rows in one namespace
     * @return effective sort values keyed by plugin name; deferred plugins are omitted
     */
    public static Map<String, Integer> resolveEffectiveSorts(final Collection<Row> rows) {
        PluginOrderResolver.Result result = PluginOrderResolver.resolve(toNodes(rows), true);
        if (!result.isSolved()) {
            throw new ShenyuAdminException("Plugin sortAfter/sortBefore constraints are unsatisfiable for plugins: " + result.getCyclePlugins());
        }
        return result.getEffectiveOrders();
    }

    /**
     * Create a plugin order row.
     *
     * @param name       plugin name
     * @param sort       configured sort
     * @param sortAfter  after targets
     * @param sortBefore before targets
     * @return row
     */
    public static Row row(final String name, final Integer sort, final Collection<String> sortAfter, final Collection<String> sortBefore) {
        return new Row(name, sort, normalizeTargets(sortAfter), normalizeTargets(sortBefore));
    }

    private static List<PluginOrderResolver.Node> toNodes(final Collection<Row> rows) {
        return rows.stream()
                .filter(Objects::nonNull)
                .filter(row -> StringUtils.isNotBlank(row.name()))
                .map(row -> PluginOrderResolver.node(row.name(), fixedOrder(row), sort(row.sort()),
                        row.sortAfter(), row.sortBefore()))
                .toList();
    }

    private static Integer fixedOrder(final Row row) {
        if (Objects.isNull(row.sort()) || row.sort() == PluginOrderResolver.DEFERRED_ORDER) {
            return null;
        }
        return row.sort() >= MANUAL_SORT_MIN ? row.sort() : null;
    }

    private static int sort(final Integer value) {
        return Objects.isNull(value) ? PluginOrderResolver.DEFERRED_ORDER : value;
    }

    /**
     * Plugin row carrying persisted sort and anchor target names.
     *
     * @param name       plugin name
     * @param sort       configured sort
     * @param sortAfter  after targets
     * @param sortBefore before targets
     */
    public record Row(String name, Integer sort, Set<String> sortAfter, Set<String> sortBefore) {
    }
}

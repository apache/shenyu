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

package org.apache.shenyu.k8s.reconciler;

import org.apache.shenyu.common.dto.SelectorData;

import java.time.Instant;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Objects;

/**
 * Assigns dense selector sort ranks across all accepted HTTPRoutes. The parser's packed
 * sort carries the per-match precedence and rule order; this ranking applies the Gateway
 * API cross-Route tie-break (oldest creation timestamp, then namespace/name compared as
 * one {namespace}/{name} string) before the
 * first matching rule of the selected Route, and keeps every selector's sort inside the
 * existing int sort contract.
 */
final class GatewayApiRouteOrder {

    private static final int RULE_RANK_BITS = 4;

    private static final int RULE_RANK_MASK = 0xF;

    private GatewayApiRouteOrder() {
    }

    /**
     * Assigns dense sort ranks to every selector of the given routes.
     *
     * @param routes parsed selectors of every accepted route, with route metadata
     */
    static void assignDenseSorts(final List<RouteSelectors> routes) {
        List<RankedSelector> ranked = new ArrayList<>();
        for (RouteSelectors route : routes) {
            for (SelectorData selector : route.selectors) {
                ranked.add(new RankedSelector(route, selector));
            }
        }
        ranked.sort(Comparator.comparingLong((RankedSelector entry) -> entry.precedenceRank)
                .thenComparing(entry -> entry.route.creationTimestamp)
                .thenComparing(entry -> entry.route.namespace + "/" + entry.route.name)
                .thenComparingInt(entry -> entry.ruleRank)
                .thenComparing(entry -> entry.selector.getId()));
        for (int index = 0; index < ranked.size(); index++) {
            ranked.get(index).selector.setSort(index);
        }
    }

    /**
     * A route's parsed selectors with the metadata that breaks cross-Route ties.
     */
    static final class RouteSelectors {

        private final String namespace;

        private final String name;

        private final Instant creationTimestamp;

        private final List<SelectorData> selectors;

        RouteSelectors(final String namespace, final String name, final Instant creationTimestamp,
                       final List<SelectorData> selectors) {
            this.namespace = namespace;
            this.name = name;
            this.creationTimestamp = creationTimestamp;
            this.selectors = selectors;
        }

        String getNamespace() {
            return namespace;
        }

        String getName() {
            return name;
        }

        List<SelectorData> getSelectors() {
            return selectors;
        }
    }

    /** One selector with the fields decoded from its parser-packed sort. */
    private static final class RankedSelector {

        private final RouteSelectors route;

        private final SelectorData selector;

        private final long precedenceRank;

        private final int ruleRank;

        private RankedSelector(final RouteSelectors route, final SelectorData selector) {
            this.route = route;
            this.selector = selector;
            long rawRank = Integer.toUnsignedLong(Objects.requireNonNullElse(selector.getSort(), 0) ^ Integer.MIN_VALUE);
            this.precedenceRank = rawRank >>> RULE_RANK_BITS;
            this.ruleRank = (int) (rawRank & RULE_RANK_MASK);
        }
    }
}

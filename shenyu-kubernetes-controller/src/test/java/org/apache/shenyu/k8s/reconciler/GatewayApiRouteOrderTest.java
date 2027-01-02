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
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

import java.time.Instant;
import java.util.ArrayList;
import java.util.List;

/** Cross-Route tie-break and dense sort ranking tests derived from the Gateway API precedence wording. */
public final class GatewayApiRouteOrderTest {

    private static final Instant OLDER = Instant.parse("2026-01-01T00:00:00Z");

    private static final Instant NEWER = Instant.parse("2026-01-02T00:00:00Z");

    @Test
    public void testOldestRouteWinsCrossRouteTie() {
        SelectorData newer = selector("newer", 255, 1022, 0);
        SelectorData older = selector("older", 255, 1022, 0);
        GatewayApiRouteOrder.assignDenseSorts(List.of(
                new GatewayApiRouteOrder.RouteSelectors("ns", "newer", NEWER, List.of(newer)),
                new GatewayApiRouteOrder.RouteSelectors("ns", "older", OLDER, List.of(older))));
        Assertions.assertTrue(older.getSort() < newer.getSort(),
                "the oldest Route must win when match precedence ties across Routes");
        Assertions.assertEquals(0, older.getSort());
        Assertions.assertEquals(1, newer.getSort());
    }

    @Test
    public void testNamespaceThenNameBreakTimestampTie() {
        SelectorData alphaA = selector("alpha-a", 255, 1022, 0);
        SelectorData alphaZ = selector("alpha-z", 255, 1022, 0);
        SelectorData betaA = selector("beta-a", 255, 1022, 0);
        GatewayApiRouteOrder.assignDenseSorts(List.of(
                new GatewayApiRouteOrder.RouteSelectors("beta", "a-route", OLDER, List.of(betaA)),
                new GatewayApiRouteOrder.RouteSelectors("alpha", "z-route", OLDER, List.of(alphaZ)),
                new GatewayApiRouteOrder.RouteSelectors("alpha", "a-route", OLDER, List.of(alphaA))));
        Assertions.assertEquals(0, alphaA.getSort());
        Assertions.assertEquals(1, alphaZ.getSort());
        Assertions.assertEquals(2, betaA.getSort());
    }

    @Test
    public void testNamespaceSlashNameOrderBreaksTimestampTie() {
        SelectorData teamApi = selector("team-api", 255, 1022, 0);
        SelectorData teamADashApi = selector("team-a-api", 255, 1022, 0);
        GatewayApiRouteOrder.assignDenseSorts(List.of(
                new GatewayApiRouteOrder.RouteSelectors("team", "api", OLDER, List.of(teamApi)),
                new GatewayApiRouteOrder.RouteSelectors("team-a", "api", OLDER, List.of(teamADashApi))));
        Assertions.assertEquals(0, teamADashApi.getSort(),
                "team-a/api sorts before team/api when compared as {namespace}/{name}");
        Assertions.assertEquals(1, teamApi.getSort());
    }

    @Test
    public void testMatchPrecedenceOutranksRouteOrder() {
        SelectorData olderPrefix = selector("older-prefix", 255, 1022, 0);
        SelectorData newerExact = selector("newer-exact", 255, 0, 0);
        GatewayApiRouteOrder.assignDenseSorts(List.of(
                new GatewayApiRouteOrder.RouteSelectors("ns", "older", OLDER, List.of(olderPrefix)),
                new GatewayApiRouteOrder.RouteSelectors("ns", "newer", NEWER, List.of(newerExact))));
        Assertions.assertTrue(newerExact.getSort() < olderPrefix.getSort(),
                "an exact path match on a newer Route must outrank a prefix match on an older Route");
    }

    @Test
    public void testRouteOrderOutranksRuleOrderAcrossRoutes() {
        SelectorData olderLaterRule = selector("older-later-rule", 255, 1022, 5);
        SelectorData newerFirstRule = selector("newer-first-rule", 255, 1022, 0);
        GatewayApiRouteOrder.assignDenseSorts(List.of(
                new GatewayApiRouteOrder.RouteSelectors("ns", "newer", NEWER, List.of(newerFirstRule)),
                new GatewayApiRouteOrder.RouteSelectors("ns", "older", OLDER, List.of(olderLaterRule))));
        Assertions.assertTrue(olderLaterRule.getSort() < newerFirstRule.getSort(),
                "cross-Route tie-break precedes the first matching rule of the selected Route");
    }

    @Test
    public void testFirstRuleWinsWithinSameRoute() {
        SelectorData firstRule = selector("first-rule", 255, 1022, 0);
        SelectorData secondRule = selector("second-rule", 255, 1022, 1);
        GatewayApiRouteOrder.assignDenseSorts(List.of(
                new GatewayApiRouteOrder.RouteSelectors("ns", "route", OLDER, List.of(secondRule, firstRule))));
        Assertions.assertEquals(0, firstRule.getSort());
        Assertions.assertEquals(1, secondRule.getSort());
    }

    @Test
    public void testDenseSortsAreContiguousAndDeterministic() {
        SelectorData wildcard = selector("wildcard", 240, 1022, 0);
        SelectorData exactHost = selector("exact-host", 0, 1022, 0);
        SelectorData exactPath = selector("exact-path", 255, 0, 0);
        List<SelectorData> selectors = new ArrayList<>(List.of(wildcard, exactHost, exactPath));
        List<GatewayApiRouteOrder.RouteSelectors> routes = List.of(
                new GatewayApiRouteOrder.RouteSelectors("ns", "route", OLDER, selectors));
        GatewayApiRouteOrder.assignDenseSorts(routes);
        Assertions.assertEquals(0, exactHost.getSort());
        Assertions.assertEquals(1, wildcard.getSort());
        Assertions.assertEquals(2, exactPath.getSort());
        GatewayApiRouteOrder.assignDenseSorts(routes);
        Assertions.assertEquals(0, exactHost.getSort());
        Assertions.assertEquals(1, wildcard.getSort());
        Assertions.assertEquals(2, exactPath.getSort());
    }

    /** Builds a selector with the parser's packed precedence rank layout; lower ranks win. */
    private static SelectorData selector(final String id, final int hostnameRank, final int pathRank, final int ruleRank) {
        int rawRank = hostnameRank << 24 | pathRank << 13 | 1 << 12 | 15 << 8 | 15 << 4 | ruleRank;
        return SelectorData.builder().id(id).sort(rawRank ^ Integer.MIN_VALUE).build();
    }
}

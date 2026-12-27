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

package org.apache.shenyu.plugin.base.cache;

import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;
import java.util.Objects;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * The tests for {@link RuleIndex}.
 */
public final class RuleIndexTest {

    private static final String TENANT_HEADER = "X-Tenant";

    private static final String PATH = "/api/orders";

    /**
     * An index over rules that carry a tenant equality condition buckets them by
     * the configured tenant value.
     */
    @Test
    public void aTenantConditionKeysTheBuckets() {
        final RuleIndex index = RuleIndex.build(List.of(
                tenantRule("t1", 0),
                tenantRule("t2", 1),
                tenantRule("t1", 2)));

        assertTrue(index.isPartitionable());
        assertEquals("header", index.getParamType());
        assertEquals(TENANT_HEADER, index.getParamName());
        assertEquals(2, index.bucketCount(), "two distinct tenants make two buckets");
        assertEquals(0, index.unpartitionedCount(), "every rule carries the tenant condition");
        assertEquals(List.of("t1", "t1"), idsOf(index.candidates("t1")));
        assertEquals(List.of("t2"), idsOf(index.candidates("t2")));
    }

    /**
     * A request whose keying value no rule configures reaches only the rules that
     * are not bucketed.
     */
    @Test
    public void anUnknownValueReachesOnlyTheUnpartitionedRules() {
        final RuleIndex index = RuleIndex.build(List.of(
                tenantRule("t1", 0),
                tenantRule("t2", 1),
                pathRule("fallback", 2)));

        assertEquals(List.of("fallback"), idsOf(index.candidates("no-such-tenant")));
        assertEquals(1, index.unpartitionedCount());
    }

    /**
     * The candidate list keeps the order the rules had in the selector's rule list,
     * so a tie between two rules still keeps the first one the matcher saw.
     */
    @Test
    public void theCandidateListKeepsTheRuleListOrder() {
        final RuleIndex index = RuleIndex.build(List.of(
                tenantRule("t1", 0),
                pathRule("fallback-1", 1),
                tenantRule("t1", 2),
                pathRule("fallback-2", 3)));

        assertEquals(List.of("t1", "fallback-1", "t1", "fallback-2"),
                idsOf(index.candidates("t1")),
                "the merged order must be the rule list order, not the bucket first");
    }

    /**
     * The index narrows the candidate set and does not decide the winner. The
     * winner is the production matcher's decision, because it compares candidates
     * with a field the configuration does not fix.
     */
    @Test
    public void theIndexNarrowsTheCandidatesWithoutDecidingTheWinner() {
        final RuleIndex index = RuleIndex.build(List.of(
                tenantRule("t1", 0),
                tenantRule("t2", 1),
                tenantRule("t3", 2)));

        final List<RuleData> candidates = index.candidates("t1");

        assertEquals(1, candidates.size(), "only the bucket of the request's value survives");
        assertEquals("t1", candidates.get(0).getId());
        assertEquals(2, candidates.get(0).getConditionDataList().size(),
                "the rule keeps the tenant condition and the path condition");
    }

    /**
     * A rule that cannot be bucketed stays in the general list and is evaluated for
     * every request.
     */
    @Test
    public void aRuleThatCannotBeBucketedStaysInTheGeneralList() {
        final RuleIndex index = RuleIndex.build(List.of(
                tenantRule("t1", 0),
                pathRule("path-only", 1),
                orRule("or-mode", 2),
                twoConditionsRule("two-conditions", 3)));

        assertEquals(3, index.unpartitionedCount(),
                "the path-only, the OR-mode and the two-condition rules cannot be bucketed");
        assertEquals(List.of("t1", "path-only", "or-mode", "two-conditions"),
                idsOf(index.candidates("t1")));
    }

    /**
     * A rule whose configured value is null or blank cannot key a bucket. The judge
     * would fail on the request that evaluates it, and the index must not fail while
     * the configuration is being published.
     */
    @Test
    public void aBlankConfiguredValueCannotKeyABucket() {
        final RuleIndex index = RuleIndex.build(List.of(
                tenantRule("t1", 0),
                tenantRuleWithValue(null, 1),
                tenantRuleWithValue("   ", 2)));

        assertEquals(2, index.unpartitionedCount(),
                "a null or blank configured value falls back to the general list");
        assertEquals(1, index.bucketCount(), "only the usable value makes a bucket");
        assertEquals(List.of("t1", "blank-null", "blank-space"), idsOf(index.candidates("t1")));
    }

    /**
     * The configured value is trimmed, because that is the value the judge compares
     * against.
     */
    @Test
    public void theConfiguredValueIsTrimmed() {
        final RuleIndex index = RuleIndex.build(List.of(tenantRuleWithValue("  t1  ", 0, "trimmed")));

        assertEquals(List.of("trimmed"), idsOf(index.candidates("t1")));
    }

    /**
     * The request's value is not trimmed: the judge trims the configured value
     * only, so trimming the request value here would match tenants that the
     * unindexed path rejects.
     */
    @Test
    public void theRequestValueIsNotTrimmed() {
        final RuleIndex index = RuleIndex.build(List.of(tenantRule("t1", 0)));

        assertEquals(List.of(), idsOf(index.candidates(" t1")),
                "a request value with spaces must not match the trimmed configured value");
    }

    /**
     * Rules that carry no equality condition on a header or a query parameter
     * cannot be partitioned, so the index does not narrow at all.
     */
    @Test
    public void rulesWithoutAKeyableConditionAreNotPartitionable() {
        final RuleIndex index = RuleIndex.build(List.of(
                pathRule("a", 0),
                pathRule("b", 1)));

        assertFalse(index.isPartitionable());
        assertNull(index.getParamType());
        assertNull(index.getParamName());
        assertEquals(0, index.bucketCount());
        assertEquals(2, index.unpartitionedCount());
        assertEquals(List.of("a", "b"), idsOf(index.candidates("anything")));
    }

    /**
     * A header and a query parameter of the same name are counted separately, so a
     * query parameter does not become the keying parameter because it shares a name
     * with a header.
     */
    @Test
    public void aHeaderAndAQueryParameterOfTheSameNameAreCountedSeparately() {
        final RuleIndex index = RuleIndex.build(List.of(
                tenantRule("t1", 0),
                queryTenantRule("t2", 1)));

        assertEquals("header", index.getParamType(),
                "the header carries the same number of rules and comes first");
        assertEquals(1, index.bucketCount());
        assertEquals(List.of("query-t2"), idsOf(index.candidates("t2")),
                "the query rule is not bucketed by the header's key");
    }

    /**
     * A tie between two parameters keeps the one that comes first in the
     * configuration.
     */
    @Test
    public void aTieKeepsTheParameterThatComesFirst() {
        final RuleIndex index = RuleIndex.build(List.of(
                tenantRule("t1", 0),
                queryTenantRule("t2", 1)));

        assertEquals("header", index.getParamType());
    }

    /**
     * The candidate view of a bucket is built when the index is built, so every
     * request that carries the same keying value gets the same instance and a
     * request allocates nothing to obtain its candidates.
     */
    @Test
    public void theCandidateViewOfABucketIsTheSameInstanceForEveryRequest() {
        final RuleIndex index = RuleIndex.build(List.of(
                tenantRule("t1", 0),
                tenantRule("t2", 1)));

        assertSame(index.candidates("t1"), index.candidates("t1"),
                "the same keying value must yield the same view instance");
        assertNotSame(index.candidates("t1"), index.candidates("t2"),
                "different keying values must not share one view");
    }

    /**
     * A request whose keying value no rule configures gets the general view, and
     * gets the same instance every time.
     */
    @Test
    public void anUnknownKeyingValueReusesTheGeneralView() {
        final RuleIndex index = RuleIndex.build(List.of(
                tenantRule("t1", 0),
                tenantRule("t2", 1),
                pathRule("fallback", 2)));

        assertSame(index.candidates("unknown"), index.candidates("unknown"),
                "an unknown value must yield the same general view instance");
        assertNotSame(index.candidates("unknown"), index.candidates("t1"),
                "a bucketed value and an unknown one must not share a view");
    }

    /**
     * The view is handed out to the matcher, so a caller that tries to modify it
     * must be refused rather than be allowed to corrupt the index.
     */
    @Test
    public void theCandidateViewCannotBeModified() {
        final RuleIndex index = RuleIndex.build(List.of(
                tenantRule("t1", 0),
                tenantRule("t2", 1),
                pathRule("fallback", 2)));

        assertThrows(UnsupportedOperationException.class,
                () -> index.candidates("t1").set(0, tenantRule("t3", 3)),
                "the candidate view must reject a replacement");
        assertThrows(UnsupportedOperationException.class,
                () -> index.candidates("t1").add(tenantRule("t3", 3)),
                "the candidate view must reject an addition");
        assertThrows(UnsupportedOperationException.class,
                () -> index.candidates("t1").remove(0),
                "the candidate view must reject a removal");
        assertThrows(UnsupportedOperationException.class,
                () -> index.candidates("unknown").clear(),
                "the general view must reject a clearing");
    }

    /**
     * The view is shared, so a failed modification must leave it exactly as it was.
     */
    @Test
    public void aRefusedModificationLeavesTheViewUnchanged() {
        final RuleIndex index = RuleIndex.build(List.of(
                tenantRule("t1", 0),
                tenantRule("t2", 1)));

        final List<RuleData> view = index.candidates("t1");

        assertThrows(UnsupportedOperationException.class,
                () -> view.set(0, tenantRule("t3", 2)));

        assertEquals(List.of("t1"), idsOf(index.candidates("t1")),
                "a refused modification must leave the shared view unchanged");
        assertEquals(1, index.candidates("t1").size(),
                "a refused modification must leave the shared view unchanged");
    }

    /**
     * An empty rule list is not an error: it produces an index that narrows
     * nothing.
     */
    @Test
    public void anEmptyRuleListProducesAnIndexThatNarrowsNothing() {
        final RuleIndex index = RuleIndex.build(List.of());

        assertFalse(index.isPartitionable());
        assertEquals(0, index.bucketCount());
        assertEquals(0, index.unpartitionedCount());
        assertTrue(index.candidates("anything").isEmpty());
    }

    /**
     * A null rule list is not an error either.
     */
    @Test
    public void aNullRuleListProducesAnIndexThatNarrowsNothing() {
        final RuleIndex index = RuleIndex.build(null);

        assertFalse(index.isPartitionable());
        assertTrue(index.candidates("anything").isEmpty());
    }

    /**
     * The candidate list of a request is the same set the matcher would have
     * evaluated without the index, minus the rules that the request's keying value
     * rules out. The rules that survive are exactly the ones whose tenant condition
     * matches, plus the ones that carry no tenant condition.
     */
    @Test
    public void theCandidateSetIsTheRuleSetMinusTheOtherTenants() {
        final List<RuleData> rules = List.of(
                tenantRule("t1", 0),
                tenantRule("t2", 1),
                pathRule("path-only", 2));

        final RuleIndex index = RuleIndex.build(rules);

        final List<String> expected = rules.stream()
                .map(RuleData::getId)
                .filter(id -> !"t2".equals(id))
                .collect(Collectors.toList());
        assertEquals(expected, idsOf(index.candidates("t1")));
    }

    /**
     * The index does not evaluate any condition itself: the rules it hands out
     * still carry their conditions, so the production matcher evaluates them.
     */
    @Test
    public void theIndexDoesNotEvaluateTheConditions() {
        final RuleIndex index = RuleIndex.build(List.of(tenantRule("t1", 0)));

        final RuleData rule = index.candidates("t1").get(0);

        assertNotNull(rule.getConditionDataList());
        assertEquals(2, rule.getConditionDataList().size(),
                "the rule keeps its conditions: the matcher still evaluates them");
    }

    private static List<String> idsOf(final List<RuleData> rules) {
        return rules.stream().map(RuleData::getId).collect(Collectors.toList());
    }

    private static RuleData tenantRule(final String tenant, final int sort) {
        return tenantRuleWithValue(tenant, sort, tenant);
    }

    private static RuleData tenantRuleWithValue(final String value, final int sort) {
        return tenantRuleWithValue(value, sort, "blank-" + (Objects.isNull(value) ? "null" : "space"));
    }

    private static RuleData tenantRuleWithValue(final String value, final int sort, final String id) {
        final ConditionData header = new ConditionData();
        header.setParamType("header");
        header.setParamName(TENANT_HEADER);
        header.setOperator("=");
        header.setParamValue(value);
        return rule(id, sort, MatchModeEnum.AND, List.of(header, pathCondition()));
    }

    private static RuleData queryTenantRule(final String tenant, final int sort) {
        final ConditionData query = new ConditionData();
        query.setParamType("query");
        query.setParamName(TENANT_HEADER);
        query.setOperator("=");
        query.setParamValue(tenant);
        return rule("query-" + tenant, sort, MatchModeEnum.AND, List.of(query, pathCondition()));
    }

    private static RuleData pathRule(final String id, final int sort) {
        return rule(id, sort, MatchModeEnum.AND, List.of(pathCondition()));
    }

    private static RuleData orRule(final String id, final int sort) {
        final ConditionData header = new ConditionData();
        header.setParamType("header");
        header.setParamName(TENANT_HEADER);
        header.setOperator("=");
        header.setParamValue("t1");
        return rule(id, sort, MatchModeEnum.OR, List.of(header, pathCondition()));
    }

    private static RuleData twoConditionsRule(final String id, final int sort) {
        final ConditionData header = new ConditionData();
        header.setParamType("header");
        header.setParamName(TENANT_HEADER);
        header.setOperator("=");
        header.setParamValue("t1");
        final ConditionData query = new ConditionData();
        query.setParamType("query");
        query.setParamName("region");
        query.setOperator("=");
        query.setParamValue("eu");
        return rule(id, sort, MatchModeEnum.AND, List.of(header, query));
    }

    private static ConditionData pathCondition() {
        final ConditionData path = new ConditionData();
        path.setParamType("uri");
        path.setParamName("/");
        path.setOperator("match");
        path.setParamValue(PATH);
        return path;
    }

    private static RuleData rule(final String id, final int sort, final MatchModeEnum mode,
                                 final List<ConditionData> conditions) {
        final List<ConditionData> conditionList = new ArrayList<>(conditions);
        return RuleData.builder()
                .id(id)
                .name(id)
                .pluginName("rule-index-test")
                .selectorId("selector-0")
                .enabled(true)
                .matchRestful(false)
                .matchMode(mode.getCode())
                .sort(sort)
                .conditionDataList(conditionList)
                .build();
    }
}

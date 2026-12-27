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

import org.apache.commons.collections4.CollectionUtils;
import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.enums.MatchModeEnum;

import java.util.AbstractList;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.NoSuchElementException;
import java.util.Objects;

/**
 * An immutable index over one selector's rules that narrows the candidate set for a
 * request.
 *
 * <p>The index buckets the rules by the value of a single equality condition on a
 * header or query parameter, and keeps the rules that cannot be bucketed in a
 * general list. A request reads the keying value once, takes that bucket together
 * with the general list, and the production matcher decides the winner over that
 * smaller set.
 *
 * <p>Only the candidate set changes. The conditions of a candidate are evaluated by
 * the production matcher, so a bucket narrows the search without deciding the
 * outcome. In particular the index does not pre-order the candidates and does not
 * pre-select a winner: the production matcher compares candidates with
 * {@code outranks}, which reads a mutable field that the configuration does not fix,
 * so the decision has to stay where it is.
 *
 * <p>The candidate list of a request keeps the order the rules had in the selector's
 * rule list. The index therefore merges the bucket and the general list by the
 * position each rule had there, and never reorders them.
 *
 * <p>The index is immutable once built, and it is published together with the rule
 * list it was built from, so a reader never observes a half-updated index.
 */
public final class RuleIndex {

    /**
     * The parameter type of a header condition.
     */
    public static final String HEADER_PARAM_TYPE = "header";

    /**
     * The parameter type of a query parameter condition.
     */
    public static final String QUERY_PARAM_TYPE = "query";

    /**
     * The operator of a condition that can key a bucket.
     */
    public static final String EQUALS_OPERATOR = "=";

    /**
     * The separator between a parameter type and a parameter name in the key they are
     * counted under. A parameter type never contains it.
     */
    private static final String PARAMETER_KEY_SEPARATOR = "\n";

    /**
     * The type of the parameter whose value keys the buckets.
     */
    private final String paramType;

    /**
     * The name of the parameter whose value keys the buckets.
     */
    private final String paramName;

    /**
     * The rules that no keying value can partition.
     */
    private final List<Entry> general;

    /**
     * The candidate view of each bucket, built once. The view of a bucket is
     * immutable, so the same instance can be handed to every request that carries
     * that bucket's value.
     */
    private final Map<String, List<RuleData>> bucketViews;

    /**
     * The candidate view of the rules that no keying value can partition. It is also
     * the view of a request whose keying value no rule configures.
     */
    private final List<RuleData> generalView;

    /**
     * Whether the index can narrow the candidate set at all.
     */
    private final boolean partitionable;

    private RuleIndex(final String paramType, final String paramName,
                      final List<Entry> general,
                      final Map<String, List<RuleData>> bucketViews,
                      final List<RuleData> generalView,
                      final boolean partitionable) {
        this.paramType = paramType;
        this.paramName = paramName;
        this.general = general;
        this.bucketViews = bucketViews;
        this.generalView = generalView;
        this.partitionable = partitionable;
    }

    /**
     * Build the index of one selector's rules.
     *
     * <p>The keying parameter is the header or query parameter whose equality
     * condition carries the most rules. Only rules in {@code AND} mode qualify, and a
     * rule qualifies only when it carries exactly one equality condition on one
     * header or query parameter. Everything else stays in the general list and is
     * decided by the production matcher.
     *
     * <p>A rule whose configured value is null or blank cannot key a bucket: the
     * judge would fail on the request that evaluates it, and the index must not fail
     * while the configuration is being published. Such a rule is decided by the
     * production matcher as before.
     *
     * @param rules the selector's rules, in the order they are matched in
     * @return the index
     */
    public static RuleIndex build(final List<RuleData> rules) {
        final List<RuleData> safeRules = Objects.isNull(rules) ? List.of() : rules;
        final String[] key = findKeyingParameter(safeRules);
        if (Objects.isNull(key)) {
            final List<Entry> general = new ArrayList<>(safeRules.size());
            for (int position = 0; position < safeRules.size(); position++) {
                general.add(new Entry(safeRules.get(position), position));
            }
            final List<Entry> frozenGeneral = List.copyOf(general);
            return new RuleIndex(null, null, frozenGeneral, Map.of(),
                    new GeneralView(frozenGeneral), false);
        }
        final Map<String, List<Entry>> buckets = new LinkedHashMap<>();
        final List<Entry> general = new ArrayList<>();
        for (int position = 0; position < safeRules.size(); position++) {
            final RuleData rule = safeRules.get(position);
            final String bucketKey = bucketKeyOf(rule, key[0], key[1]);
            if (Objects.isNull(bucketKey)) {
                general.add(new Entry(rule, position));
            } else {
                buckets.computeIfAbsent(bucketKey, ignored -> new ArrayList<>()).add(new Entry(rule, position));
            }
        }
        final Map<String, List<Entry>> frozen = new LinkedHashMap<>();
        buckets.forEach((bucketKey, value) -> frozen.put(bucketKey, List.copyOf(value)));
        final List<Entry> frozenGeneral = List.copyOf(general);
        // The view of a bucket is immutable: the bucket and the general list are
        // frozen above and never change afterwards. So the view is built once here
        // and the same instance serves every request that carries this bucket's
        // value, which is what keeps a request from allocating one.
        final Map<String, List<RuleData>> views = new LinkedHashMap<>();
        frozen.forEach((bucketKey, value) -> views.put(bucketKey, new MergedView(value, frozenGeneral)));
        return new RuleIndex(key[0], key[1], frozenGeneral,
                Collections.unmodifiableMap(views), new GeneralView(frozenGeneral), true);
    }

    /**
     * Whether the index can narrow the candidate set.
     *
     * @return {@code true} when the index is partitionable
     */
    public boolean isPartitionable() {
        return partitionable;
    }

    /**
     * The type of the parameter that keys the buckets.
     *
     * @return the parameter type, or {@code null} when the index is not partitionable
     */
    public String getParamType() {
        return paramType;
    }

    /**
     * The name of the parameter that keys the buckets.
     *
     * @return the parameter name, or {@code null} when the index is not partitionable
     */
    public String getParamName() {
        return paramName;
    }

    /**
     * The number of buckets, that is, the number of distinct configured values.
     *
     * @return the bucket count
     */
    public int bucketCount() {
        return bucketViews.size();
    }

    /**
     * The number of rules that are not bucketed and are therefore evaluated for
     * every request.
     *
     * @return the unpartitioned rule count
     */
    public int unpartitionedCount() {
        return general.size();
    }

    /**
     * The candidates a request with the given keying value may match.
     *
     * <p>The returned list holds the bucket of that value and the general rules, in
     * the order they had in the selector's rule list. It is a view, not a copy: the
     * matcher walks it without allocating a merged collection.
     *
     * <p>The view is built when the index is built and is immutable, so the same
     * instance is returned for every request that carries the same keying value. A
     * request therefore allocates nothing to obtain its candidates.
     *
     * @param keyingValue the request's value for the keying parameter, untrimmed
     * @return the candidates, in match order
     */
    public List<RuleData> candidates(final String keyingValue) {
        final List<RuleData> view = bucketViews.get(keyingValue);
        if (Objects.isNull(view)) {
            return generalView;
        }
        return view;
    }

    private static String[] findKeyingParameter(final List<RuleData> rules) {
        // One pass over the list counts how many rules each candidate parameter
        // carries. A second pass over the same list buckets them, so the whole build
        // costs two passes rather than one pass per rule.
        final Map<String, Integer> counts = new LinkedHashMap<>();
        for (RuleData rule : rules) {
            if (!isBucketable(rule)) {
                continue;
            }
            final ConditionData condition = singleKeyableCondition(rule);
            if (Objects.isNull(condition)) {
                continue;
            }
            counts.merge(parameterKey(condition.getParamType(), condition.getParamName()), 1, Integer::sum);
        }
        String bestKey = null;
        int bestCount = 0;
        // The map keeps the parameters in the order the configuration lists them, so
        // a tie keeps the parameter that comes first in the configuration.
        for (Map.Entry<String, Integer> entry : counts.entrySet()) {
            if (entry.getValue() > bestCount) {
                bestKey = entry.getKey();
                bestCount = entry.getValue();
            }
        }
        if (Objects.isNull(bestKey)) {
            return null;
        }
        final int separator = bestKey.indexOf(PARAMETER_KEY_SEPARATOR);
        return new String[]{bestKey.substring(0, separator), bestKey.substring(separator + 1)};
    }

    /**
     * The key a parameter is counted under.
     *
     * <p>The type and the name are joined into one key so that a header and a query
     * parameter of the same name are counted separately.
     */
    private static String parameterKey(final String paramType, final String paramName) {
        return paramType + PARAMETER_KEY_SEPARATOR + paramName;
    }

    private static boolean isBucketable(final RuleData rule) {
        // An OR-mode rule cannot be bucketed: any one of its conditions can carry the
        // match, so its conditions do not together identify one request attribute.
        if (!MatchModeEnum.match(rule.getMatchMode(), MatchModeEnum.AND)) {
            return false;
        }
        return CollectionUtils.isNotEmpty(rule.getConditionDataList());
    }

    /**
     * The one condition that can key a bucket, or {@code null} when the rule does not
     * carry exactly one.
     *
     * <p>A rule that constrains two different parameters with equality is not
     * bucketed in this version: which of the two should key the bucket is a decision
     * the maintainers have not taken yet, and guessing it here would route requests
     * differently from the unindexed path.
     */
    private static ConditionData singleKeyableCondition(final RuleData rule) {
        ConditionData keying = null;
        for (ConditionData condition : rule.getConditionDataList()) {
            if (!isKeyable(condition)) {
                continue;
            }
            if (Objects.nonNull(keying)) {
                return null;
            }
            keying = condition;
        }
        return keying;
    }

    private static boolean isKeyable(final ConditionData condition) {
        if (Objects.isNull(condition) || !EQUALS_OPERATOR.equals(condition.getOperator())) {
            return false;
        }
        if (!HEADER_PARAM_TYPE.equals(condition.getParamType()) && !QUERY_PARAM_TYPE.equals(condition.getParamType())) {
            return false;
        }
        return Objects.nonNull(condition.getParamName()) && !condition.getParamName().isEmpty();
    }

    /**
     * The bucket a rule belongs to.
     *
     * <p>The key is the trimmed configured value, because that is the value
     * {@code EqualsPredicateJudge} compares against. A null or blank value cannot
     * key a bucket and yields {@code null}, which puts the rule in the general list.
     */
    private static String bucketKeyOf(final RuleData rule, final String paramType, final String paramName) {
        if (!isBucketable(rule)) {
            return null;
        }
        final ConditionData condition = singleKeyableCondition(rule);
        if (Objects.isNull(condition)
                || !Objects.equals(condition.getParamType(), paramType)
                || !Objects.equals(condition.getParamName(), paramName)) {
            return null;
        }
        final String paramValue = condition.getParamValue();
        if (Objects.isNull(paramValue) || paramValue.trim().isEmpty()) {
            return null;
        }
        return paramValue.trim();
    }

    /**
     * A rule together with the position it had in the selector's rule list.
     */
    private static final class Entry {

        private final RuleData rule;

        private final int position;

        Entry(final RuleData rule, final int position) {
            this.rule = rule;
            this.position = position;
        }
    }

    /**
     * The general rules alone, in match order.
     */
    private static final class GeneralView extends AbstractList<RuleData> {

        private final List<Entry> entries;

        GeneralView(final List<Entry> entries) {
            this.entries = entries;
        }

        @Override
        public RuleData get(final int index) {
            return entries.get(index).rule;
        }

        @Override
        public int size() {
            return entries.size();
        }
    }

    /**
     * The bucket and the general rules, in the order they had in the selector's rule
     * list.
     *
     * <p>The production matcher keeps the first candidate on an exact tie, so the
     * merged order must be the order the rules had and not the bucket first.
     */
    private static final class MergedView extends AbstractList<RuleData> {

        private final List<Entry> bucket;

        private final List<Entry> general;

        private final int size;

        MergedView(final List<Entry> bucket, final List<Entry> general) {
            this.bucket = bucket;
            this.general = general;
            this.size = bucket.size() + general.size();
        }

        @Override
        public RuleData get(final int index) {
            if (index < 0 || index >= size) {
                throw new IndexOutOfBoundsException("Index: " + index + ", Size: " + size);
            }
            // The merged order is the rule list order, so the element at an index is
            // found by walking the merge rather than by indexing one of the lists.
            final Iterator<RuleData> iterator = iterator();
            for (int i = 0; i < index; i++) {
                iterator.next();
            }
            return iterator.next();
        }

        @Override
        public int size() {
            return size;
        }

        @Override
        public Iterator<RuleData> iterator() {
            return new MergedIterator(bucket, general);
        }
    }

    /**
     * Walks the bucket and the general list in rule list order.
     *
     * <p>Both lists are in rule list order but neither is a prefix of the other, so
     * they are merged by the position each rule had in the selector's rule list.
     */
    private static final class MergedIterator implements Iterator<RuleData> {

        private final List<Entry> bucket;

        private final List<Entry> general;

        private int bucketIndex;

        private int generalIndex;

        MergedIterator(final List<Entry> bucket, final List<Entry> general) {
            this.bucket = bucket;
            this.general = general;
        }

        @Override
        public boolean hasNext() {
            return bucketIndex < bucket.size() || generalIndex < general.size();
        }

        @Override
        public RuleData next() {
            if (!hasNext()) {
                throw new NoSuchElementException();
            }
            if (bucketIndex >= bucket.size()) {
                return general.get(generalIndex++).rule;
            }
            if (generalIndex >= general.size()) {
                return bucket.get(bucketIndex++).rule;
            }
            final Entry bucketEntry = bucket.get(bucketIndex);
            final Entry generalEntry = general.get(generalIndex);
            // Both lists are in rule list order, so the rule with the smaller
            // position comes first.
            if (bucketEntry.position < generalEntry.position) {
                bucketIndex++;
                return bucketEntry.rule;
            }
            generalIndex++;
            return generalEntry.rule;
        }
    }
}

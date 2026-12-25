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
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.MatchModeEnum;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.plugin.base.condition.data.ParameterDataFactory;
import org.springframework.web.server.ServerWebExchange;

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
 * An immutable index over one plugin's selectors that narrows the candidate set for a
 * request.
 *
 * <p>The index buckets the tenant-scoped selectors by the value of a single equality
 * condition on a header or query parameter, and keeps everything that cannot be
 * bucketed in a general list. A request reads the keying value once, takes that
 * bucket together with the general list, and the production matcher decides the winner
 * over that smaller set.
 *
 * <p>Only the candidate set changes. The conditions of a candidate are evaluated by
 * the production matcher, so a bucket narrows the search without deciding the outcome.
 *
 * <p>The index is immutable once built and is published as part of the configuration
 * snapshot it was built from, so a reader never observes a half-updated index.
 */
public final class SelectorIndex {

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
     * The selectors that no keying value can partition.
     */
    private final List<Entry> general;

    /**
     * The candidate view of each bucket, built once. The view of a bucket is
     * immutable, so the same instance can be handed to every request that carries
     * that bucket's value.
     */
    private final Map<String, List<SelectorData>> bucketViews;

    /**
     * The candidate view of the selectors that no keying value can partition. It is
     * also the view of a request whose keying value no selector configures.
     */
    private final List<SelectorData> generalView;

    /**
     * Whether the index can narrow the candidate set at all.
     */
    private final boolean partitionable;

    private SelectorIndex(final String paramType, final String paramName,
                          final List<Entry> general,
                          final Map<String, List<SelectorData>> bucketViews,
                          final List<SelectorData> generalView,
                          final boolean partitionable) {
        this.paramType = paramType;
        this.paramName = paramName;
        this.general = general;
        this.bucketViews = bucketViews;
        this.generalView = generalView;
        this.partitionable = partitionable;
    }

    /**
     * Build the index of a plugin's selectors.
     *
     * <p>The keying parameter is the header or query parameter whose equality
     * condition carries the most selectors. Only {@code CUSTOM_FLOW} selectors in
     * {@code AND} mode qualify, and a selector qualifies only when it carries exactly
     * one equality condition on one header or query parameter. Everything else stays
     * in the general list and is decided by the production matcher.
     *
     * @param selectors the plugin's selectors, in configuration order
     * @return the index
     */
    public static SelectorIndex build(final List<SelectorData> selectors) {
        final List<SelectorData> safeSelectors = Objects.isNull(selectors) ? List.of() : selectors;
        final String[] key = findKeyingParameter(safeSelectors);
        if (Objects.isNull(key)) {
            final List<Entry> general = new ArrayList<>(safeSelectors.size());
            for (int position = 0; position < safeSelectors.size(); position++) {
                general.add(new Entry(safeSelectors.get(position), position));
            }
            final List<Entry> frozenGeneral = List.copyOf(general);
            return new SelectorIndex(null, null, frozenGeneral, Map.of(),
                    new GeneralView(frozenGeneral), false);
        }
        final Map<String, List<Entry>> buckets = new LinkedHashMap<>();
        final List<Entry> general = new ArrayList<>();
        for (int position = 0; position < safeSelectors.size(); position++) {
            final SelectorData selector = safeSelectors.get(position);
            final String bucketKey = bucketKeyOf(selector, key[0], key[1]);
            if (Objects.isNull(bucketKey)) {
                general.add(new Entry(selector, position));
            } else {
                buckets.computeIfAbsent(bucketKey, ignored -> new ArrayList<>()).add(new Entry(selector, position));
            }
        }
        final Map<String, List<Entry>> frozen = new LinkedHashMap<>();
        buckets.forEach((bucketKey, value) -> frozen.put(bucketKey, List.copyOf(value)));
        final List<Entry> frozenGeneral = List.copyOf(general);
        // The view of a bucket is immutable: the bucket and the general list are
        // frozen above and never change afterwards. So the view is built once here
        // and the same instance serves every request that carries this bucket's
        // value, which is what keeps a request from allocating one.
        final Map<String, List<SelectorData>> views = new LinkedHashMap<>();
        frozen.forEach((bucketKey, value) -> views.put(bucketKey, new MergedView(value, frozenGeneral)));
        return new SelectorIndex(key[0], key[1], frozenGeneral,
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
     * The number of selectors that are not bucketed and are therefore evaluated for
     * every request.
     *
     * @return the unpartitioned selector count
     */
    public int unpartitionedCount() {
        return general.size();
    }

    /**
     * The candidates a request with the given keying value may match.
     *
     * <p>The returned list holds the bucket of that value and the general selectors,
     * in the configuration order they had in the plugin. It is a view, not a copy: the
     * matcher walks it without allocating a merged collection.
     *
     * <p>The view is built when the index is built and is immutable, so the same
     * instance is returned for every request that carries the same keying value. A
     * request therefore allocates nothing to obtain its candidates.
     *
     * <p>Only iteration is supported. The merged order is the configuration order,
     * which is the order of neither underlying list, so finding an element by index
     * would have to walk the merge.
     *
     * @param keyingValue the request's value for the keying parameter, untrimmed
     * @return the candidates, in configuration order
     */
    public List<SelectorData> candidates(final String keyingValue) {
        final List<SelectorData> view = bucketViews.get(keyingValue);
        if (Objects.isNull(view)) {
            return generalView;
        }
        return view;
    }

    /**
     * The keying value of a request, as the production judge would read it.
     *
     * <p>The value is not trimmed: {@code EqualsPredicateJudge} trims the configured
     * value only, so trimming the request value here would match tenants that the
     * unindexed path rejects.
     *
     * @param exchange the exchange
     * @return the request's value for the keying parameter, or {@code null} when the
     *         index is not partitionable
     */
    public String keyingValue(final ServerWebExchange exchange) {
        if (!partitionable) {
            return null;
        }
        return ParameterDataFactory.builderData(paramType, paramName, exchange);
    }

    private static String[] findKeyingParameter(final List<SelectorData> selectors) {
        // One pass over the list counts how many selectors each candidate parameter
        // carries. A second pass over the same list buckets them, so the whole build
        // costs two passes rather than one pass per selector.
        final Map<String, Integer> counts = new LinkedHashMap<>();
        for (SelectorData selector : selectors) {
            if (!isBucketable(selector)) {
                continue;
            }
            final ConditionData condition = singleKeyableCondition(selector);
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

    private static boolean isBucketable(final SelectorData selector) {
        if (!Objects.equals(selector.getType(), SelectorTypeEnum.CUSTOM_FLOW.getCode())) {
            return false;
        }
        // An OR-mode selector cannot be bucketed: any one of its conditions can carry
        // the match, so its conditions do not together identify one request attribute.
        if (!MatchModeEnum.match(selector.getMatchMode(), MatchModeEnum.AND)) {
            return false;
        }
        return CollectionUtils.isNotEmpty(selector.getConditionList());
    }

    /**
     * The one condition that can key a bucket, or {@code null} when the selector does
     * not carry exactly one.
     *
     * <p>A selector that constrains two different parameters with equality is not
     * bucketed in this version: which of the two should key the bucket is a decision
     * the maintainers have not taken yet, and guessing it here would route requests
     * differently from the unindexed path.
     */
    private static ConditionData singleKeyableCondition(final SelectorData selector) {
        ConditionData keying = null;
        for (ConditionData condition : selector.getConditionList()) {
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
     * The bucket a selector belongs to.
     *
     * <p>The key is the trimmed configured value, because that is the value
     * {@code EqualsPredicateJudge} compares against.
     */
    private static String bucketKeyOf(final SelectorData selector, final String paramType, final String paramName) {
        if (!isBucketable(selector)) {
            return null;
        }
        final ConditionData condition = singleKeyableCondition(selector);
        if (Objects.isNull(condition)
                || !Objects.equals(condition.getParamType(), paramType)
                || !Objects.equals(condition.getParamName(), paramName)) {
            return null;
        }
        final String paramValue = condition.getParamValue();
        if (Objects.isNull(paramValue) || paramValue.trim().isEmpty()) {
            // A condition without a usable configured value cannot key a bucket: the
            // judge would fail on the request that evaluates it, and the index must
            // not fail while the configuration is being published. A selector that is
            // not bucketed is decided by the production matcher as before.
            return null;
        }
        return paramValue.trim();
    }

    /**
     * A selector together with the configuration position it had.
     */
    private static final class Entry {

        private final SelectorData selector;

        private final int position;

        Entry(final SelectorData selector, final int position) {
            this.selector = selector;
            this.position = position;
        }
    }

    /**
     * The general selectors alone, in configuration order.
     */
    private static final class GeneralView extends AbstractList<SelectorData> {

        private final List<Entry> entries;

        GeneralView(final List<Entry> entries) {
            this.entries = entries;
        }

        @Override
        public SelectorData get(final int index) {
            return entries.get(index).selector;
        }

        @Override
        public int size() {
            return entries.size();
        }
    }

    /**
     * The bucket and the general selectors, in the configuration order they had.
     *
     * <p>The production matcher keeps the first candidate on an exact tie, so the
     * merged order must be the configuration order and not the bucket first.
     */
    private static final class MergedView extends AbstractList<SelectorData> {

        private final List<Entry> bucket;

        private final List<Entry> general;

        private final int size;

        MergedView(final List<Entry> bucket, final List<Entry> general) {
            this.bucket = bucket;
            this.general = general;
            this.size = bucket.size() + general.size();
        }

        @Override
        public SelectorData get(final int index) {
            if (index < 0 || index >= size) {
                throw new IndexOutOfBoundsException("Index: " + index + ", Size: " + size);
            }
            // The merged order is the configuration order, so the element at an index
            // is found by walking the merge rather than by indexing one of the lists.
            final Iterator<SelectorData> iterator = iterator();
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
        public Iterator<SelectorData> iterator() {
            return new MergedIterator(bucket, general);
        }
    }

    /**
     * Walks the bucket and the general list in configuration order.
     *
     * <p>Both lists are in configuration order but neither is a prefix of the other,
     * so they are merged by the position each selector had in the configuration.
     */
    private static final class MergedIterator implements Iterator<SelectorData> {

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
        public SelectorData next() {
            if (!hasNext()) {
                throw new NoSuchElementException();
            }
            if (bucketIndex >= bucket.size()) {
                return general.get(generalIndex++).selector;
            }
            if (generalIndex >= general.size()) {
                return bucket.get(bucketIndex++).selector;
            }
            final Entry bucketEntry = bucket.get(bucketIndex);
            final Entry generalEntry = general.get(generalIndex);
            // Both lists are in configuration order, so the selector with the smaller
            // configuration position comes first.
            if (bucketEntry.position < generalEntry.position) {
                bucketIndex++;
                return bucketEntry.selector;
            }
            generalIndex++;
            return generalEntry.selector;
        }
    }
}

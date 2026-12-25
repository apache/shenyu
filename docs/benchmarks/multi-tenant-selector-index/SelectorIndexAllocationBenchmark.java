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

package org.apache.shenyu.benchmark;

import org.apache.shenyu.common.dto.ConditionData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.plugin.base.cache.SelectorIndex;
import org.openjdk.jmh.annotations.Benchmark;
import org.openjdk.jmh.annotations.BenchmarkMode;
import org.openjdk.jmh.annotations.Fork;
import org.openjdk.jmh.annotations.Level;
import org.openjdk.jmh.annotations.Measurement;
import org.openjdk.jmh.annotations.Mode;
import org.openjdk.jmh.annotations.OutputTimeUnit;
import org.openjdk.jmh.annotations.Param;
import org.openjdk.jmh.annotations.Scope;
import org.openjdk.jmh.annotations.Setup;
import org.openjdk.jmh.annotations.State;
import org.openjdk.jmh.annotations.Warmup;
import org.openjdk.jmh.runner.Runner;
import org.openjdk.jmh.runner.options.OptionsBuilder;

import java.util.AbstractList;
import java.util.ArrayList;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.NoSuchElementException;
import java.util.Objects;
import java.util.concurrent.TimeUnit;

/**
 * The allocation cost of obtaining a request's candidates.
 *
 * <p>The candidate view of a bucket is immutable, so the index can build it once and
 * hand the same instance to every request that carries the same keying value. This
 * benchmark measures the two shapes side by side on the same configuration:
 *
 * <ul>
 *   <li>{@code legacyView} builds the view on every call, which is what the index
 *       did before the views were cached;</li>
 *   <li>{@code cachedView} obtains the view the index built, which is what it does
 *       now.</li>
 * </ul>
 *
 * <p>The cached side calls the production {@link SelectorIndex}, so it measures the
 * shipped code. The legacy side is a faithful copy of the view construction that
 * master had, because the production class no longer has that path and the two have
 * to be measured against each other. The copy is the view construction only: the
 * bucketing, the merge order and the iteration are the same code on both sides, so
 * the difference measured is the cost of building the view and nothing else.
 *
 * <p>Both sides walk the candidates the way the production matcher does, because a
 * request does not stop at obtaining them. The GC profiler reports the bytes
 * allocated per operation, which is the number that matters here: a request that
 * allocates nothing is a request that does not add to the young generation.
 */
@BenchmarkMode(Mode.AverageTime)
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@Fork(1)
@Warmup(iterations = 3, time = 1)
@Measurement(iterations = 5, time = 1)
@State(Scope.Benchmark)
public class SelectorIndexAllocationBenchmark {

    private static final String TENANT_HEADER = "X-Tenant";

    private static final String PATH = "/api/orders";

    /**
     * Where the candidate list is written so it escapes the benchmark method.
     *
     * <p>It is a static field rather than a {@code Blackhole} because the compiler
     * blackhole mode JMH enables is still able to see through a blackhole and
     * replace the allocation with a scalar. A field write cannot be optimized away,
     * so the allocation the request path actually makes is the one measured.
     */
    private static List<SelectorData> sink;

    /**
     * Number of tenant-scoped selectors.
     */
    @Param({"50", "500"})
    public int tenantCount;

    private SelectorIndex index;

    private LegacyIndex legacy;

    @Setup(Level.Trial)
    public void setUp() {
        final List<SelectorData> selectors = new ArrayList<>(tenantCount);
        for (int i = 0; i < tenantCount; i++) {
            selectors.add(tenantSelector("tenant-" + i, i));
        }
        index = SelectorIndex.build(selectors);
        legacy = new LegacyIndex(selectors);
    }

    /**
     * The candidate view, obtained from the index as it is now.
     *
     * @return the number of candidates walked
     */
    @Benchmark
    public int cachedView() {
        final List<SelectorData> candidates = index.candidates("tenant-0");
        // The candidate list is written to a static field so the view escapes the
        // method. A compiler that could still see the view escape would replace the
        // allocation with a scalar and report zero bytes, which is not what happens
        // on the request path: the matcher holds the candidate list while it walks
        // it.
        sink = candidates;
        return walk(candidates);
    }

    /**
     * The candidate view, built on every call.
     *
     * <p>This is the shape the index had before the views were cached: the merged
     * view is created per request and thrown away.
     *
     * @return the number of candidates walked
     */
    @Benchmark
    public int legacyView() {
        final List<SelectorData> candidates = legacy.candidates("tenant-0");
        sink = candidates;
        return walk(candidates);
    }

    private static int walk(final List<SelectorData> candidates) {
        int count = 0;
        for (SelectorData ignored : candidates) {
            count++;
        }
        return count;
    }

    private static SelectorData tenantSelector(final String tenant, final int sort) {
        final ConditionData header = new ConditionData();
        header.setParamType("header");
        header.setParamName(TENANT_HEADER);
        header.setOperator("=");
        header.setParamValue(tenant);
        final ConditionData path = new ConditionData();
        path.setParamType("uri");
        path.setParamName("/");
        path.setOperator("match");
        path.setParamValue(PATH);
        return SelectorData.builder()
                .id("tenant-" + tenant)
                .pluginName("allocation-benchmark")
                .enabled(true)
                .logged(false)
                .matchRestful(false)
                .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                .matchMode(0)
                .sort(sort)
                .conditionList(List.of(header, path))
                .build();
    }

    /**
     * The index as master had it: the buckets are frozen, but the merged view is
     * built on every call.
     *
     * <p>This is a copy of the view construction that was removed, kept here so the
     * two shapes can be measured against each other. It is not used by the gateway.
     */
    private static final class LegacyIndex {

        private final Map<String, List<Entry>> buckets;

        private final List<Entry> general;

        LegacyIndex(final List<SelectorData> selectors) {
            final Map<String, List<Entry>> mutable = new LinkedHashMap<>();
            final List<Entry> generalEntries = new ArrayList<>();
            for (int position = 0; position < selectors.size(); position++) {
                final SelectorData selector = selectors.get(position);
                final String bucketKey = bucketKeyOf(selector);
                if (Objects.isNull(bucketKey)) {
                    generalEntries.add(new Entry(selector, position));
                } else {
                    mutable.computeIfAbsent(bucketKey, ignored -> new ArrayList<>()).add(new Entry(selector, position));
                }
            }
            final Map<String, List<Entry>> frozen = new LinkedHashMap<>();
            mutable.forEach((bucketKey, value) -> frozen.put(bucketKey, List.copyOf(value)));
            this.buckets = frozen;
            this.general = List.copyOf(generalEntries);
        }

        List<SelectorData> candidates(final String keyingValue) {
            final List<Entry> bucket = buckets.get(keyingValue);
            if (Objects.isNull(bucket)) {
                return new GeneralView(general);
            }
            return new MergedView(bucket, general);
        }

        private static String bucketKeyOf(final SelectorData selector) {
            for (ConditionData condition : selector.getConditionList()) {
                if (Objects.nonNull(condition)
                        && "=".equals(condition.getOperator())
                        && "header".equals(condition.getParamType())
                        && TENANT_HEADER.equals(condition.getParamName())) {
                    return condition.getParamValue().trim();
                }
            }
            return null;
        }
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
            if (bucketEntry.position < generalEntry.position) {
                bucketIndex++;
                return bucketEntry.selector;
            }
            generalIndex++;
            return generalEntry.selector;
        }
    }

    /**
     * Run the benchmark.
     *
     * @param args the arguments
     * @throws Exception when the benchmark fails
     */
    public static void main(final String[] args) throws Exception {
        new Runner(new OptionsBuilder()
                .include(SelectorIndexAllocationBenchmark.class.getSimpleName())
                .result("target/jmh-result.json")
                .resultFormat(org.openjdk.jmh.results.format.ResultFormatType.JSON)
                .build()).run();
    }
}

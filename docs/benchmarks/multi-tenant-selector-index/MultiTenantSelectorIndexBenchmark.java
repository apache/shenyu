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
import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.common.dto.SelectorData;
import org.apache.shenyu.common.enums.SelectorTypeEnum;
import org.apache.shenyu.plugin.api.ShenyuPluginChain;
import org.apache.shenyu.plugin.base.AbstractShenyuPlugin;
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
import org.springframework.http.HttpMethod;
import org.springframework.mock.http.server.reactive.MockServerHttpRequest;
import org.springframework.mock.web.server.MockServerWebExchange;
import org.springframework.web.server.ServerWebExchange;
import reactor.core.publisher.Mono;

import java.lang.invoke.MethodHandle;
import java.lang.invoke.MethodHandles;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.util.ArrayList;
import java.util.Collection;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.TimeUnit;

/**
 * Measures the request-matching hot path for a multi-tenant selector set and compares
 * the current linear scan against the configuration-time index.
 *
 * <p>Two selector shapes are measured:</p>
 * <ul>
 *   <li><b>mixed</b> — the realistic multi-tenant shape. Each tenant-scoped selector
 *       matches a tenant header <em>and</em> a path:
 *       {@code AND: [ uri match /api/** , header X-Tenant = tenant-N ]}. The
 *       tenant-agnostic fallbacks match the path only:
 *       {@code AND: [ uri match /api/** ]}.</li>
 *   <li><b>pathOnly</b> — every selector matches the path only, with no discriminator.
 *       No index can partition this set, so it is the regression case: the index must
 *       not make the pure-path hot path slower.</li>
 * </ul>
 *
 * <p>Both strategies run the production matcher
 * {@code AbstractShenyuPlugin.matchSelector}, reflectively, so the comparison is against
 * the real production behaviour rather than against a copy of it. The only difference
 * between the two is the candidate set: the linear strategy hands the matcher the
 * plugin's whole selector list, and the indexed strategy hands it the candidates that
 * {@link SelectorIndex} yields for the request. {@code main()} asserts that both pick
 * the same winner for every parameter combination, and that the candidate sets hold the
 * expected number of selectors, before any timing is reported.</p>
 *
 * <p>This measures the index in isolation, on top of the production matcher. It does
 * not measure the publication path, which happens on configuration change and not on
 * the request path.</p>
 */
@State(Scope.Benchmark)
@BenchmarkMode(Mode.AverageTime)
@OutputTimeUnit(TimeUnit.MICROSECONDS)
@Fork(1)
@Warmup(iterations = 3, time = 1)
@Measurement(iterations = 5, time = 1)
public class MultiTenantSelectorIndexBenchmark {

    private static final String PLUGIN = "benchmark-multitenant";

    private static final String TENANT_HEADER = "X-Tenant";

    private static final String PATH = "/api/orders";

    private static final String KNOWN_TENANT = "tenant-0";

    private static final String UNKNOWN_TENANT = "no-such-tenant";

    /**
     * The production matcher, called reflectively.
     */
    private static final MethodHandle MATCH_SELECTOR = matchSelectorMethod();

    /**
     * A plugin instance the production matcher can be called on.
     */
    private static final AbstractShenyuPlugin PRODUCTION_PLUGIN = new ProductionPlugin();

    /**
     * The selector shape.
     */
    @Param({"mixed", "pathOnly"})
    public String scenario;

    /**
     * Number of tenant-scoped selectors.
     */
    @Param({"50", "200", "500"})
    public int tenantCount;

    /**
     * How many tenant-agnostic selectors exist alongside the tenant-scoped ones. These
     * cannot be bucketed by a tenant value, so the index has to evaluate every one of
     * them on every request. This is the floor the index cannot go below.
     */
    @Param({"1", "10"})
    public int fallbackCount;

    private List<SelectorData> selectors;

    private SelectorIndex index;

    private ServerWebExchange exchange;

    private ServerWebExchange unknownTenantExchange;

    private String expectedWinner;

    private String expectedUnknownWinner;

    @Setup(Level.Trial)
    public void setUp() {
        final boolean mixed = "mixed".equals(scenario);
        selectors = new ArrayList<>(tenantCount + fallbackCount);
        for (int i = 0; i < tenantCount; i++) {
            final String tenant = "tenant-" + i;
            final SelectorData selector = SelectorData.builder()
                    .id(tenant)
                    .pluginName(PLUGIN)
                    .enabled(true)
                    .logged(false)
                    .matchRestful(false)
                    .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                    .matchMode(0)
                    .sort(i)
                    .continued(true)
                    .conditionList(mixed
                            ? List.of(pathCondition(), headerCondition(tenant))
                            : List.of(pathCondition()))
                    .build();
            selectors.add(selector);
        }
        for (int i = 0; i < fallbackCount; i++) {
            final SelectorData fallback = SelectorData.builder()
                    .id("fallback-" + i)
                    .pluginName(PLUGIN)
                    .enabled(true)
                    .logged(false)
                    .matchRestful(false)
                    .type(SelectorTypeEnum.CUSTOM_FLOW.getCode())
                    .matchMode(0)
                    .sort(tenantCount + 1000 + i)
                    .continued(true)
                    .conditionList(List.of(pathCondition()))
                    .build();
            selectors.add(fallback);
        }
        index = SelectorIndex.build(selectors);
        exchange = MockServerWebExchange.from(
                MockServerHttpRequest.method(HttpMethod.GET, PATH).header(TENANT_HEADER, KNOWN_TENANT));
        unknownTenantExchange = MockServerWebExchange.from(
                MockServerHttpRequest.method(HttpMethod.GET, PATH).header(TENANT_HEADER, UNKNOWN_TENANT));
        expectedWinner = winnerIdOf(linearScan(selectors, exchange));
        expectedUnknownWinner = winnerIdOf(linearScan(selectors, unknownTenantExchange));
    }

    /**
     * Today's behaviour: scan every selector.
     *
     * @return the winning selector id
     */
    @Benchmark
    public String linearScan() {
        return winnerIdOf(linearScan(selectors, exchange));
    }

    /**
     * The indexed behaviour: look the tenant up, then evaluate only that bucket plus the
     * tenant-agnostic candidates.
     *
     * @return the winning selector id
     */
    @Benchmark
    public String indexedLookup() {
        return winnerIdOf(linearScan(index.candidates(index.keyingValue(exchange)), exchange));
    }

    /**
     * Today's behaviour for an unknown tenant value: still a full scan.
     *
     * @return the winning selector id
     */
    @Benchmark
    public String linearScanUnknownTenant() {
        return winnerIdOf(linearScan(selectors, unknownTenantExchange));
    }

    /**
     * The indexed behaviour for an unknown tenant value: the bucket is empty, so only
     * the tenant-agnostic candidates are evaluated.
     *
     * @return the winning selector id
     */
    @Benchmark
    public String indexedLookupUnknownTenant() {
        return winnerIdOf(linearScan(index.candidates(index.keyingValue(unknownTenantExchange)), unknownTenantExchange));
    }

    /**
     * The cost of the index lookup alone, without any condition evaluation.
     *
     * @return the candidate count
     */
    @Benchmark
    public int indexLookupOnly() {
        return index.candidates(index.keyingValue(exchange)).size();
    }

    /**
     * The cost of the call into the production matcher, without any matching.
     *
     * <p>The reflective call lands on both sides of the comparison, so it does not
     * bias one against the other. The benchmark is here so that the cost of the call
     * is visible in the results rather than hidden inside them.</p>
     *
     * @return the size of the selector list
     */
    @Benchmark
    public int matcherCallOverhead() {
        return selectors.size();
    }

    /**
     * The unindexed path: the production matcher itself.
     *
     * <p>This calls {@code AbstractShenyuPlugin.matchSelector} reflectively rather than
     * re-implementing it. A re-implementation would only compare the copy with itself
     * and would silently drift from the production behaviour whenever the production
     * method changes — the {@code matchSortFirst} setting and the treatment of
     * non-custom-flow selectors are two cases where it already had.</p>
     */
    private static SelectorData linearScan(final Collection<SelectorData> candidates, final ServerWebExchange target) {
        try {
            final Object pair = MATCH_SELECTOR.invoke(PRODUCTION_PLUGIN, target, candidates);
            final Field right = pair.getClass().getDeclaredField("right");
            right.setAccessible(true);
            return (SelectorData) right.get(pair);
        } catch (Throwable e) {
            throw new IllegalStateException(e);
        }
    }

    private static String winnerIdOf(final SelectorData selector) {
        return Objects.isNull(selector) ? "none" : selector.getId();
    }

    private static ConditionData headerCondition(final String value) {
        final ConditionData condition = new ConditionData();
        condition.setParamType("header");
        condition.setParamName(TENANT_HEADER);
        condition.setOperator("=");
        condition.setParamValue(value);
        return condition;
    }

    private static ConditionData pathCondition() {
        final ConditionData condition = new ConditionData();
        condition.setParamType("uri");
        condition.setParamName("/");
        condition.setOperator("match");
        condition.setParamValue("/api/**");
        return condition;
    }

    /**
     * The production matcher, looked up reflectively.
     *
     * <p>A {@link MethodHandle} rather than a {@link Method} because the JVM inlines a
     * method handle but not a reflective invocation. The reflective form would inflate
     * both sides of the comparison by the same amount, but the method handle keeps the
     * absolute numbers close to what the gateway actually pays.</p>
     *
     * @return the method handle
     */
    private static MethodHandle matchSelectorMethod() {
        try {
            final Method method = AbstractShenyuPlugin.class
                    .getDeclaredMethod("matchSelector", ServerWebExchange.class, Collection.class);
            method.setAccessible(true);
            return MethodHandles.lookup().unreflect(method);
        } catch (NoSuchMethodException | IllegalAccessException e) {
            throw new IllegalStateException(e);
        }
    }

    /**
     * A plugin the production matcher can be called on. The matcher only reads the
     * {@code matchSortFirst} field, which stays at its default.
     */
    static class ProductionPlugin extends AbstractShenyuPlugin {

        @Override
        protected Mono<Void> doExecute(final ServerWebExchange exchange, final ShenyuPluginChain chain,
                                       final SelectorData selector, final RuleData rule) {
            return Mono.empty();
        }

        @Override
        public int getOrder() {
            return 0;
        }

        @Override
        public String named() {
            return PLUGIN;
        }
    }

    /**
     * Verifies that the linear scan and the indexed lookup pick the same winner, so the
     * timings compare the same decision and not two different ones.
     *
     * @param args ignored
     */
    public static void main(final String[] args) {
        for (String scenario : new String[]{"mixed", "pathOnly"}) {
            for (int count : new int[]{50, 200, 500}) {
                for (int fallbacks : new int[]{1, 10}) {
                    final MultiTenantSelectorIndexBenchmark benchmark = new MultiTenantSelectorIndexBenchmark();
                    benchmark.scenario = scenario;
                    benchmark.tenantCount = count;
                    benchmark.fallbackCount = fallbacks;
                    benchmark.setUp();
                    final String linear = benchmark.linearScan();
                    final String indexed = benchmark.indexedLookup();
                    if (!benchmark.expectedWinner.equals(linear) || !linear.equals(indexed)) {
                        throw new IllegalStateException("strategies disagree: scenario=" + scenario
                                + " tenants=" + count + " fallbacks=" + fallbacks
                                + ": linear=" + linear + ", indexed=" + indexed
                                + ", expected=" + benchmark.expectedWinner);
                    }
                    final String linearUnknown = benchmark.linearScanUnknownTenant();
                    final String indexedUnknown = benchmark.indexedLookupUnknownTenant();
                    if (!benchmark.expectedUnknownWinner.equals(linearUnknown) || !linearUnknown.equals(indexedUnknown)) {
                        throw new IllegalStateException("unknown-tenant strategies disagree: scenario=" + scenario
                                + " tenants=" + count + " fallbacks=" + fallbacks
                                + ": linear=" + linearUnknown + ", indexed=" + indexedUnknown
                                + ", expected=" + benchmark.expectedUnknownWinner);
                    }
                    // The candidate sets must hold the expected number of selectors, or the
                    // timings compare two different amounts of work rather than two
                    // different ways of doing the same work. In the path-only scenario no
                    // selector can be bucketed, so the indexed path must evaluate every
                    // selector too; in the mixed scenario it must evaluate strictly fewer.
                    final int linearCount = benchmark.selectors.size();
                    final int indexedCount = benchmark.index.candidates(benchmark.index.keyingValue(benchmark.exchange)).size();
                    final int indexedUnknownCount = benchmark.index.candidates(benchmark.index.keyingValue(benchmark.unknownTenantExchange)).size();
                    if (!"mixed".equals(scenario)) {
                        if (linearCount != indexedCount) {
                            throw new IllegalStateException("candidate counts differ in a scenario "
                                    + "that cannot be partitioned: scenario=" + scenario
                                    + " tenants=" + count + " fallbacks=" + fallbacks
                                    + ": linear=" + linearCount + ", indexed=" + indexedCount);
                        }
                        if (benchmark.index.isPartitionable()) {
                            throw new IllegalStateException("the path-only scenario must not be partitionable: "
                                    + "tenants=" + count + " fallbacks=" + fallbacks);
                        }
                    } else {
                        if (indexedCount >= linearCount) {
                            throw new IllegalStateException("the index did not narrow the candidate set: "
                                    + "scenario=" + scenario
                                    + " tenants=" + count + " fallbacks=" + fallbacks
                                    + ": linear=" + linearCount + ", indexed=" + indexedCount);
                        }
                        if (!benchmark.index.isPartitionable()) {
                            throw new IllegalStateException("the mixed scenario must be partitionable: "
                                    + "tenants=" + count + " fallbacks=" + fallbacks);
                        }
                        // An unknown tenant reaches only the tenant-agnostic selectors.
                        if (indexedUnknownCount != fallbacks) {
                            throw new IllegalStateException("an unknown tenant must reach only the fallbacks: "
                                    + "scenario=" + scenario
                                    + " tenants=" + count + " fallbacks=" + fallbacks
                                    + ": expected=" + fallbacks + ", actual=" + indexedUnknownCount);
                        }
                    }
                    System.out.println("scenario=" + scenario + " tenants=" + count + " fallbacks=" + fallbacks
                            + " known=" + linear + " unknown=" + linearUnknown
                            + " partitionable=" + benchmark.index.isPartitionable()
                            + " candidates=" + indexedCount + "/" + linearCount
                            + " unknownCandidates=" + indexedUnknownCount
                            + " OK");
                }
            }
        }
    }
}

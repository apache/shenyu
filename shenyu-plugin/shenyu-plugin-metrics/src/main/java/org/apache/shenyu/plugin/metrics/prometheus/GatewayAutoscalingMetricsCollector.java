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

package org.apache.shenyu.plugin.metrics.prometheus;

import io.prometheus.client.Collector;
import io.prometheus.client.CounterMetricFamily;
import io.prometheus.client.GaugeMetricFamily;
import org.apache.shenyu.common.metrics.AiStreamRetirementMetrics;
import org.apache.shenyu.common.metrics.AiStreamRetirementMetrics.Snapshot;
import org.apache.shenyu.common.metrics.DivideStreamRetirementMetrics;
import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics.ThreadPoolSnapshot;
import org.apache.shenyu.common.metrics.HttpClientPoolAutoscalingMetrics;
import org.apache.shenyu.common.metrics.HttpClientPoolAutoscalingMetrics.Outcome;
import org.apache.shenyu.common.metrics.HttpClientPoolAutoscalingMetrics.PoolSnapshot;
import org.apache.shenyu.plugin.metrics.constant.LabelNames;

import java.util.ArrayList;
import java.util.Collection;
import java.util.Collections;
import java.util.List;

/**
 * On-scrape Prometheus collector for bounded gateway in-flight request,
 * active SSE/WebSocket stream, draining state, shared thread-pool,
 * and HTTP client connection-pool saturation metrics.
 */
public final class GatewayAutoscalingMetricsCollector extends Collector implements Collector.Describable {

    private static final List<String> PROTOCOL_LABELS = List.of("protocol");

    private static final List<String> POOL_LABELS = List.of("pool");

    private static final List<String> POOL_OUTCOME_LABELS = List.of("pool", "outcome");

    private static final String PROTOCOL_SSE = "sse";

    private static final String PROTOCOL_WEBSOCKET = "websocket";

    private static final double MILLIS_PER_SECOND = 1000.0;

    @Override
    public List<MetricFamilySamples> collect() {
        return buildSamples(GatewayRuntimeMetrics.threadPoolSnapshots(), HttpClientPoolAutoscalingMetrics.snapshots(), true);
    }

    @Override
    public List<MetricFamilySamples> describe() {
        return buildSamples(Collections.emptyList(), Collections.emptyList(), false);
    }

    private List<MetricFamilySamples> buildSamples(final Collection<ThreadPoolSnapshot> threadPools,
                                                   final Collection<PoolSnapshot> httpPools,
                                                   final boolean includeLiveValues) {
        List<MetricFamilySamples> families = new ArrayList<>();
        addCoreSamples(families, includeLiveValues);
        addRetirementSamples(families, includeLiveValues ? AiStreamRetirementMetrics.snapshots() : List.of());
        addDivideRetirementSamples(families, includeLiveValues ? DivideStreamRetirementMetrics.snapshots() : List.of());
        addThreadPoolSamples(families, threadPools);
        addHttpPoolSamples(families, httpPools);
        return families;
    }

    private void addCoreSamples(final List<MetricFamilySamples> families, final boolean includeLiveValues) {
        families.add(new GaugeMetricFamily(
                LabelNames.GATEWAY_REQUESTS_INFLIGHT,
                "Active gateway requests currently executing in ShenyuWebHandler",
                includeLiveValues ? GatewayRuntimeMetrics.getInFlightRequests() : 0.0));
        GaugeMetricFamily streams = new GaugeMetricFamily(
                LabelNames.GATEWAY_STREAMS_ACTIVE,
                "Active long-lived gateway streams by protocol",
                PROTOCOL_LABELS);
        if (includeLiveValues) {
            streams.addMetric(List.of(PROTOCOL_SSE), GatewayRuntimeMetrics.getActiveSseStreams());
            streams.addMetric(List.of(PROTOCOL_WEBSOCKET), GatewayRuntimeMetrics.getActiveWebSocketStreams());
        }
        families.add(streams);
        families.add(new GaugeMetricFamily(
                LabelNames.GATEWAY_DRAINING,
                "Whether the gateway instance is draining (1) or serving (0)",
                includeLiveValues && GatewayRuntimeMetrics.isDraining() ? 1.0 : 0.0));
    }

    private void addRetirementSamples(final List<MetricFamilySamples> families, final List<Snapshot> snapshots) {
        long retiring = snapshots.stream().mapToLong(Snapshot::retiring).sum();
        long remainingMillis = snapshots.stream().filter(snapshot -> snapshot.retiring() > 0)
                .mapToLong(Snapshot::remainingMillis).min().orElse(0L);
        families.add(new GaugeMetricFamily(LabelNames.AI_PROXY_STREAMS_RETIRING,
                "AI Proxy subscriptions retiring after configuration replacement", retiring));
        families.add(new GaugeMetricFamily(LabelNames.AI_PROXY_STREAM_RETIREMENT_GRACE_REMAINING_SECONDS,
                "Seconds until the first retiring AI Proxy subscription expires, zero when idle", remainingMillis / MILLIS_PER_SECOND));
    }

    private void addDivideRetirementSamples(final List<MetricFamilySamples> families,
                                            final List<DivideStreamRetirementMetrics.Snapshot> snapshots) {
        long retiring = snapshots.stream().mapToLong(DivideStreamRetirementMetrics.Snapshot::retiring).sum();
        long remainingMillis = snapshots.stream().filter(snapshot -> snapshot.retiring() > 0)
                .mapToLong(DivideStreamRetirementMetrics.Snapshot::remainingMillis).min().orElse(0L);
        families.add(new GaugeMetricFamily(LabelNames.DIVIDE_STREAMS_RETIRING,
                "Divide HTTP/SSE requests retiring after configuration replacement", retiring));
        families.add(new GaugeMetricFamily(LabelNames.DIVIDE_STREAM_RETIREMENT_GRACE_REMAINING_SECONDS,
                "Seconds until the first retiring Divide HTTP/SSE request expires, zero when idle", remainingMillis / MILLIS_PER_SECOND));
    }

    private void addThreadPoolSamples(final List<MetricFamilySamples> families,
                                      final Collection<ThreadPoolSnapshot> threadPools) {
        GaugeMetricFamily active = new GaugeMetricFamily(
                LabelNames.GATEWAY_THREADPOOL_ACTIVE_THREADS,
                "Active worker threads in the gateway data-plane thread pool",
                POOL_LABELS);
        GaugeMetricFamily max = new GaugeMetricFamily(
                LabelNames.GATEWAY_THREADPOOL_MAX_THREADS,
                "Configured maximum worker threads in the gateway data-plane thread pool",
                POOL_LABELS);
        GaugeMetricFamily queue = new GaugeMetricFamily(
                LabelNames.GATEWAY_THREADPOOL_QUEUE_SIZE,
                "Queued task backlog in the gateway data-plane thread pool",
                POOL_LABELS);
        CounterMetricFamily rejected = new CounterMetricFamily(
                LabelNames.GATEWAY_THREADPOOL_REJECTED_TOTAL,
                "Cumulative rejected executions in the gateway data-plane thread pool",
                POOL_LABELS);
        for (ThreadPoolSnapshot pool : threadPools) {
            List<String> labels = List.of(pool.poolName());
            active.addMetric(labels, pool.activeThreads());
            max.addMetric(labels, pool.maxThreads());
            queue.addMetric(labels, pool.queueSize());
            rejected.addMetric(labels, pool.rejectedTotal());
        }
        families.add(active);
        families.add(max);
        families.add(queue);
        families.add(rejected);
    }

    private void addHttpPoolSamples(final List<MetricFamilySamples> families,
                                    final Collection<PoolSnapshot> httpPools) {
        GaugeMetricFamily pending = new GaugeMetricFamily(
                LabelNames.HTTPCLIENT_POOL_PENDING_ACQUIRES,
                "Current pending HTTP client connection acquisitions",
                POOL_LABELS);
        GaugeMetricFamily maxConn = new GaugeMetricFamily(
                LabelNames.HTTPCLIENT_POOL_MAX_CONNECTIONS,
                "Configured maximum connections per HTTP client pool",
                POOL_LABELS);
        GaugeMetricFamily maxPending = new GaugeMetricFamily(
                LabelNames.HTTPCLIENT_POOL_MAX_PENDING_ACQUIRES,
                "Configured maximum pending connection acquisitions per HTTP client pool",
                POOL_LABELS);
        CounterMetricFamily acquire = new CounterMetricFamily(
                LabelNames.HTTPCLIENT_POOL_ACQUIRE_TOTAL,
                "Cumulative HTTP client connection acquisitions by pool and terminal outcome",
                POOL_OUTCOME_LABELS);
        for (PoolSnapshot pool : httpPools) {
            List<String> poolLabel = List.of(pool.poolName());
            pending.addMetric(poolLabel, pool.pendingAcquires());
            maxConn.addMetric(poolLabel, pool.maxConnections());
            maxPending.addMetric(poolLabel, pool.maxPendingAcquires());
            for (Outcome outcome : Outcome.values()) {
                acquire.addMetric(List.of(pool.poolName(), outcome.labelValue()), pool.outcomeCount(outcome));
            }
        }
        families.add(pending);
        families.add(maxConn);
        families.add(maxPending);
        families.add(acquire);
    }
}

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

package org.apache.shenyu.springboot.starter.plugin.httpclient;

import io.micrometer.core.instrument.Gauge;
import io.micrometer.core.instrument.Meter;
import io.micrometer.core.instrument.Metrics;
import io.micrometer.core.instrument.Timer;
import io.micrometer.core.instrument.config.MeterFilter;
import io.micrometer.core.instrument.simple.SimpleMeterRegistry;
import reactor.core.publisher.Mono;
import reactor.netty.Connection;

import java.util.Map;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * Observe acquisition termination without changing the delegate's scheduling, timeout or cancellation.
 * Existing Reactor Netty gauges remain registered by the underlying provider.
 */
final class HttpClientPoolMetrics {

    // Reactor Netty 1.1.20 built-in pending gauge names when ConnectionProvider.Builder#metrics(true) is enabled.
    private static final String PENDING_CONNECTIONS_METER = "reactor.netty.connection.provider.pending.connections";

    private static final String PENDING_STREAMS_METER = "reactor.netty.connection.provider.pending.streams";

    private static final String HTTP2_POOL_PREFIX = "http2.";

    private static final String TAG_NAME = "name";

    private final String name;

    private final Timer success;

    private final Timer timeout;

    private final Timer error;

    private final Timer cancelled;

    private final AtomicBoolean closed = new AtomicBoolean(false);

    HttpClientPoolMetrics(final String name) {
        this.name = name;
        PendingGaugeTracker.acquire();
        success = timer("success");
        timeout = timer("timeout");
        error = timer("error");
        cancelled = timer("cancelled");
    }

    Mono<? extends Connection> observe(final Mono<? extends Connection> acquisition) {
        return Mono.defer(() -> {
            long start = System.nanoTime();
            AtomicBoolean recorded = new AtomicBoolean();
            return acquisition
                    .doOnNext(connection -> record(success, start, recorded))
                    .doOnError(cause -> record(cause instanceof TimeoutException ? timeout : error, start, recorded))
                    .doOnCancel(() -> record(cancelled, start, recorded));
        });
    }

    long pendingAcquires() {
        return Math.round(PendingGaugeTracker.sumPending(name));
    }

    void close() {
        if (closed.compareAndSet(false, true)) {
            PendingGaugeTracker.release();
        }
    }

    private Timer timer(final String outcome) {
        return Timer.builder("shenyu.httpclient.pool.acquire")
                .description("Connection acquisition duration, including connection establishment when required")
                .tags("name", name, "outcome", outcome)
                .register(Metrics.globalRegistry);
    }

    private void record(final Timer timer, final long start, final AtomicBoolean recorded) {
        if (recorded.compareAndSet(false, true)) {
            timer.record(System.nanoTime() - start, TimeUnit.NANOSECONDS);
        }
    }

    /**
     * Reference-counted bridge attaching a filtered {@link SimpleMeterRegistry} to {@link Metrics#globalRegistry}
     * so ShenYu can read Reactor Netty's pending connection and HTTP/2 stream gauges separately by meter name
     * while removing the backing registry cleanly when all metered providers are disposed.
     */
    private static final class PendingGaugeTracker {

        private static final Map<String, Map<Meter.Id, Gauge>> PENDING_CONNECTIONS_BY_POOL = new ConcurrentHashMap<>();

        private static final Map<String, Map<Meter.Id, Gauge>> PENDING_STREAMS_BY_POOL = new ConcurrentHashMap<>();

        private static int activeUsers;

        private static SimpleMeterRegistry backingRegistry;

        private PendingGaugeTracker() {
        }

        private static synchronized void acquire() {
            if (activeUsers == 0) {
                SimpleMeterRegistry registry = new SimpleMeterRegistry();
                registry.config().meterFilter(MeterFilter.denyUnless(
                        id -> PENDING_CONNECTIONS_METER.equals(id.getName())
                                || PENDING_STREAMS_METER.equals(id.getName())));
                registry.config().onMeterAdded(PendingGaugeTracker::onMeterAdded);
                registry.config().onMeterRemoved(PendingGaugeTracker::onMeterRemoved);
                Metrics.addRegistry(registry);
                backingRegistry = registry;
            }
            activeUsers++;
        }

        private static synchronized void release() {
            if (activeUsers <= 0) {
                return;
            }
            activeUsers--;
            if (activeUsers == 0) {
                if (Objects.nonNull(backingRegistry)) {
                    Metrics.removeRegistry(backingRegistry);
                    backingRegistry.close();
                    backingRegistry = null;
                }
                PENDING_CONNECTIONS_BY_POOL.clear();
                PENDING_STREAMS_BY_POOL.clear();
            }
        }

        private static void onMeterAdded(final Meter meter) {
            if (!(meter instanceof Gauge gauge)) {
                return;
            }
            Map<String, Map<Meter.Id, Gauge>> target = targetMap(meter.getId().getName());
            String poolTag = meter.getId().getTag(TAG_NAME);
            if (Objects.isNull(target) || Objects.isNull(poolTag)) {
                return;
            }
            target.computeIfAbsent(poolTag, ignored -> new ConcurrentHashMap<>())
                    .put(meter.getId(), gauge);
        }

        private static void onMeterRemoved(final Meter meter) {
            Map<String, Map<Meter.Id, Gauge>> target = targetMap(meter.getId().getName());
            String poolTag = meter.getId().getTag(TAG_NAME);
            if (Objects.isNull(target) || Objects.isNull(poolTag)) {
                return;
            }
            target.computeIfPresent(poolTag, (ignored, gauges) -> {
                gauges.remove(meter.getId(), meter);
                return gauges.isEmpty() ? null : gauges;
            });
        }

        private static Map<String, Map<Meter.Id, Gauge>> targetMap(final String meterName) {
            if (PENDING_CONNECTIONS_METER.equals(meterName)) {
                return PENDING_CONNECTIONS_BY_POOL;
            }
            if (PENDING_STREAMS_METER.equals(meterName)) {
                return PENDING_STREAMS_BY_POOL;
            }
            return null;
        }

        private static double sumPending(final String poolName) {
            return sumTag(PENDING_CONNECTIONS_BY_POOL, poolName)
                    + sumTag(PENDING_STREAMS_BY_POOL, HTTP2_POOL_PREFIX + poolName);
        }

        private static double sumTag(final Map<String, Map<Meter.Id, Gauge>> source, final String poolTag) {
            Map<Meter.Id, Gauge> gauges = source.get(poolTag);
            if (Objects.isNull(gauges) || gauges.isEmpty()) {
                return 0.0;
            }
            double total = 0.0;
            for (Gauge gauge : gauges.values()) {
                double val = gauge.value();
                if (Double.isFinite(val) && val > 0.0) {
                    total += val;
                }
            }
            return total;
        }
    }
}

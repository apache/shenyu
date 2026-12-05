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

    private static final String PENDING_CONNECTIONS_METER = "reactor.netty.connection.provider.pending.connections";

    private static final String PENDING_STREAMS_METER = "reactor.netty.connection.provider.pending.streams";

    private static final String HTTP2_POOL_PREFIX = "http2.";

    private static final String TAG_NAME = "name";

    private final String name;

    private final Timer success;

    private final Timer timeout;

    private final Timer error;

    private final Timer cancelled;

    HttpClientPoolMetrics(final String name) {
        this.name = name;
        PendingGaugeTracker.ensureRegistered();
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
        return Math.round(PendingGaugeTracker.INSTANCE.sumPending(name));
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

    private static final class PendingGaugeTracker {

        private static final PendingGaugeTracker INSTANCE = new PendingGaugeTracker();

        private final Map<String, Map<Meter.Id, Gauge>> byPoolName = new ConcurrentHashMap<>();

        private PendingGaugeTracker() {
            SimpleMeterRegistry backing = new SimpleMeterRegistry();
            backing.config().meterFilter(MeterFilter.denyUnless(
                    id -> PENDING_CONNECTIONS_METER.equals(id.getName())
                            || PENDING_STREAMS_METER.equals(id.getName())));
            backing.config().onMeterAdded(this::onMeterAdded);
            backing.config().onMeterRemoved(this::onMeterRemoved);
            Metrics.addRegistry(backing);
        }

        private static void ensureRegistered() {
            // Triggers static holder initialization once when pool.metrics=true is active.
        }

        private void onMeterAdded(final Meter meter) {
            if (!(meter instanceof Gauge gauge)) {
                return;
            }
            String poolTag = meter.getId().getTag(TAG_NAME);
            if (Objects.isNull(poolTag)) {
                return;
            }
            byPoolName.computeIfAbsent(poolTag, ignored -> new ConcurrentHashMap<>())
                    .put(meter.getId(), gauge);
        }

        private void onMeterRemoved(final Meter meter) {
            String poolTag = meter.getId().getTag(TAG_NAME);
            if (Objects.isNull(poolTag)) {
                return;
            }
            byPoolName.computeIfPresent(poolTag, (ignored, gauges) -> {
                gauges.remove(meter.getId(), meter);
                return gauges.isEmpty() ? null : gauges;
            });
        }

        private double sumPending(final String poolName) {
            return sumTag(poolName) + sumTag(HTTP2_POOL_PREFIX + poolName);
        }

        private double sumTag(final String poolTag) {
            Map<Meter.Id, Gauge> gauges = byPoolName.get(poolTag);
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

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

package org.apache.shenyu.loadbalancer.cache;

import org.apache.shenyu.common.concurrent.ShenyuThreadFactory;
import org.apache.shenyu.common.dto.convert.rule.impl.ReadinessProbePolicy;
import org.apache.shenyu.loadbalancer.entity.Upstream;
import org.apache.shenyu.loadbalancer.entity.UpstreamIdentity;

import java.net.InetSocketAddress;
import java.util.ArrayList;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.Executors;
import java.util.concurrent.RejectedExecutionException;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.SynchronousQueue;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.function.LongSupplier;
import java.util.stream.Stream;

/** Per-gateway required readiness, independent of registration lease and passive circuit breaking. */
final class RegisteredReadiness implements AutoCloseable {

    private static final int GLOBAL_CONCURRENCY = 8;

    private final LongSupplier millis;

    private volatile Map<String, Selector> selectors = Map.of();

    private String namespace;

    private ScheduledExecutorService timer;

    private ThreadPoolExecutor workers;

    private int cursor;

    RegisteredReadiness() {
        this(() -> TimeUnit.NANOSECONDS.toMillis(System.nanoTime()));
    }

    RegisteredReadiness(final LongSupplier millis) {
        this.millis = millis;
    }

    synchronized void configure(final String namespaceId, final Map<String, ReadinessProbePolicy> policies) {
        Map<String, Selector> next = new LinkedHashMap<>();
        policies.forEach((id, policy) -> {
            Selector old = selectors.get(id);
            boolean retain = Objects.equals(namespace, namespaceId) && Objects.nonNull(old) && old.policy.equals(policy);
            next.put(id, retain ? old : new Selector(policy));
        });
        selectors.forEach((id, old) -> {
            if (next.get(id) != old) {
                old.replace(Map.of());
            }
        });
        namespace = namespaceId;
        selectors = Collections.unmodifiableMap(next);
        if (next.isEmpty()) {
            stopWorkers();
        } else if (Objects.isNull(timer)) {
            workers = new ThreadPoolExecutor(0, GLOBAL_CONCURRENCY, 1, TimeUnit.MINUTES, new SynchronousQueue<>(),
                    ShenyuThreadFactory.create("registered-readiness", true));
            timer = Executors.newSingleThreadScheduledExecutor(ShenyuThreadFactory.create("registered-readiness-timer", true));
            timer.scheduleWithFixedDelay(this::tick, ReadinessProbePolicy.SCHEDULER_TICK_MILLIS, ReadinessProbePolicy.SCHEDULER_TICK_MILLIS, TimeUnit.MILLISECONDS);
        }
    }

    synchronized void members(final String id, final Stream<Upstream> membership) {
        Selector selected = selectors.get(id);
        if (Objects.isNull(selected)) {
            return;
        }
        Map<InetSocketAddress, Upstream> matches = new HashMap<>();
        Set<InetSocketAddress> ambiguous = new HashSet<>();
        membership.forEach(up -> collect(selected.policy, up, matches, ambiguous));
        Map<UpstreamIdentity, ReadinessObservation> next = new LinkedHashMap<>();
        matches.forEach((address, up) -> {
            if (!ambiguous.contains(address)) {
                UpstreamIdentity identity = up.identity();
                ReadinessObservation old = selected.members.get(identity);
                next.put(identity, Objects.nonNull(old) && old.matchesSource(up) ? old : new ReadinessObservation(address, up.buildDomain(), selected.policy, up.getReadinessMembership()));
            }
        });
        selected.replace(next);
    }

    private void collect(final ReadinessProbePolicy policy, final Upstream up, final Map<InetSocketAddress, Upstream> matches,
                         final Set<InetSocketAddress> ambiguous) {
        try {
            InetSocketAddress address = ReadinessProbePolicy.address(up.getUrl());
            if (!policy.targets().contains(address)) {
                return;
            }
            Upstream previous = matches.putIfAbsent(address, up);
            boolean collision = Objects.nonNull(previous) && !sameMember(previous, up);
            if (collision || !matchesDeclaration(policy, up)) {
                ambiguous.add(address);
            }
        } catch (IllegalArgumentException ignored) {
            // A provider may advertise DNS names or other addresses outside this operator policy.
        }
    }

    private boolean sameMember(final Upstream left, final Upstream right) {
        return left.identity().equals(right.identity()) && Objects.equals(left.getReadinessMembership(), right.getReadinessMembership());
    }

    private boolean matchesDeclaration(final ReadinessProbePolicy policy, final Upstream up) {
        if (Objects.isNull(up.getReadinessMembership()) || Objects.isNull(namespace) || !up.isReady() || up.isDraining()) {
            return false;
        }
        String domain = up.buildDomain();
        boolean supported = domain.startsWith("http://") || "TCP".equals(policy.probe()) && domain.startsWith("https://");
        return supported && namespace.equals(up.getReadinessMembership().namespace())
                && policy.probe().equals(up.getMetadata().get(ReadinessProbePolicy.CAPABILITY));
    }

    List<Upstream> filter(final String id, final List<Upstream> candidates) {
        Selector selector = selectors.get(id);
        if (Objects.isNull(selector) || Objects.isNull(candidates)) {
            return candidates;
        }
        Map<UpstreamIdentity, ReadinessObservation> observed = selector.members;
        long now = millis.getAsLong();
        return candidates.stream().filter(up -> {
            ReadinessObservation observation = observed.get(up.identity());
            return Objects.nonNull(observation) && observation.admits(now);
        }).toList();
    }

    boolean allowsDomain(final String id, final String domain) {
        Selector selector = selectors.get(id);
        if (Objects.isNull(selector)) {
            return true;
        }
        long now = millis.getAsLong();
        return selector.members.values().stream().anyMatch(member -> member.matchesDomain(domain) && member.admits(now));
    }

    private synchronized void tick() {
        List<Selector> order = new ArrayList<>(selectors.values());
        if (order.isEmpty()) {
            return;
        }
        Collections.rotate(order, Math.floorMod(cursor++, order.size()));
        for (Selector selector : order) {
            long running = selector.members.values().stream().filter(ReadinessObservation::running).count();
            for (ReadinessObservation member : selector.members.values().stream().sorted(Comparator.comparingLong(ReadinessObservation::due)).toList()) {
                if (running >= selector.policy.concurrency()) {
                    break;
                }
                if (member.available(millis.getAsLong()) && submit(selector.policy, member)) {
                    running++;
                }
            }
        }
    }

    private boolean submit(final ReadinessProbePolicy policy, final ReadinessObservation member) {
        ReadinessCheck check = new ReadinessCheck();
        member.begin(check);
        try {
            workers.execute(() -> {
                boolean success = check.execute(member.address(), policy);
                synchronized (RegisteredReadiness.this) {
                    member.record(check, success, millis.getAsLong());
                }
            });
            return true;
        } catch (RejectedExecutionException full) {
            check.close();
            // No check ran. Keep any still-fresh evidence.
            member.discard(check);
            return false;
        }
    }

    private void stopWorkers() {
        if (Objects.nonNull(timer)) {
            timer.shutdownNow();
            workers.shutdownNow();
            timer = null;
            workers = null;
        }
    }

    @Override
    public synchronized void close() {
        configure(null, Map.of());
    }

    private static final class Selector {

        private final ReadinessProbePolicy policy;

        private volatile Map<UpstreamIdentity, ReadinessObservation> members = Map.of();

        private Selector(final ReadinessProbePolicy policy) {
            this.policy = policy;
        }

        private void replace(final Map<UpstreamIdentity, ReadinessObservation> updated) {
            members.forEach((id, member) -> {
                if (updated.get(id) != member) {
                    member.cancel();
                }
            });
            members = Collections.unmodifiableMap(updated);
        }
    }
}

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

import org.apache.shenyu.common.dto.convert.rule.impl.ReadinessProbePolicy;

import org.apache.shenyu.loadbalancer.entity.Upstream;

import java.net.InetSocketAddress;
import java.util.Objects;

/** One membership generation. Only the scheduler mutates counters, while request threads read the freshness deadline. */
final class ReadinessObservation {

    private final InetSocketAddress address;

    private final Upstream.ReadinessMembership source;

    private final String domain;

    private final ReadinessProbePolicy policy;

    private int successes;

    private int failures;

    private volatile long admittedUntil = Long.MIN_VALUE;

    private long lastSuccess = Long.MIN_VALUE;

    private long delay;

    private long nextCheck = Long.MIN_VALUE;

    private ReadinessCheck attempt;

    ReadinessObservation(final InetSocketAddress address, final String domain, final ReadinessProbePolicy policy, final Upstream.ReadinessMembership source) {
        this.address = address;
        this.source = source;
        this.domain = domain;
        this.policy = policy;
    }

    boolean admits(final long now) {
        return now < admittedUntil;
    }

    boolean matchesSource(final Upstream up) {
        return Objects.equals(source, up.getReadinessMembership());
    }

    boolean matchesDomain(final String requested) {
        return domain.equals(requested);
    }

    boolean available(final long now) {
        return Objects.isNull(attempt) && now >= nextCheck;
    }

    long due() {
        return nextCheck;
    }

    boolean running() {
        return Objects.nonNull(attempt);
    }

    InetSocketAddress address() {
        return address;
    }

    void begin(final ReadinessCheck check) {
        attempt = check;
    }

    void discard(final ReadinessCheck check) {
        if (attempt == check) {
            attempt = null;
        }
    }

    void cancel() {
        if (Objects.nonNull(attempt)) {
            attempt.close();
        }
        admittedUntil = Long.MIN_VALUE;
        attempt = null;
    }

    void record(final ReadinessCheck check, final boolean success, final long now) {
        if (attempt != check) {
            return;
        }
        attempt = null;
        if (success) {
            final boolean previouslyAdmitted = admits(now);
            if (lastSuccess != Long.MIN_VALUE && now - lastSuccess >= policy.freshnessMillis()) {
                successes = 0;
            }
            successes = Math.min(successes + 1, policy.successThreshold());
            failures = 0;
            lastSuccess = now;
            if (previouslyAdmitted || successes >= policy.successThreshold()) {
                admittedUntil = now + policy.freshnessMillis();
            }
            delay = policy.intervalMillis();
        } else {
            successes = 0;
            delay = failures == 0 ? policy.intervalMillis() : Math.min(policy.maxBackoffMillis(), delay * 2);
            failures = Math.min(failures + 1, policy.failureThreshold());
            if (failures >= policy.failureThreshold()) {
                admittedUntil = Long.MIN_VALUE;
            }
        }
        nextCheck = now + delay;
    }
}

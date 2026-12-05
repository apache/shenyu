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

package org.apache.shenyu.plugin.base.concurrency;

import java.util.concurrent.atomic.AtomicBoolean;

/**
 * Single-attempt concurrency permit owning exact-once sampling and exact-once release semantics.
 *
 * <p>Holds a direct reference to its originating {@link AdaptiveConcurrencyLimiter} so rule updates
 * or removals never strand in-flight permits.</p>
 */
public final class AdaptiveConcurrencyPermit {

    private final AdaptiveConcurrencyLimiter limiter;

    private final long acquiredNanos;

    private final int admittedInFlight;

    private final long admittedProbeEpoch;

    private final boolean enforced;

    private final AtomicBoolean sampled = new AtomicBoolean(false);

    private final AtomicBoolean released = new AtomicBoolean(false);

    AdaptiveConcurrencyPermit(final AdaptiveConcurrencyLimiter limiter,
                              final long acquiredNanos,
                              final int admittedInFlight,
                              final long admittedProbeEpoch,
                              final boolean enforced) {
        this.limiter = limiter;
        this.acquiredNanos = acquiredNanos;
        this.admittedInFlight = admittedInFlight;
        this.admittedProbeEpoch = admittedProbeEpoch;
        this.enforced = enforced;
    }

    /**
     * Commit a healthy upstream response sample.
     */
    public void recordSuccess() {
        if (sampled.compareAndSet(false, true)) {
            long elapsed = Math.max(1L, limiter.nanoTime() - acquiredNanos);
            limiter.recordSuccess(elapsed, admittedInFlight, admittedProbeEpoch, enforced);
        }
    }

    /**
     * Record an upstream overload/error/timeout drop sample.
     */
    public void recordDrop() {
        if (sampled.compareAndSet(false, true)) {
            limiter.recordDrop(admittedInFlight, admittedProbeEpoch, enforced);
        }
    }

    /**
     * Mark this attempt as excluded from latency feedback (4xx client error, cancel, streaming, or local error).
     */
    public void ignoreSample() {
        sampled.set(true);
    }

    /**
     * Release the permit back to its originating limiter exactly once.
     */
    public void release() {
        if (released.compareAndSet(false, true)) {
            limiter.releasePermit();
        }
    }

    /**
     * Whether this permit has already been released.
     *
     * @return true when released
     */
    public boolean isReleased() {
        return released.get();
    }
}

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
 * or removals never strand in-flight permits. Upstream TTFB is captured when response headers arrive
 * and committed only when the upstream body completes cleanly; mid-body upstream errors instead
 * record a drop, while cancellations discard the pending sample.</p>
 */
public final class AdaptiveConcurrencyPermit {

    /**
     * Exchange attribute holding the currently active attempt permit.
     */
    public static final String ATTRIBUTE = AdaptiveConcurrencyPermit.class.getName();

    /**
     * Exchange attribute holding the matched rule's concurrency binding.
     */
    public static final String BINDING_ATTRIBUTE = AdaptiveConcurrencyPermit.class.getName() + ".binding";

    /**
     * Exchange attribute set to {@link Boolean#TRUE} when an attempt is locally rejected.
     */
    public static final String REJECTED_ATTRIBUTE = AdaptiveConcurrencyPermit.class.getName() + ".rejected";

    private final AdaptiveConcurrencyLimiter limiter;

    private final AtomicBoolean transportMarked = new AtomicBoolean(false);

    private final AtomicBoolean sampled = new AtomicBoolean(false);

    private final AtomicBoolean released = new AtomicBoolean(false);

    private final AtomicBoolean bodyOwned = new AtomicBoolean(false);

    private volatile long transportStartNanos;

    private volatile long capturedTtfbNanos = -1L;

    AdaptiveConcurrencyPermit(final AdaptiveConcurrencyLimiter limiter, final long acquiredNanos) {
        this.limiter = limiter;
        this.transportStartNanos = acquiredNanos;
    }

    /**
     * Mark the moment upstream transmission starts (after local connection-pool acquisition),
     * excluding local pool queue wait from the upstream latency sample.
     */
    public void markTransportStart() {
        if (transportMarked.compareAndSet(false, true)) {
            this.transportStartNanos = limiter.nanoTime();
        }
    }

    /**
     * Capture the pure upstream TTFB when healthy response headers arrive, deferring commit until
     * body completion so subsequent upstream body failures can still record a drop.
     */
    public void captureHeaderSuccess() {
        if (capturedTtfbNanos < 0L) {
            capturedTtfbNanos = Math.max(1L, limiter.nanoTime() - transportStartNanos);
        }
    }

    /**
     * Commit a healthy upstream response sample immediately (used by direct callers or on clean completion).
     */
    public void recordSuccess() {
        if (sampled.compareAndSet(false, true)) {
            long elapsed = capturedTtfbNanos > 0L
                    ? capturedTtfbNanos
                    : Math.max(1L, limiter.nanoTime() - transportStartNanos);
            limiter.recordSuccess(elapsed);
        }
    }

    /**
     * Commit the previously captured TTFB sample (if any) and release the permit on clean body completion.
     */
    public void completeBody() {
        if (capturedTtfbNanos > 0L) {
            recordSuccess();
        }
        release();
    }

    /**
     * Record a drop and release the permit when the upstream body fails mid-stream.
     */
    public void failBody() {
        recordDrop();
        release();
    }

    /**
     * Discard any pending sample and release the permit when the response body is cancelled.
     */
    public void cancelBody() {
        ignoreSample();
        release();
    }

    /**
     * Record an upstream overload/error/timeout drop sample.
     */
    public void recordDrop() {
        if (sampled.compareAndSet(false, true)) {
            limiter.recordDrop();
        }
    }

    /**
     * Mark this attempt as excluded from latency feedback (4xx client error, cancel, streaming, or local error).
     */
    public void ignoreSample() {
        sampled.set(true);
    }

    /**
     * Transfer release responsibility to an owned response body publisher so pre-body cancellation
     * drains do not prematurely release the permit before upstream transport finishes.
     *
     * @return true if this caller claimed body ownership
     */
    public boolean claimBodyOwnership() {
        return bodyOwned.compareAndSet(false, true);
    }

    /**
     * Whether a response body publisher owns release of this permit.
     *
     * @return true when body ownership was claimed
     */
    public boolean isBodyOwned() {
        return bodyOwned.get();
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

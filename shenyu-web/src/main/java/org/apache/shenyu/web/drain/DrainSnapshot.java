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

package org.apache.shenyu.web.drain;

/**
 * Immutable point-in-time snapshot of gateway drain accounting.
 */
public final class DrainSnapshot {

    private final DrainState state;

    private final DrainOutcome outcome;

    private final boolean overdue;

    private final long requested;

    private final long active;

    private final long expired;

    private final long completed;

    private final long rejected;

    /**
     * Create a drain snapshot.
     *
     * @param state     current drain state
     * @param outcome   terminal outcome when drained, or {@code null} otherwise
     * @param overdue   whether the deadline elapsed while work was still active
     * @param requested in-flight count captured atomically when the gate closed
     * @param active    currently active admitted requests
     * @param expired   released requests terminated by deadline expiry
     * @param completed released requests that finished without expiry
     * @param rejected  requests rejected after gate closure
     */
    public DrainSnapshot(final DrainState state,
                         final DrainOutcome outcome,
                         final boolean overdue,
                         final long requested,
                         final long active,
                         final long expired,
                         final long completed,
                         final long rejected) {
        this.state = state;
        this.outcome = outcome;
        this.overdue = overdue;
        this.requested = requested;
        this.active = active;
        this.expired = expired;
        this.completed = completed;
        this.rejected = rejected;
    }

    /**
     * Get the drain state.
     *
     * @return current state
     */
    public DrainState getState() {
        return state;
    }

    /**
     * Get the terminal drain outcome.
     *
     * @return outcome when drained, or {@code null} while serving or draining
     */
    public DrainOutcome getOutcome() {
        return outcome;
    }

    /**
     * Return whether the drain deadline fired with work still active.
     *
     * @return {@code true} when overdue
     */
    public boolean isOverdue() {
        return overdue;
    }

    /**
     * Get the in-flight count captured when the admission gate closed.
     *
     * @return requested drain count
     */
    public long getRequested() {
        return requested;
    }

    /**
     * Get the currently active admitted request count.
     *
     * @return active count
     */
    public long getActive() {
        return active;
    }

    /**
     * Get the number of released requests terminated by deadline expiry.
     *
     * @return expired count
     */
    public long getExpired() {
        return expired;
    }

    /**
     * Get the number of released requests that finished without deadline expiry.
     *
     * @return completed count
     */
    public long getCompleted() {
        return completed;
    }

    /**
     * Get the number of requests rejected after the admission gate closed.
     *
     * @return rejected count
     */
    public long getRejected() {
        return rejected;
    }
}

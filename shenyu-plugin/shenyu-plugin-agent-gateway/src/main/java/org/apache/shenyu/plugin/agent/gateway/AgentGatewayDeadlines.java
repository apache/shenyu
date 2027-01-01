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

package org.apache.shenyu.plugin.agent.gateway;

import java.time.Duration;
import java.time.Instant;
import java.util.Objects;

/**
 * Shared deadline-to-duration conversion bounded to timer-safe nanosecond durations.
 */
public final class AgentGatewayDeadlines {

    /**
     * Maximum positive duration whose nanosecond representation fits in a signed {@code long}.
     */
    public static final Duration MAX_TIMER_DURATION = Duration.ofNanos(Long.MAX_VALUE);

    private AgentGatewayDeadlines() {
    }

    /**
     * Compute the remaining duration until {@code deadline}, clamped above at {@link #MAX_TIMER_DURATION}.
     * Non-positive durations are preserved so callers can reject already-expired deadlines directly.
     *
     * @param deadline absolute request deadline
     * @return remaining duration whose positive values are safe for {@link Duration#toNanos()},
     *         {@link Duration#toMillis()}, and {@code HttpClient} request timeout calculations;
     *         non-positive values are preserved for immediate expiry rejection
     */
    public static Duration remainingTimerDuration(final Instant deadline) {
        return clampTimerDuration(Duration.between(Instant.now(), Objects.requireNonNull(deadline, "deadline")));
    }

    /**
     * Clamp a duration above at {@link #MAX_TIMER_DURATION} while preserving negative and zero values.
     *
     * @param remaining remaining duration
     * @return {@code remaining} when within timer bounds, otherwise {@link #MAX_TIMER_DURATION}
     */
    public static Duration clampTimerDuration(final Duration remaining) {
        Objects.requireNonNull(remaining, "remaining");
        return remaining.compareTo(MAX_TIMER_DURATION) > 0 ? MAX_TIMER_DURATION : remaining;
    }
}

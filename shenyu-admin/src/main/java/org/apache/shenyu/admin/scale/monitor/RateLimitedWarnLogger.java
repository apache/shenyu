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

package org.apache.shenyu.admin.scale.monitor;

import org.slf4j.Logger;

import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Shared key-scoped rate-limited {@code WARN} logger for Kubernetes scaling telemetry and discovery guards.
 */
public final class RateLimitedWarnLogger {

    public static final Duration DEFAULT_WARN_INTERVAL = Duration.ofMinutes(5);

    private final Logger log;

    private final Clock clock;

    private final Duration warnInterval;

    private final ConcurrentHashMap<String, Instant> lastWarnedAt = new ConcurrentHashMap<>();

    public RateLimitedWarnLogger(final Logger log, final Clock clock, final Duration warnInterval) {
        this.log = Objects.requireNonNull(log, "log must not be null");
        this.clock = Objects.nonNull(clock) ? clock : Clock.systemUTC();
        this.warnInterval = Objects.nonNull(warnInterval) && !warnInterval.isNegative() && !warnInterval.isZero()
                ? warnInterval
                : DEFAULT_WARN_INTERVAL;
    }

    /**
     * Emit a {@code WARN} log at most once per configured interval for the supplied state key.
     *
     * @param key suppression bucket key
     * @param format SLF4J message pattern
     * @param args pattern arguments
     */
    public void warn(final String key, final String format, final Object... args) {
        Instant now = clock.instant();
        boolean[] logNow = new boolean[1];
        lastWarnedAt.compute(key, (ignored, prev) -> {
            if (Objects.isNull(prev) || Duration.between(prev, now).compareTo(warnInterval) >= 0) {
                logNow[0] = true;
                return now;
            }
            return prev;
        });
        if (logNow[0]) {
            log.warn(format, args);
        }
    }

    /**
     * Clear suppression state for {@code key} after the fault condition recovers.
     *
     * @param key suppression bucket key
     */
    public void clear(final String key) {
        lastWarnedAt.remove(key);
    }
}

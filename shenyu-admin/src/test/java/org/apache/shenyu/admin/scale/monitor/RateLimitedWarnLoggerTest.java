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

import org.junit.jupiter.api.Test;
import org.slf4j.Logger;

import java.time.Clock;
import java.time.Duration;
import java.time.Instant;

import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Tests {@link RateLimitedWarnLogger} interval suppression and key clearing.
 */
public final class RateLimitedWarnLoggerTest {

    @Test
    public void testWarnSuppressesWithinIntervalAndResetsAfterClear() {
        final Logger log = mock(Logger.class);
        final Clock clock = mock(Clock.class);
        final Instant[] now = {Instant.parse("2026-01-15T12:00:00Z")};
        when(clock.instant()).thenAnswer(inv -> now[0]);
        final RateLimitedWarnLogger warnLogger = new RateLimitedWarnLogger(log, clock, Duration.ofMinutes(5));

        warnLogger.warn("k1", "msg {}", "a");
        now[0] = now[0].plusSeconds(120);
        warnLogger.warn("k1", "msg {}", "b");
        verify(log, times(1)).warn("msg {}", new Object[]{"a"});

        now[0] = now[0].plusSeconds(180);
        warnLogger.warn("k1", "msg {}", "c");
        verify(log, times(1)).warn("msg {}", new Object[]{"c"});

        warnLogger.clear("k1");
        warnLogger.warn("k1", "msg {}", "d");
        verify(log, times(1)).warn("msg {}", new Object[]{"d"});

        final RateLimitedWarnLogger hugeIntervalLogger = new RateLimitedWarnLogger(log, clock, Duration.ofSeconds(Long.MAX_VALUE));
        hugeIntervalLogger.warn("huge", "msg {}", "e");
        now[0] = now[0].plusSeconds(10);
        hugeIntervalLogger.warn("huge", "msg {}", "f");
        verify(log, times(1)).warn("msg {}", new Object[]{"e"});
    }
}

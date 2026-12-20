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

import org.apache.shenyu.admin.scale.collector.provider.MetricData;
import org.apache.shenyu.admin.scale.config.ScaleProperties;
import org.junit.jupiter.api.Test;
import org.slf4j.Logger;

import java.time.Instant;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
import static org.mockito.Mockito.verify;

/**
 * Tests {@link MetricSampleGuards} staleness, future-skew, warning, and null-safety checks.
 */
public final class MetricSampleGuardsTest {

    @Test
    public void testFutureSkewStalenessWarningAndNullSafety() {
        final Instant now = Instant.parse("2026-01-15T12:00:00Z");
        final ScaleProperties scaleProperties = new ScaleProperties();
        scaleProperties.setMaxMetricStalenessMs(60_000L);

        assertTrue(MetricSampleGuards.isDegraded(null, now, scaleProperties));
        assertFalse(MetricSampleGuards.isFutureSkewed(null, now));
        assertFalse(MetricSampleGuards.isTooOld(null, now, scaleProperties));

        final MetricData noTimestamp = new MetricData("m", 0.0D, null, false);
        assertFalse(MetricSampleGuards.isFutureSkewed(noTimestamp, now));
        assertFalse(MetricSampleGuards.isTooOld(noTimestamp, now, scaleProperties));
        assertFalse(MetricSampleGuards.isDegraded(noTimestamp, now, scaleProperties));

        final MetricData fresh = new MetricData("m", 0.0D, now.minusSeconds(60), false);
        assertFalse(MetricSampleGuards.isFutureSkewed(fresh, now));
        assertFalse(MetricSampleGuards.isTooOld(fresh, now, scaleProperties));
        assertFalse(MetricSampleGuards.isDegraded(fresh, now, scaleProperties));

        final MetricData stale = new MetricData("m", 0.0D, now.minusSeconds(61), false);
        assertTrue(MetricSampleGuards.isTooOld(stale, now, scaleProperties));
        assertTrue(MetricSampleGuards.isDegraded(stale, now, scaleProperties));

        final MetricData futureOk = new MetricData("m", 0.0D, now.plusSeconds(60), false);
        assertFalse(MetricSampleGuards.isFutureSkewed(futureOk, now));
        assertFalse(MetricSampleGuards.isDegraded(futureOk, now, scaleProperties));

        final MetricData futureSkewed = new MetricData("m", 0.0D, now.plusSeconds(61), false);
        assertTrue(MetricSampleGuards.isFutureSkewed(futureSkewed, now));
        assertTrue(MetricSampleGuards.isDegraded(futureSkewed, now, scaleProperties));

        final MetricData warned = new MetricData("m", 0.0D, now, true);
        assertTrue(MetricSampleGuards.isDegraded(warned, now, scaleProperties));

        scaleProperties.setMaxMetricStalenessMs(0L);
        assertFalse(MetricSampleGuards.isTooOld(stale, now, scaleProperties));
        assertTrue(MetricSampleGuards.isDegraded(futureSkewed, now, scaleProperties));
        assertTrue(MetricSampleGuards.isDegraded(warned, now, scaleProperties));

        final Logger log = mock(Logger.class);
        MetricSampleGuards.warnIfFutureSkewed(null, futureSkewed, now);
        MetricSampleGuards.warnIfFutureSkewed(log, null, now);
        MetricSampleGuards.warnIfFutureSkewed(log, fresh, now);
        verify(log, never()).warn(anyString(), any(), any(), any(), any());
        MetricSampleGuards.warnIfFutureSkewed(log, futureSkewed, now);
        verify(log).warn(anyString(), any(), any(), any(), any());
    }
}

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
import org.slf4j.Logger;

import java.time.Duration;
import java.time.Instant;
import java.util.Objects;

/**
 * Shared metric sample staleness, future-skew, and warning checks for dynamic scale-down guards.
 */
public final class MetricSampleGuards {

    public static final long MAX_FUTURE_SKEW_SECONDS = 60L;

    public static final long MAX_FUTURE_SKEW_MS = Duration.ofSeconds(MAX_FUTURE_SKEW_SECONDS).toMillis();

    private MetricSampleGuards() {
    }

    /**
     * Log a warning when a Prometheus sample timestamp leads Admin's local clock by more than {@link #MAX_FUTURE_SKEW_MS}.
     *
     * @param log target logger
     * @param data metric sample
     * @param now current Admin clock instant
     */
    public static void warnIfFutureSkewed(final Logger log, final MetricData data, final Instant now) {
        if (Objects.nonNull(log) && isFutureSkewed(data, now)) {
            log.warn("Metric {} sample time {} is more than {}ms ahead of Admin clock {};"
                            + " check clock sync between Admin and Prometheus",
                    data.metricName(), data.sampleTime(), MAX_FUTURE_SKEW_MS, now);
        }
    }

    /**
     * Determine whether a sample is degraded for scale-down (null, future-skewed, too old, or warned).
     *
     * @param data metric sample
     * @param now current Admin clock instant
     * @param scaleProperties scaling configuration
     * @return true when sample must veto dynamic scale-down
     */
    public static boolean isDegraded(final MetricData data, final Instant now, final ScaleProperties scaleProperties) {
        if (Objects.isNull(data)) {
            return true;
        }
        return isFutureSkewed(data, now) || isTooOld(data, now, scaleProperties) || data.hasWarnings();
    }

    /**
     * Check whether sample timestamp exceeds the future-skew tolerance window.
     *
     * @param data metric sample
     * @param now current Admin clock instant
     * @return true when sample timestamp is more than {@link #MAX_FUTURE_SKEW_MS} ahead of {@code now}
     */
    public static boolean isFutureSkewed(final MetricData data, final Instant now) {
        if (Objects.isNull(data) || Objects.isNull(data.sampleTime()) || Objects.isNull(now)) {
            return false;
        }
        return now.toEpochMilli() - data.sampleTime().toEpochMilli() < -MAX_FUTURE_SKEW_MS;
    }

    /**
     * Check whether sample age exceeds {@link ScaleProperties#getMaxMetricStalenessMs()}.
     *
     * @param data metric sample
     * @param now current Admin clock instant
     * @param scaleProperties scaling configuration
     * @return true when sample age exceeds the configured positive staleness limit
     */
    public static boolean isTooOld(final MetricData data, final Instant now, final ScaleProperties scaleProperties) {
        if (Objects.isNull(data) || Objects.isNull(data.sampleTime()) || Objects.isNull(now)) {
            return false;
        }
        if (Objects.isNull(scaleProperties) || scaleProperties.getMaxMetricStalenessMs() <= 0L) {
            return false;
        }
        return now.toEpochMilli() - data.sampleTime().toEpochMilli() > scaleProperties.getMaxMetricStalenessMs();
    }
}

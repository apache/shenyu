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

package org.apache.shenyu.admin.scale.collector.provider;

import java.time.Instant;
import java.util.Objects;

public record MetricData(String metricName, double value, Instant sampleTime, boolean hasWarnings) {

    /**
     * Convenience constructor without an explicit sample timestamp.
     *
     * @param metricName metric name
     * @param value metric value
     */
    public MetricData(final String metricName, final double value) {
        this(metricName, value, null, false);
    }

    /**
     * Convenience constructor without Prometheus warning flags.
     *
     * @param metricName metric name
     * @param value metric value
     * @param sampleTime sample timestamp
     */
    public MetricData(final String metricName, final double value, final Instant sampleTime) {
        this(metricName, value, sampleTime, false);
    }

    @Override
    public String toString() {
        return "MetricData{"
                + "metricName='" + metricName + '\''
                + ", value=" + value
                + ", sampleTime=" + sampleTime
                + ", hasWarnings=" + hasWarnings
                + '}';
    }

    @Override
    public boolean equals(final Object o) {
        if (this == o) {
            return true;
        }
        if (Objects.isNull(o) || getClass() != o.getClass()) {
            return false;
        }
        MetricData that = (MetricData) o;
        return Double.compare(value, that.value) == 0 && Objects.equals(metricName, that.metricName);
    }

    @Override
    public int hashCode() {
        return Objects.hash(metricName, value);
    }
}

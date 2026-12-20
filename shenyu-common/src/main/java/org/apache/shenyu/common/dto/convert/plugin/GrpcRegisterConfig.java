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

package org.apache.shenyu.common.dto.convert.plugin;

import java.io.Serializable;
import java.util.Objects;

/**
 * The type grpc register config.
 *
 * <p>The aggregate budgets are opt-in so existing deployments keep their historical unlimited
 * behavior. Deployments that expose untrusted streaming gRPC upstreams should configure both
 * {@code maxAggregatedResultCount} and {@code maxAggregatedResultBytes} explicitly.</p>
 */
public class GrpcRegisterConfig implements Serializable {

    private static final long serialVersionUID = -4496044027526152878L;

    private String threadpool;

    /**
     * Maximum number of aggregated response items retained by a single gRPC call
     * (including SERVER_STREAMING / BIDI_STREAMING). A value that is {@code null}
     * or not positive means unlimited, which preserves the historical behavior.
     */
    private Long maxAggregatedResultCount;

    /**
     * Maximum accumulated UTF-8 payload bytes retained by one gRPC call. The budget counts
     * trimmed JSON objects and blank response strings as retained. Transport message limits
     * apply separately, and decoded JSON objects and HTTP response encoding use additional memory.
     * A value that is {@code null} or not positive means unlimited.
     */
    private Long maxAggregatedResultBytes;

    private Long retirementGraceMillis;

    private Integer maxRetiredClientsPerSelector;

    /**
     * Get the graceful retirement interval in milliseconds.
     *
     * @return retirement grace interval
     */
    public Long getRetirementGraceMillis() {
        return retirementGraceMillis;
    }

    /**
     * Set the graceful retirement interval in milliseconds.
     *
     * @param retirementGraceMillis retirement grace interval
     */
    public void setRetirementGraceMillis(final Long retirementGraceMillis) {
        this.retirementGraceMillis = retirementGraceMillis;
    }

    /**
     * Get the number of retiring channels allowed per selector.
     *
     * @return retiring channel limit
     */
    public Integer getMaxRetiredClientsPerSelector() {
        return maxRetiredClientsPerSelector;
    }

    /**
     * Set the number of retiring channels allowed per selector.
     *
     * @param maxRetiredClientsPerSelector retiring channel limit
     */
    public void setMaxRetiredClientsPerSelector(final Integer maxRetiredClientsPerSelector) {
        this.maxRetiredClientsPerSelector = maxRetiredClientsPerSelector;
    }

    /**
     * get threadpool.
     *
     * @return threadpool
     */
    public String getThreadpool() {
        return threadpool;
    }

    /**
     * set threadpool.
     *
     * @param threadpool threadpool
     */
    public void setThreadpool(final String threadpool) {
        this.threadpool = threadpool;
    }

    /**
     * get maxAggregatedResultCount.
     *
     * @return maxAggregatedResultCount
     */
    public Long getMaxAggregatedResultCount() {
        return maxAggregatedResultCount;
    }

    /**
     * set maxAggregatedResultCount.
     *
     * @param maxAggregatedResultCount maxAggregatedResultCount
     */
    public void setMaxAggregatedResultCount(final Long maxAggregatedResultCount) {
        this.maxAggregatedResultCount = maxAggregatedResultCount;
    }

    /**
     * get maxAggregatedResultBytes.
     *
     * @return maxAggregatedResultBytes
     */
    public Long getMaxAggregatedResultBytes() {
        return maxAggregatedResultBytes;
    }

    /**
     * set maxAggregatedResultBytes.
     *
     * @param maxAggregatedResultBytes maxAggregatedResultBytes
     */
    public void setMaxAggregatedResultBytes(final Long maxAggregatedResultBytes) {
        this.maxAggregatedResultBytes = maxAggregatedResultBytes;
    }

    @Override
    public boolean equals(final Object o) {
        if (this == o) {
            return true;
        }
        if (Objects.isNull(o) || getClass() != o.getClass()) {
            return false;
        }
        GrpcRegisterConfig that = (GrpcRegisterConfig) o;
        return Objects.equals(threadpool, that.threadpool)
                && Objects.equals(maxAggregatedResultCount, that.maxAggregatedResultCount)
                && Objects.equals(maxAggregatedResultBytes, that.maxAggregatedResultBytes)
                && Objects.equals(retirementGraceMillis, that.retirementGraceMillis)
                && Objects.equals(maxRetiredClientsPerSelector, that.maxRetiredClientsPerSelector);
    }

    @Override
    public int hashCode() {
        return Objects.hash(threadpool, maxAggregatedResultCount, maxAggregatedResultBytes, retirementGraceMillis, maxRetiredClientsPerSelector);
    }

    @Override
    public String toString() {
        return "GrpcRegisterConfig{"
                + "threadpool='"
                + threadpool
                + '\''
                + ", maxAggregatedResultCount="
                + maxAggregatedResultCount
                + ", maxAggregatedResultBytes="
                + maxAggregatedResultBytes
                + ", retirementGraceMillis="
                + retirementGraceMillis
                + ", maxRetiredClientsPerSelector="
                + maxRetiredClientsPerSelector
                + '}';
    }
}

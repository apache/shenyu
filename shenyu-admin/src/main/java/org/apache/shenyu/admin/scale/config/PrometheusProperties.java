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

package org.apache.shenyu.admin.scale.config;

import org.springframework.boot.context.properties.ConfigurationProperties;
import org.springframework.stereotype.Component;

import java.util.Map;

@Component
@ConfigurationProperties(prefix = "shenyu.k8s.prometheus")
public class PrometheusProperties {

    public static final long DEFAULT_CONNECT_TIMEOUT_MS = 5_000L;

    public static final long DEFAULT_READ_TIMEOUT_MS = 5_000L;

    public static final long DEFAULT_CALL_TIMEOUT_MS = 5_000L;

    /**
     * Overall ceiling for one Prometheus HTTP request in milliseconds. Per-phase timeouts are capped
     * at this value so raising one phase cannot extend a request past the ceiling.
     */
    public static final long DEFAULT_REQUEST_TIMEOUT_MS = 5_000L;

    public static final long MAX_TIMEOUT_MS = 120_000L;

    private String url;

    private long requestTimeoutMs = DEFAULT_REQUEST_TIMEOUT_MS;

    private Map<String, String> queries;

    private long connectTimeoutMs = DEFAULT_CONNECT_TIMEOUT_MS;

    private long readTimeoutMs = DEFAULT_READ_TIMEOUT_MS;

    private long callTimeoutMs = DEFAULT_CALL_TIMEOUT_MS;

    private Map<String, String> freshnessQueries;

    /**
     * getUrl.
     *
     * @return String
     */
    public String getUrl() {
        return url;
    }

    /**
     * Resolve the overall ceiling for one Prometheus HTTP request.
     *
     * @return positive ceiling in milliseconds, falling back to {@link #DEFAULT_REQUEST_TIMEOUT_MS}
     */
    public long effectiveRequestTimeoutMs() {
        return requestTimeoutMs > 0L
                ? Math.min(requestTimeoutMs, MAX_TIMEOUT_MS) : DEFAULT_REQUEST_TIMEOUT_MS;
    }

    /**
     * getRequestTimeoutMs.
     *
     * @return configured request timeout in milliseconds
     */
    public long getRequestTimeoutMs() {
        return requestTimeoutMs;
    }

    /**
     * setRequestTimeoutMs.
     *
     * @param requestTimeoutMs configured request timeout in milliseconds
     */
    public void setRequestTimeoutMs(final long requestTimeoutMs) {
        this.requestTimeoutMs = requestTimeoutMs;
    }

    /**
     * setUrl.
     *
     * @param url url
     */
    public void setUrl(final String url) {
        this.url = url;
    }

    /**
     * getQueries.
     *
     * @return Map
     */
    public Map<String, String> getQueries() {
        return queries;
    }

    /**
     * setQueries.
     *
     * @param queries queries
     */
    public void setQueries(final Map<String, String> queries) {
        this.queries = queries;
    }

    /**
     * getConnectTimeoutMs.
     *
     * @return configured connect timeout in milliseconds
     */
    public long getConnectTimeoutMs() {
        return connectTimeoutMs;
    }

    /**
     * setConnectTimeoutMs.
     *
     * @param connectTimeoutMs connect timeout in milliseconds
     */
    public void setConnectTimeoutMs(final long connectTimeoutMs) {
        this.connectTimeoutMs = connectTimeoutMs;
    }

    /**
     * getReadTimeoutMs.
     *
     * @return configured read timeout in milliseconds
     */
    public long getReadTimeoutMs() {
        return readTimeoutMs;
    }

    /**
     * setReadTimeoutMs.
     *
     * @param readTimeoutMs read timeout in milliseconds
     */
    public void setReadTimeoutMs(final long readTimeoutMs) {
        this.readTimeoutMs = readTimeoutMs;
    }

    /**
     * getCallTimeoutMs.
     *
     * @return configured whole-call timeout in milliseconds
     */
    public long getCallTimeoutMs() {
        return callTimeoutMs;
    }

    /**
     * setCallTimeoutMs.
     *
     * @param callTimeoutMs whole-call timeout in milliseconds
     */
    public void setCallTimeoutMs(final long callTimeoutMs) {
        this.callTimeoutMs = callTimeoutMs;
    }

    /**
     * Resolve the effective connect timeout, bounded by the request ceiling.
     *
     * @return positive connect timeout in milliseconds
     */
    public long effectiveConnectTimeoutMs() {
        return Math.min(boundTimeout(connectTimeoutMs, DEFAULT_CONNECT_TIMEOUT_MS), effectiveRequestTimeoutMs());
    }

    /**
     * Resolve the effective read timeout, bounded by the request ceiling.
     *
     * @return positive read timeout in milliseconds
     */
    public long effectiveReadTimeoutMs() {
        return Math.min(boundTimeout(readTimeoutMs, DEFAULT_READ_TIMEOUT_MS), effectiveRequestTimeoutMs());
    }

    /**
     * Resolve the effective whole-call timeout, bounded by the request ceiling.
     *
     * @return positive whole-call timeout in milliseconds
     */
    public long effectiveCallTimeoutMs() {
        return Math.min(boundTimeout(callTimeoutMs, DEFAULT_CALL_TIMEOUT_MS), effectiveRequestTimeoutMs());
    }

    private static long boundTimeout(final long configured, final long fallback) {
        if (configured <= 0L) {
            return fallback;
        }
        return Math.min(configured, MAX_TIMEOUT_MS);
    }

    /**
     * getFreshnessQueries.
     *
     * @return companion source-age probe PromQL templates keyed by metric name
     */
    public Map<String, String> getFreshnessQueries() {
        return freshnessQueries;
    }

    /**
     * setFreshnessQueries.
     *
     * @param freshnessQueries companion source-age probe PromQL templates keyed by metric name
     */
    public void setFreshnessQueries(final Map<String, String> freshnessQueries) {
        this.freshnessQueries = freshnessQueries;
    }
}

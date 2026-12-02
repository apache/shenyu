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

package org.apache.shenyu.plugin.base.utils;

import java.util.Objects;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * Mutable implementation of {@link UpstreamAttemptObservation}. The writers stay
 * package-private, so the adapter that owns an attempt is the only code able to
 * change its facts; observers only receive the read-only view (#8209).
 */
final class DefaultUpstreamAttemptObservation implements UpstreamAttemptObservation {

    private final long attemptId;

    private final String selectorId;

    private final String protocol;

    private final String url;

    private final String method;

    private final String traceId;

    private final long startNanos = System.nanoTime();

    private final AtomicBoolean finished = new AtomicBoolean();

    private final AtomicBoolean headersMarked = new AtomicBoolean();

    private volatile Integer headersStatus;

    private volatile long headersReadyNanos;

    private volatile Outcome outcome;

    DefaultUpstreamAttemptObservation(final long attemptId, final String selectorId, final String protocol,
                                      final String url, final String method, final String traceId) {
        this.attemptId = attemptId;
        this.selectorId = selectorId;
        this.protocol = protocol;
        this.url = url;
        this.method = method;
        this.traceId = traceId;
    }

    /**
     * Record the response headers becoming ready. The first record wins, so the transport's
     * response-header boundary and any later emission of the response object agree on one
     * headers-ready fact; the earliest timestamp is the time to headers.
     *
     * @param status the response status code
     * @return true when this call recorded the fact; false when headers were already recorded
     */
    boolean headersReady(final Integer status) {
        if (!headersMarked.compareAndSet(false, true)) {
            return false;
        }
        this.headersStatus = status;
        this.headersReadyNanos = System.nanoTime();
        return true;
    }

    /**
     * Finish the observation exactly once; later calls are ignored.
     *
     * @param outcome the terminal outcome
     * @return true when this call recorded the terminal outcome
     */
    boolean finish(final Outcome outcome) {
        if (finished.compareAndSet(false, true)) {
            this.outcome = Objects.requireNonNull(outcome, "outcome");
            return true;
        }
        return false;
    }

    @Override
    public long getAttemptId() {
        return attemptId;
    }

    @Override
    public String getSelectorId() {
        return selectorId;
    }

    @Override
    public String getProtocol() {
        return protocol;
    }

    @Override
    public String getUrl() {
        return url;
    }

    @Override
    public String getMethod() {
        return method;
    }

    @Override
    public String getTraceId() {
        return traceId;
    }

    @Override
    public Integer getHeadersStatus() {
        return headersStatus;
    }

    @Override
    public long getHeadersReadyNanos() {
        return headersReadyNanos;
    }

    @Override
    public long getStartNanos() {
        return startNanos;
    }

    @Override
    public Outcome getOutcome() {
        return outcome;
    }

    @Override
    public boolean isFinished() {
        return finished.get();
    }
}

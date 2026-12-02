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

import java.util.concurrent.atomic.AtomicLong;

/**
 * Owns the facts of one upstream transport attempt and exposes them through the
 * read-only {@link UpstreamAttemptObservation} view handed to observers. This writer
 * is kept by the transport adapter; it is never passed to an observer, so callbacks
 * cannot change a recorded fact (#8209).
 */
public final class UpstreamAttemptRecorder {

    /**
     * Exchange attribute naming the recorder of the most recent transport attempt
     * of the logical request; the serving attempt's terminal outcome is recorded by
     * the forwarding path when the downstream chain terminates (#8209).
     */
    public static final String CURRENT_ATTRIBUTE = UpstreamAttemptRecorder.class.getName();

    private static final AtomicLong ATTEMPT_SEQUENCE = new AtomicLong();

    private final DefaultUpstreamAttemptObservation observation;

    private UpstreamAttemptRecorder(final String selectorId, final String protocol,
                                    final String url, final String method, final String traceId) {
        this.observation = new DefaultUpstreamAttemptObservation(ATTEMPT_SEQUENCE.incrementAndGet(),
                selectorId, protocol, url, method, traceId);
    }

    /**
     * Create a recorder for an admitted transport attempt.
     *
     * @param selectorId the selector the target belongs to
     * @param protocol the target's protocol
     * @param url the target's address (no query, no credentials)
     * @param method the outbound HTTP method
     * @param traceId the trace id already published by the gateway span, or null when tracing is off
     * @return the recorder
     */
    public static UpstreamAttemptRecorder started(final String selectorId, final String protocol,
                                                  final String url, final String method, final String traceId) {
        return new UpstreamAttemptRecorder(selectorId, protocol, url, method, traceId);
    }

    /**
     * The read-only view of this attempt, handed to observers.
     *
     * @return the observation
     */
    public UpstreamAttemptObservation observation() {
        return observation;
    }

    /**
     * Record the response headers becoming ready, first record wins.
     *
     * @param status the response status code
     * @return true when this call recorded the fact
     */
    public boolean headersReady(final Integer status) {
        return observation.headersReady(status);
    }

    /**
     * Finish the attempt exactly once.
     *
     * @param outcome the terminal outcome
     * @return true when this call recorded the terminal outcome
     */
    public boolean finish(final UpstreamAttemptObservation.Outcome outcome) {
        return observation.finish(outcome);
    }
}

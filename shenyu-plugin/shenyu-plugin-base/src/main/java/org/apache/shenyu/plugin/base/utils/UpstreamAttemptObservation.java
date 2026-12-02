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

/**
 * Read-only facts of one actual upstream transport attempt, including its response
 * body: attempt identity, the target that was addressed, the method, headers-ready
 * timing/status and the terminal outcome. Observers receive this view; the mutable
 * state is owned by the transport adapter and is never exposed through it, so an
 * observer cannot change a recorded fact (#8209).
 *
 * <p>A subscription of the transport publisher is one attempt — proof that a transport
 * call was admitted, not that bytes reached the backend. The terminal outcome is
 * recorded exactly once per attempt: the response body's completion, error or
 * cancellation finishes the observation of the serving attempt, while a failed attempt
 * finishes its own as soon as it terminates.
 *
 * <p>The observation reuses the trace id the gateway span already published for the
 * logical request; it never creates a span or another trace context. Request and
 * response byte counts are intentionally not part of these facts: they are owned by
 * the response-writer layer, so this adapter never buffers or subscribes to a body.
 * Consumers must not use the trace id, target or any per-request value as an unbounded
 * metric label.
 */
public interface UpstreamAttemptObservation {

    /**
     * Terminal outcomes of an attempt.
     */
    enum Outcome {

        /**
         * The response body was fully consumed and written downstream.
         */
        COMPLETED,

        /**
         * The attempt terminated with an error before or while the body streamed.
         */
        ERROR,

        /**
         * The attempt was cancelled before its body completed.
         */
        CANCELLED
    }

    /**
     * Get the attempt identity, unique within this gateway process.
     *
     * @return the attempt id
     */
    long getAttemptId();

    /**
     * Get the selector the target belongs to.
     *
     * @return the selector id
     */
    String getSelectorId();

    /**
     * Get the target's protocol.
     *
     * @return the protocol
     */
    String getProtocol();

    /**
     * Get the target's address. Never carries a query or credentials.
     *
     * @return the address
     */
    String getUrl();

    /**
     * Get the outbound HTTP method.
     *
     * @return the method
     */
    String getMethod();

    /**
     * Get the trace id already published for the logical request, reused instead of
     * creating another span or trace context.
     *
     * @return the trace id, or null when tracing is not installed
     */
    String getTraceId();

    /**
     * Get the response status observed when headers became ready, or null when the
     * attempt failed before headers arrived.
     *
     * @return the status, or null
     */
    Integer getHeadersStatus();

    /**
     * Headers-ready timestamp in nanoseconds.
     *
     * @return the timestamp
     */
    long getHeadersReadyNanos();

    /**
     * Attempt start timestamp in nanoseconds.
     *
     * @return the timestamp
     */
    long getStartNanos();

    /**
     * Get the terminal outcome, or null while the attempt is still in flight.
     *
     * @return the outcome, or null
     */
    Outcome getOutcome();

    /**
     * Whether the observation has reached its terminal outcome.
     *
     * @return true when finished
     */
    boolean isFinished();
}

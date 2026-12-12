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

package org.apache.shenyu.common.metrics;

/**
 * Timing boundaries observed during one upstream attempt.
 *
 * <p>Every value is elapsed milliseconds relative to the start of that attempt, so the
 * boundaries share an origin with the attempt duration and can be compared with it directly.
 *
 * <p>A boundary that was not observed stays null. It is never reported as zero and never
 * reported as a successful measurement, because the gateway did not observe it.
 *
 * <p>The boundaries carry no content. They are durations and nothing else.
 *
 * @param headersMillis elapsed time until the upstream response headers arrived; null when the attempt failed before them
 * @param firstByteMillis elapsed time until the first upstream body byte arrived; null when the attempt produced no body byte
 */
public record AiAttemptTiming(Long headersMillis, Long firstByteMillis) {

    /**
     * The state of an attempt that observed no timing boundary at all.
     */
    public static final AiAttemptTiming UNOBSERVED = new AiAttemptTiming(null, null);
}

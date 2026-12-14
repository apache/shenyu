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

package org.apache.shenyu.integrated.test.http.helper;

import org.junit.jupiter.api.Assertions;

import java.time.Duration;
import java.util.function.BooleanSupplier;

/**
 * Waits for a condition that a deployment reaches asynchronously.
 *
 * <p>The gateway writes its access log to Elasticsearch and exposes its metrics to Prometheus
 * asynchronously. A test that asserts such an effect has to wait for the effect, because the
 * time the effect takes depends on the machine that runs the test. A fixed sleep assumes a
 * machine that is fast enough, and fails on a loaded one.</p>
 */
public final class Await {

    /**
     * The interval between two attempts.
     */
    private static final Duration POLL_INTERVAL = Duration.ofMillis(500);

    /**
     * The default time to wait for the condition.
     */
    private static final Duration DEFAULT_TIMEOUT = Duration.ofSeconds(60);

    private Await() {
    }

    /**
     * Wait until the condition holds, and fail the test when it does not hold in time.
     *
     * @param condition the condition to wait for
     * @throws AssertionError when the condition does not hold before the timeout
     */
    public static void untilTrue(final BooleanSupplier condition) {
        untilTrue(condition, DEFAULT_TIMEOUT);
    }

    /**
     * Wait until the condition holds, and fail the test when it does not hold in time.
     *
     * @param condition the condition to wait for
     * @param timeout the time to wait for the condition
     * @throws AssertionError when the condition does not hold before the timeout
     */
    public static void untilTrue(final BooleanSupplier condition, final Duration timeout) {
        final long deadline = System.nanoTime() + timeout.toNanos();
        while (System.nanoTime() < deadline) {
            if (condition.getAsBoolean()) {
                return;
            }
            sleep(POLL_INTERVAL);
        }
        if (!condition.getAsBoolean()) {
            Assertions.fail("The condition did not hold within " + timeout.toSeconds() + " seconds.");
        }
    }

    /**
     * Sleep, and let an {@link InterruptedException} interrupt the test.
     *
     * @param duration the time to sleep
     */
    public static void sleep(final Duration duration) {
        try {
            Thread.sleep(duration.toMillis());
        } catch (InterruptedException e) {
            Thread.currentThread().interrupt();
            Assertions.fail("The wait was interrupted.");
        }
    }
}

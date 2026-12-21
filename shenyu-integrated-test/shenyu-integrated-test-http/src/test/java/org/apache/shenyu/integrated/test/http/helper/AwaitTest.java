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

import org.junit.jupiter.api.Test;

import java.time.Duration;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

public final class AwaitTest {

    @Test
    public void returnsWhenTheConditionAlreadyHolds() {
        final AtomicInteger attempts = new AtomicInteger();
        Await.untilTrue(() -> {
            attempts.incrementAndGet();
            return true;
        });
        assertEquals(1, attempts.get());
    }

    @Test
    public void waitsUntilTheConditionHolds() {
        final AtomicInteger attempts = new AtomicInteger();
        Await.untilTrue(() -> attempts.incrementAndGet() >= 3);
        assertTrue(attempts.get() >= 3);
    }

    @Test
    public void failsWhenTheConditionNeverHolds() {
        final AssertionError error = assertThrows(AssertionError.class,
                () -> Await.untilTrue(() -> false, Duration.ofSeconds(1)));
        assertTrue(error.getMessage().contains("did not hold"));
    }

    @Test
    public void sleepsForTheRequestedTime() {
        final long start = System.nanoTime();
        Await.sleep(Duration.ofMillis(200));
        final long elapsed = Duration.ofNanos(System.nanoTime() - start).toMillis();
        assertTrue(elapsed >= 200, "The sleep was shorter than requested: " + elapsed);
    }
}

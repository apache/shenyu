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

package org.apache.shenyu.plugin.ai.pii.detector;

import org.junit.jupiter.api.Test;

import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test cases for {@link DeadlineCharSequence}.
 */
class DeadlineCharSequenceTest {

    @Test
    void testNullDelegateIsRejected() {
        assertThrows(NullPointerException.class,
                () -> DeadlineCharSequence.of("EMAIL", null, System.nanoTime() + TimeUnit.SECONDS.toNanos(5)));
    }

    @Test
    void testDelegatesOperationsBeforeDeadline() {
        long deadline = System.nanoTime() + TimeUnit.MINUTES.toNanos(1);
        CharSequence sequence = DeadlineCharSequence.of("EMAIL", "hello-shenyu-world", deadline);

        assertEquals(18, sequence.length());
        assertEquals('h', sequence.charAt(0));
        assertEquals("hello-shenyu-world", sequence.toString());

        CharSequence sub = sequence.subSequence(6, 12);
        assertEquals(6, sub.length());
        assertEquals("shenyu", sub.toString());
    }

    @Test
    void testLengthAbortsImmediatelyWhenDeadlineElapsed() {
        CharSequence expired = DeadlineCharSequence.of("CUSTOM_REGEX", "payload", System.nanoTime() - 1_000_000L);

        PiiDetectorTimeoutException exception = assertThrows(PiiDetectorTimeoutException.class, expired::length);
        assertEquals("pii detector CUSTOM_REGEX exceeded its deadline", exception.getMessage());
    }

    @Test
    void testCharAtChecksDeadlineEvery64ReadsAndPropagatesToSubSequence() {
        String text = "a".repeat(128);
        CharSequence expired = DeadlineCharSequence.of("PHONE_CN", text, System.nanoTime() - 1_000_000L);

        for (int i = 0; i < 63; i++) {
            assertEquals('a', expired.charAt(i));
        }
        PiiDetectorTimeoutException error = assertThrows(PiiDetectorTimeoutException.class, () -> expired.charAt(63));
        assertEquals("pii detector PHONE_CN exceeded its deadline", error.getMessage());

        CharSequence slice = expired.subSequence(0, 80);
        assertThrows(PiiDetectorTimeoutException.class, slice::length);
    }
}

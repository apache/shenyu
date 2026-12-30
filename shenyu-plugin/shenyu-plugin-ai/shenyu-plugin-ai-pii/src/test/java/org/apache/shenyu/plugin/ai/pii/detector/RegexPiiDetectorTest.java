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

import org.apache.shenyu.plugin.ai.pii.PiiMatch;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.concurrent.TimeUnit;
import java.util.regex.Pattern;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * Test cases for {@link RegexPiiDetector}.
 */
class RegexPiiDetectorTest {

    @Test
    void testConstructorRejectsNullTypeOrPattern() {
        Pattern pattern = Pattern.compile("\\d+");
        assertThrows(NullPointerException.class, () -> new RegexPiiDetector(null, pattern));
        assertThrows(NullPointerException.class, () -> new RegexPiiDetector("DIGITS", null));
    }

    @Test
    void testDetectsAllMatchesWithoutValidator() {
        RegexPiiDetector detector = new RegexPiiDetector("TOKEN", Pattern.compile("tok-[0-9]{2}"));
        long deadline = System.nanoTime() + TimeUnit.MINUTES.toNanos(1);

        List<PiiMatch> matches = detector.detect("first tok-12 and second tok-99!", deadline);

        assertEquals("TOKEN", detector.type());
        assertEquals(2, matches.size());
        assertMatch(matches.get(0), "TOKEN", 6, 12);
        assertMatch(matches.get(1), "TOKEN", 24, 30);
    }

    @Test
    void testFiltersCandidateMatchesWithValidator() {
        RegexPiiDetector detector = new RegexPiiDetector(
                "EVEN_CODE",
                Pattern.compile("\\b\\d{4}\\b"),
                matched -> Integer.parseInt(matched) % 2 == 0);
        long deadline = System.nanoTime() + TimeUnit.MINUTES.toNanos(1);

        List<PiiMatch> matches = detector.detect("codes: 1001, 2048, 3333, 4096", deadline);

        assertEquals(2, matches.size());
        assertMatch(matches.get(0), "EVEN_CODE", 13, 17);
        assertMatch(matches.get(1), "EVEN_CODE", 25, 29);
    }

    @Test
    void testAbortsDetectionWhenDeadlineAlreadyElapsed() {
        RegexPiiDetector detector = new RegexPiiDetector("SLOW", Pattern.compile("a+"));

        assertThrows(PiiDetectorTimeoutException.class,
                () -> detector.detect("a".repeat(128), System.nanoTime() - 1_000_000L));
    }

    private static void assertMatch(final PiiMatch match, final String type, final int start, final int end) {
        assertEquals(type, match.getType());
        assertEquals(start, match.getStart());
        assertEquals(end, match.getEnd());
    }
}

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

package org.apache.shenyu.web.diagnostics;

import org.junit.jupiter.api.Test;

import java.nio.ByteBuffer;
import java.nio.charset.CharacterCodingException;
import java.nio.charset.CharsetDecoder;
import java.nio.charset.CodingErrorAction;
import java.nio.charset.StandardCharsets;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link Utf8Boundary}.
 */
public final class Utf8BoundaryTest {

    private static final String MIXED = "aé中z";

    private static final String MIXED_WITH_EMOJI = "aé中😀z";

    @Test
    public void limitAtOrAboveLengthKeepsEverything() {
        byte[] content = bytes("abcdef");
        assertEquals(content.length, Utf8Boundary.limit(content, content.length));
        assertEquals(content.length, Utf8Boundary.limit(content, content.length + 1));
        assertEquals(content.length, Utf8Boundary.limit(content, Integer.MAX_VALUE));
        assertEquals(0, Utf8Boundary.limit(new byte[0], 10));
    }

    @Test
    public void nonPositiveLimitYieldsZero() {
        byte[] content = bytes(MIXED_WITH_EMOJI);
        assertEquals(0, Utf8Boundary.limit(content, 0));
        assertEquals(0, Utf8Boundary.limit(content, -1));
        assertEquals(0, Utf8Boundary.limit(content, Integer.MIN_VALUE));
    }

    @Test
    public void asciiIsCutAtTheRequestedOffset() {
        byte[] content = bytes("abcdef");
        for (int limit = 0; limit <= content.length; limit++) {
            assertEquals(limit, Utf8Boundary.limit(content, limit));
        }
    }

    @Test
    public void twoByteSequenceIsNotSplit() {
        byte[] single = bytes("é");
        assertEquals(0, Utf8Boundary.limit(single, 1));
        assertEquals(2, Utf8Boundary.limit(single, 2));

        byte[] content = bytes("aé");
        assertEquals(1, Utf8Boundary.limit(content, 1));
        assertEquals(1, Utf8Boundary.limit(content, 2));
        assertEquals(3, Utf8Boundary.limit(content, 3));
    }

    @Test
    public void threeByteSequenceIsNotSplit() {
        byte[] single = bytes("中");
        assertEquals(0, Utf8Boundary.limit(single, 1));
        assertEquals(0, Utf8Boundary.limit(single, 2));
        assertEquals(3, Utf8Boundary.limit(single, 3));

        byte[] content = bytes("ab中");
        assertEquals(1, Utf8Boundary.limit(content, 1));
        assertEquals(2, Utf8Boundary.limit(content, 2));
        assertEquals(2, Utf8Boundary.limit(content, 3));
        assertEquals(2, Utf8Boundary.limit(content, 4));
        assertEquals(5, Utf8Boundary.limit(content, 5));
    }

    @Test
    public void fourByteSequenceIsNotSplit() {
        byte[] content = bytes("ab😀");
        assertEquals(1, Utf8Boundary.limit(content, 1));
        assertEquals(2, Utf8Boundary.limit(content, 2));
        assertEquals(2, Utf8Boundary.limit(content, 3));
        assertEquals(2, Utf8Boundary.limit(content, 4));
        assertEquals(2, Utf8Boundary.limit(content, 5));
        assertEquals(6, Utf8Boundary.limit(content, 6));
    }

    @Test
    public void neverBacksOffMoreThanOneSplitSequence() {
        byte[] content = bytes(MIXED_WITH_EMOJI);
        for (int requested = 0; requested <= content.length; requested++) {
            int limit = Utf8Boundary.limit(content, requested);
            assertTrue(limit >= 0 && limit <= requested, "limit out of range for " + requested);
            assertTrue(requested - limit <= 3, "backed off too far for " + requested);
        }
    }

    @Test
    public void everyLimitProducesAPrefixThatDecodesAsUtf8() {
        String value = MIXED_WITH_EMOJI + "\n" + MIXED_WITH_EMOJI + "中é";
        byte[] content = bytes(value);
        for (int requested = 0; requested <= content.length; requested++) {
            int limit = Utf8Boundary.limit(content, requested);
            String prefix = decodeStrict(content, limit);
            assertTrue(value.startsWith(prefix), "prefix is not a prefix of the original text");
        }
    }

    @Test
    public void archivesACappedCjkSectionOnACharacterBoundary() {
        StringBuilder builder = new StringBuilder();
        for (int i = 0; i < 400; i++) {
            builder.append('中');
        }
        byte[] content = bytes(builder.toString());
        int limit = Utf8Boundary.limit(content, 100);
        assertEquals(99, limit);
        assertEquals(33, decodeStrict(content, limit).length());
    }

    @Test
    public void malformedInputStaysInsideTheRequestedLimit() {
        byte[] loneContinuation = {(byte) 0x80, (byte) 0xBF, (byte) 0x80, (byte) 0xBF};
        for (int requested = 0; requested <= loneContinuation.length; requested++) {
            int limit = Utf8Boundary.limit(loneContinuation, requested);
            assertTrue(limit >= 0 && limit <= requested, "limit out of range for " + requested);
        }
        byte[] truncatedLead = {(byte) 0x61, (byte) 0xF0, (byte) 0x9F, (byte) 0x62};
        assertEquals(1, Utf8Boundary.limit(truncatedLead, 3));
        assertEquals(1, Utf8Boundary.limit(truncatedLead, 2));
    }

    private static byte[] bytes(final String value) {
        return value.getBytes(StandardCharsets.UTF_8);
    }

    private static String decodeStrict(final byte[] content, final int length) {
        CharsetDecoder decoder = StandardCharsets.UTF_8.newDecoder()
                .onMalformedInput(CodingErrorAction.REPORT)
                .onUnmappableCharacter(CodingErrorAction.REPORT);
        try {
            return decoder.decode(ByteBuffer.wrap(content, 0, length)).toString();
        } catch (CharacterCodingException e) {
            throw new AssertionError("limit " + length + " splits a UTF-8 sequence", e);
        }
    }
}

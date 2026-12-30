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

package org.apache.shenyu.plugin.ai.pii.profile;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.NullAndEmptySource;
import org.junit.jupiter.params.provider.ValueSource;

import java.nio.charset.StandardCharsets;
import java.util.Base64;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link Base64TextData}.
 */
class Base64TextDataTest {

    @Test
    void testPrefixPreservesOriginalCaseForTextAndJsonMediaTypes() {
        assertEquals("data:text/plain;base64,",
                Base64TextData.prefix("data:text/plain;base64,aGVsbG8="));
        assertEquals("data:TEXT/CSV;Charset=UTF-8;BASE64,",
                Base64TextData.prefix("data:TEXT/CSV;Charset=UTF-8;BASE64,aGVsbG8="));
        assertEquals("data:application/json;base64,",
                Base64TextData.prefix("data:application/json;base64,e30="));
        assertTrue(Base64TextData.isTextualDataUrl("data:text/markdown;base64,aGVsbG8="));
    }

    @ParameterizedTest
    @NullAndEmptySource
    @ValueSource(strings = {
        "plain-string",
        "data:text/plain;base64",
        "data:text/plain,hello",
        "data:image/png;base64,iVBORw0KGgo=",
        "data:application/pdf;base64,JVBERi0xLjQK"
    })
    void testNonTextualOrNonBase64ValuesHaveNoPrefix(final String candidate) {
        assertNull(Base64TextData.prefix(candidate));
        assertFalse(Base64TextData.isTextualDataUrl(candidate));
        assertNull(Base64TextData.decode(candidate));
        assertFalse(Base64TextData.isUndecodableTextualData(candidate));
    }

    @Test
    void testDecodesStandardMimeWrappedAndUrlSafePayloads() {
        String text = "😀 escalation contact: alice@example.com / notes for review line wrap";
        byte[] utf8 = text.getBytes(StandardCharsets.UTF_8);
        String standard = Base64.getEncoder().encodeToString(utf8);
        String mimeWrapped = Base64.getMimeEncoder(16, "\r\n".getBytes(StandardCharsets.US_ASCII)).encodeToString(utf8);
        String urlSafeWrapped = Base64.getUrlEncoder().withoutPadding().encodeToString(utf8);
        String urlSafeWithNewline = urlSafeWrapped.substring(0, 8) + "\r\n" + urlSafeWrapped.substring(8);

        assertEquals(text, Base64TextData.decode("data:text/plain;base64," + standard));
        assertEquals(text, Base64TextData.decode("data:text/plain;base64," + mimeWrapped));
        assertEquals(text, Base64TextData.decode("data:application/json;base64," + urlSafeWithNewline));
        assertFalse(Base64TextData.isUndecodableTextualData("data:text/plain;base64," + standard));
    }

    @Test
    void testEncodeUsesStandardBase64UnderOriginalHeader() {
        String encoded = Base64TextData.encode("data:TEXT/PLAIN;charset=utf-8;base64,", "redacted <EMAIL>");

        assertTrue(encoded.startsWith("data:TEXT/PLAIN;charset=utf-8;base64,"));
        assertEquals("redacted <EMAIL>", Base64TextData.decode(encoded));
    }

    @Test
    void testDetectsUndecodableBase64AndInvalidUtf8OnlyForTextualMediaTypes() {
        String invalidUrlSafe = "data:text/plain;base64,-_!";
        assertNull(Base64TextData.decode(invalidUrlSafe));
        assertTrue(Base64TextData.isUndecodableTextualData(invalidUrlSafe));

        String invalidUtf8 = "data:text/plain;base64,"
                + Base64.getEncoder().encodeToString(new byte[]{(byte) 0xC3, (byte) 0x28});
        assertNull(Base64TextData.decode(invalidUtf8));
        assertTrue(Base64TextData.isUndecodableTextualData(invalidUtf8));

        String corruptBinary = "data:image/jpeg;base64,-_!";
        assertFalse(Base64TextData.isUndecodableTextualData(corruptBinary));
    }
}

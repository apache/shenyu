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

package org.apache.shenyu.common.utils;

import org.apache.shenyu.common.exception.ShenyuException;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

import java.nio.charset.Charset;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.Base64;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class AesUtilsTest {

    private static final String UTF8_TEST_KEY = "1234567890123456";

    private static final String UTF8_TEST_IV = "1234567890123456";

    private static final String NON_ASCII_PLAINTEXT = "密码-é-茶";

    private static final String EXPECTED_UTF8_CIPHERTEXT = "2Vw3OqFcqguoV28AYqB3cg==";

    private static final long CHILD_TIMEOUT_SECONDS = 30L;

    @Test
    void testCbcEncryptAndDecrypt() {

        // 16-byte key
        String secretKey = "1234567890123456";
        // 16-byte IV
        String iv = "1234567890123456";
        String data = "Test data for AES";

        // Encrypt the data
        String encryptedData = AesUtils.cbcEncrypt(secretKey, iv, data);
        assertNotNull(encryptedData, "Encrypted data should not be null");

        // Decrypt the data
        String decryptedData = AesUtils.cbcDecrypt(secretKey, iv, encryptedData);
        Assertions.assertNotNull(decryptedData, "Decrypted data should not be null");
        assertEquals(data, decryptedData, "Decrypted data should match the original");
    }

    @Test
    void testCbcEncryptWithInvalidKey() {

        // Invalid key length
        String invalidKey = "shortkey";
        // 16-byte IV
        String iv = "1234567890123456";
        String data = "Test data for AES";

        Exception exception = assertThrows(ShenyuException.class, () -> {
            AesUtils.cbcEncrypt(invalidKey, iv, data);
        });

        // Update the assertion to match the actual exception message
        assertTrue(exception.getMessage().contains("Invalid AES key length")
                || exception.getMessage().contains("Given final block not properly padded")
                || exception.getMessage().contains("Key length not 128/192/256 bits"));
    }

    @Test
    void testCbcDecryptWithInvalidData() {

        // 16-byte key
        String secretKey = "1234567890123456";
        // 16-byte IV
        String iv = "1234567890123456";
        String invalidData = "InvalidBase64Data";

        Exception exception = assertThrows(ShenyuException.class, () -> {
            AesUtils.cbcDecrypt(secretKey, iv, invalidData);
        });

        // Update the assertion to match the actual exception message
        assertTrue(exception.getMessage().contains("Illegal base64 character")
                || exception.getMessage().contains("Input byte array has wrong 4-byte ending unit")
                || exception.getMessage().contains("Last unit does not have enough valid bits"));
    }

    @Test
    void testCbcEncryptAndDecryptUsesUtf8UnderNonUtf8DefaultCharset() throws Exception {
        String expectedCiphertext = AesUtils.cbcEncrypt(UTF8_TEST_KEY, UTF8_TEST_IV, NON_ASCII_PLAINTEXT);
        assertEquals(EXPECTED_UTF8_CIPHERTEXT, expectedCiphertext);
        assertEquals(NON_ASCII_PLAINTEXT, AesUtils.cbcDecrypt(UTF8_TEST_KEY, UTF8_TEST_IV, expectedCiphertext));

        String javaBin = Path.of(System.getProperty("java.home"), "bin", "java").toString();
        Process process = new ProcessBuilder(
                javaBin,
                "-Dfile.encoding=US-ASCII",
                "-cp",
                System.getProperty("java.class.path"),
                NonUtf8Probe.class.getName(),
                expectedCiphertext
        ).redirectErrorStream(true).start();

        assertTrue(process.waitFor(CHILD_TIMEOUT_SECONDS, TimeUnit.SECONDS), "Non-UTF-8 probe process timed out");
        String output = new String(process.getInputStream().readAllBytes(), StandardCharsets.UTF_8);
        assertEquals(0, process.exitValue(), "Non-UTF-8 probe failed: " + output);
    }

    /**
     * Helper entry point executed in a child JVM with {@code -Dfile.encoding=US-ASCII}.
     */
    public static final class NonUtf8Probe {

        private NonUtf8Probe() {
        }

        /**
         * Verifies AES CBC encryption and decryption remain UTF-8 under US-ASCII default charset.
         *
         * @param args expected UTF-8 ciphertext at index 0
         */
        public static void main(final String[] args) {
            if (!StandardCharsets.US_ASCII.equals(Charset.defaultCharset())) {
                throw new IllegalStateException("Expected US-ASCII default charset, got " + Charset.defaultCharset());
            }
            String expectedCiphertext = args[0];
            String actualCiphertext = AesUtils.cbcEncrypt(UTF8_TEST_KEY, UTF8_TEST_IV, NON_ASCII_PLAINTEXT);
            if (!expectedCiphertext.equals(actualCiphertext)) {
                throw new AssertionError("Ciphertext mismatch under US-ASCII: expected " + expectedCiphertext
                        + " but got " + actualCiphertext);
            }
            String decrypted = AesUtils.cbcDecrypt(UTF8_TEST_KEY, UTF8_TEST_IV, expectedCiphertext);
            if (!NON_ASCII_PLAINTEXT.equals(decrypted)) {
                String expectedB64 = Base64.getEncoder().encodeToString(NON_ASCII_PLAINTEXT.getBytes(StandardCharsets.UTF_8));
                String actualB64 = Base64.getEncoder().encodeToString(decrypted.getBytes(StandardCharsets.UTF_8));
                throw new AssertionError("Decrypted UTF-8 bytes mismatch under US-ASCII: expectedB64="
                        + expectedB64 + ", actualB64=" + actualB64);
            }
        }
    }

}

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

package org.apache.shenyu.common.config.ssl;

import org.junit.jupiter.api.Test;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.security.KeyPairGenerator;
import java.security.NoSuchAlgorithmException;
import java.security.PrivateKey;
import java.util.Base64;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test cases for {@link CertificateKeyProver}.
 */
final class CertificateKeyProverTest {

    private static final String CERTIFICATE_CHAIN = "/ssl/localhost-cert.pem";

    private static final String PRIVATE_KEY = "/ssl/localhost-key.pem";

    @Test
    void testProveSucceedsForMatchingCertificateAndKey() throws IOException {
        byte[] certBytes = readResource(CERTIFICATE_CHAIN);
        byte[] keyBytes = readResource(PRIVATE_KEY);
        assertDoesNotThrow(() -> CertificateKeyProver.prove(certBytes, keyBytes));
    }

    @Test
    void testProveRejectsMalformedCertificateOrKeyMaterial() throws IOException {
        byte[] validCert = readResource(CERTIFICATE_CHAIN);
        byte[] validKey = readResource(PRIVATE_KEY);
        byte[] malformed = "not-valid-pem-content".getBytes(StandardCharsets.US_ASCII);

        CertificateValidationException badCert = assertThrows(CertificateValidationException.class,
                () -> CertificateKeyProver.prove(malformed, validKey));
        assertTrue(badCert.getMessage().contains("cannot be parsed"));
        assertFalse(badCert.getMessage().contains("PRIVATE KEY"));

        CertificateValidationException badKey = assertThrows(CertificateValidationException.class,
                () -> CertificateKeyProver.prove(validCert, malformed));
        assertTrue(badKey.getMessage().contains("cannot be parsed"));
    }

    @Test
    void testProveRejectsUnrelatedPrivateKeyDuringHandshake() throws IOException {
        byte[] validCert = readResource(CERTIFICATE_CHAIN);
        byte[] unrelatedKey = generateUnrelatedRsaKeyPem();

        CertificateValidationException mismatch = assertThrows(CertificateValidationException.class,
                () -> CertificateKeyProver.prove(validCert, unrelatedKey));
        assertTrue(mismatch.getMessage().contains("does not match"));
        assertFalse(mismatch.getMessage().contains("BEGIN PRIVATE KEY"));
    }

    private static byte[] readResource(final String resourcePath) throws IOException {
        try (InputStream stream = CertificateKeyProverTest.class.getResourceAsStream(resourcePath)) {
            assertNotNull(stream, "Missing test resource: " + resourcePath);
            return stream.readAllBytes();
        }
    }

    private static byte[] generateUnrelatedRsaKeyPem() {
        try {
            KeyPairGenerator generator = KeyPairGenerator.getInstance("RSA");
            generator.initialize(2048);
            PrivateKey key = generator.generateKeyPair().getPrivate();
            String encoded = Base64.getMimeEncoder(64, new byte[]{'\n'}).encodeToString(key.getEncoded());
            String pem = "-----BEGIN PRIVATE KEY-----\n" + encoded + "\n-----END PRIVATE KEY-----\n";
            return pem.getBytes(StandardCharsets.US_ASCII);
        } catch (NoSuchAlgorithmException ex) {
            throw new IllegalStateException(ex);
        }
    }
}

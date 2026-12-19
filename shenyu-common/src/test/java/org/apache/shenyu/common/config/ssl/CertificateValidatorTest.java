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
import java.time.Instant;
import java.util.Base64;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test case for {@link CertificateValidator}.
 */
class CertificateValidatorTest {

    private static final String CERTIFICATE_CHAIN = "/ssl/localhost-cert.pem";

    private static final String PRIVATE_KEY = "/ssl/localhost-key.pem";

    private static final String DOMAIN = "localhost";

    private static final Instant WITHIN_VALIDITY = Instant.parse("2030-01-01T00:00:00Z");

    @Test
    void shouldValidateMatchingMaterial() throws IOException {
        ValidatedCertificate certificate = CertificateValidator.validate(material(readResource(PRIVATE_KEY)), WITHIN_VALIDITY);
        assertEquals(DOMAIN, certificate.getDomain());
        assertEquals(1, certificate.getChain().size());
        assertTrue(certificate.getSnapshot().subject().contains("CN=localhost"));
        assertEquals(certificate.getSnapshot().notAfter(), certificate.getChain().get(0).getNotAfter().toInstant());
    }

    @Test
    void shouldRejectMismatchedPrivateKey() throws IOException {
        CertificateValidationException failure = assertThrows(CertificateValidationException.class,
                () -> CertificateValidator.validate(material(generateRsaKey()), WITHIN_VALIDITY));
        assertFalse(failure.getMessage().contains("PRIVATE KEY"));
        assertFalse(failure.getMessage().contains("BEGIN"));
    }

    @Test
    void shouldRejectMalformedChain() throws IOException {
        CertificateMaterial material = new CertificateMaterial(DOMAIN, "not a certificate".getBytes(StandardCharsets.US_ASCII),
                readResource(PRIVATE_KEY), "test", Instant.now());
        CertificateValidationException failure = assertThrows(CertificateValidationException.class,
                () -> CertificateValidator.validate(material, WITHIN_VALIDITY));
        assertTrue(failure.getMessage().contains("cannot be parsed"));
    }

    @Test
    void shouldRejectExpiredCertificate() throws IOException {
        Instant afterExpiry = Instant.parse("2037-01-01T00:00:00Z");
        CertificateValidationException failure = assertThrows(CertificateValidationException.class,
                () -> CertificateValidator.validate(material(readResource(PRIVATE_KEY)), afterExpiry));
        assertTrue(failure.getMessage().contains("expired"));
    }

    @Test
    void shouldRejectCertificateNotYetValid() throws IOException {
        Instant beforeValidity = Instant.parse("2020-01-01T00:00:00Z");
        CertificateValidationException failure = assertThrows(CertificateValidationException.class,
                () -> CertificateValidator.validate(material(readResource(PRIVATE_KEY)), beforeValidity));
        assertTrue(failure.getMessage().contains("not valid yet"));
    }

    @Test
    void shouldNotTouchKeyMaterialInSnapshot() throws IOException {
        ValidatedCertificate certificate = CertificateValidator.validate(material(readResource(PRIVATE_KEY)), WITHIN_VALIDITY);
        assertNotNull(certificate.getSnapshot().revision());
        assertFalse(certificate.getSnapshot().toString().contains("PRIVATE KEY"));
        assertDoesNotThrow(() -> certificate.getSnapshot().secondsToExpiry(WITHIN_VALIDITY));
    }

    private static CertificateMaterial material(final byte[] privateKey) throws IOException {
        return new CertificateMaterial(DOMAIN, readResource(CERTIFICATE_CHAIN), privateKey, "test-source", Instant.now());
    }

    private static byte[] readResource(final String path) throws IOException {
        try (InputStream input = CertificateValidatorTest.class.getResourceAsStream(path)) {
            assertNotNull(input, "Missing test resource " + path);
            return input.readAllBytes();
        }
    }

    private static byte[] generateRsaKey() {
        try {
            KeyPairGenerator generator = KeyPairGenerator.getInstance("RSA");
            generator.initialize(2048);
            PrivateKey privateKey = generator.generateKeyPair().getPrivate();
            String body = Base64.getMimeEncoder(64, new byte[]{'\n'}).encodeToString(privateKey.getEncoded());
            String pem = "-----BEGIN PRIVATE KEY-----\n" + body + "\n-----END PRIVATE KEY-----\n";
            return pem.getBytes(StandardCharsets.US_ASCII);
        } catch (NoSuchAlgorithmException e) {
            throw new IllegalStateException(e);
        }
    }
}

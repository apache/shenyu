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
import reactor.netty.tcp.SslProvider;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.time.Instant;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;

/**
 * Test cases for {@link CertificateActivation}, {@link SslCrtAndKeyFile}, and {@link SslCrtAndKeyStream}.
 */
final class CertificateActivationTest {

    private static final String CERTIFICATE_CHAIN = "/ssl/localhost-cert.pem";

    private static final String PRIVATE_KEY = "/ssl/localhost-key.pem";

    private static final Instant VALIDATION_TIME = Instant.parse("2030-01-01T00:00:00Z");

    @Test
    void testToProviderAndSnapshotProjection() throws IOException {
        Instant loadedAt = Instant.parse("2030-01-01T01:02:03Z");
        CertificateMaterial material = new CertificateMaterial(
                "localhost",
                readResource(CERTIFICATE_CHAIN),
                readResource(PRIVATE_KEY),
                "manual-file-source",
                loadedAt);
        ValidatedCertificate validated = CertificateValidator.validate(material, VALIDATION_TIME);

        SslProvider provider = CertificateActivation.toProvider(validated);
        assertNotNull(provider);
        assertNotNull(provider.getSslContext());

        CertificateSnapshot projected = CertificateActivation.snapshotFor("*.gateway.local", validated);
        CertificateSnapshot original = validated.getSnapshot();
        assertEquals("*.gateway.local", projected.domain());
        assertEquals(original.subject(), projected.subject());
        assertEquals(original.issuer(), projected.issuer());
        assertEquals(original.notBefore(), projected.notBefore());
        assertEquals(original.notAfter(), projected.notAfter());
        assertEquals("manual-file-source", projected.sourceId());
        assertEquals(original.revision(), projected.revision());
        assertEquals(loadedAt, projected.loadedAt());
        assertNull(projected.lastFailure());
    }

    @Test
    void testSslCrtAndKeyFileAndStreamCarriers() {
        SslCrtAndKeyFile emptyFile = new SslCrtAndKeyFile();
        emptyFile.setDomain("api.example.com");
        emptyFile.setKeyCertChainFile("/etc/shenyu/tls.crt");
        emptyFile.setKeyFile("/etc/shenyu/tls.key");
        assertEquals("api.example.com", emptyFile.getDomain());
        assertEquals("/etc/shenyu/tls.crt", emptyFile.getKeyCertChainFile());
        assertEquals("/etc/shenyu/tls.key", emptyFile.getKeyFile());

        SslCrtAndKeyFile constructedFile = new SslCrtAndKeyFile("gw.example.com", "/tmp/cert.pem", "/tmp/key.pem");
        assertEquals("gw.example.com", constructedFile.getDomain());
        assertEquals("/tmp/cert.pem", constructedFile.getKeyCertChainFile());
        assertEquals("/tmp/key.pem", constructedFile.getKeyFile());

        SslCrtAndKeyStream emptyStream = new SslCrtAndKeyStream();
        assertNull(emptyStream.getDomain());
        assertNull(emptyStream.getKeyCertChainInputStream());
        assertNull(emptyStream.getKeyInputStream());

        InputStream certStream = new ByteArrayInputStream("cert".getBytes(StandardCharsets.UTF_8));
        InputStream keyStream = new ByteArrayInputStream("key".getBytes(StandardCharsets.UTF_8));
        SslCrtAndKeyStream populatedStream = new SslCrtAndKeyStream("stream.example.com", certStream, keyStream);
        assertEquals("stream.example.com", populatedStream.getDomain());
        assertSame(certStream, populatedStream.getKeyCertChainInputStream());
        assertSame(keyStream, populatedStream.getKeyInputStream());
    }

    private static byte[] readResource(final String resourcePath) throws IOException {
        try (InputStream stream = CertificateActivationTest.class.getResourceAsStream(resourcePath)) {
            assertNotNull(stream, "Missing test resource: " + resourcePath);
            return stream.readAllBytes();
        }
    }
}

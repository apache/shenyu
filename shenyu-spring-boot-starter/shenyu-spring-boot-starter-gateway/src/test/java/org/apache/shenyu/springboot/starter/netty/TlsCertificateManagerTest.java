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

package org.apache.shenyu.springboot.starter.netty;

import io.netty.util.concurrent.ImmediateEventExecutor;
import io.netty.util.concurrent.Promise;
import org.apache.shenyu.common.config.ssl.FileCertificateSource;
import org.apache.shenyu.common.config.ssl.ShenyuSniAsyncMapping;
import org.apache.shenyu.common.config.ssl.SslCrtAndKeyFile;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import reactor.netty.tcp.SslProvider;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.KeyPairGenerator;
import java.security.NoSuchAlgorithmException;
import java.security.PrivateKey;
import java.util.Base64;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test case for {@link TlsCertificateManager} and {@link FileCertificateReloader}.
 */
class TlsCertificateManagerTest {

    private static final String DOMAIN = "localhost";

    private Path chainFile;

    private Path keyFile;

    private ShenyuSniAsyncMapping mapping;

    private TlsCertificateCatalog catalog;

    private TlsCertificateManager manager;

    private FileCertificateReloader reloader;

    @BeforeEach
    void setUp(@TempDir final Path directory) throws IOException {
        chainFile = directory.resolve("cert.pem");
        keyFile = directory.resolve("key.pem");
        Files.write(chainFile, readResource("/ssl/localhost-cert.pem"));
        Files.write(keyFile, readResource("/ssl/localhost-key.pem"));
        mapping = new ShenyuSniAsyncMapping();
        catalog = new TlsCertificateCatalog();
        manager = new TlsCertificateManager(mapping, catalog);
        FileCertificateSource source = new FileCertificateSource(DOMAIN, chainFile.toString(), keyFile.toString());
        reloader = new FileCertificateReloader(0, List.of(source), manager);
    }

    @Test
    void shouldActivateAValidCertificate() {
        manager.activate(manager.validate(certificate()));

        assertNotNull(resolve());
        assertEquals("CN=localhost", catalog.snapshot(DOMAIN).orElseThrow().subject());
    }

    @Test
    void shouldNotRebuildAnUnchangedRevision() {
        manager.activate(manager.validate(certificate()));
        SslProvider before = resolve();
        reloader.reload();
        assertSame(before, resolve());
    }

    @Test
    void shouldReplaceTheProviderWhenContentChanges() throws IOException {
        manager.activate(manager.validate(certificate()));
        SslProvider before = resolve();

        Files.write(chainFile, appendComment(readResource("/ssl/localhost-cert.pem"), 0));

        reloader.reload();

        assertNotSame(before, resolve());
        assertNotNull(catalog.snapshot(DOMAIN).orElseThrow());
    }

    @Test
    void shouldKeepTheServingProviderWhenTheKeyDoesNotMatch() throws IOException {
        manager.activate(manager.validate(certificate()));
        SslProvider before = resolve();

        Files.write(keyFile, generateRsaKey());

        reloader.reload();

        assertSame(before, resolve());
        assertTrue(catalog.snapshot(DOMAIN).orElseThrow().lastFailure().contains("private key"));
    }

    @Test
    void shouldServeAProviderWhileRotationIsInFlight() throws Exception {
        manager.activate(manager.validate(certificate()));
        AtomicReference<Throwable> failure = new AtomicReference<>();
        Thread handshakes = new Thread(() -> {
            for (int request = 0; request < 200; request++) {
                Promise<SslProvider> promise = ImmediateEventExecutor.INSTANCE.newPromise();
                if (Objects.isNull(mapping.map(DOMAIN, promise).getNow())) {
                    failure.set(new AssertionError("No provider was available during rotation"));
                    return;
                }
            }
        });
        handshakes.start();
        for (int rotation = 0; rotation < 20; rotation++) {
            Files.write(chainFile, appendComment(readResource("/ssl/localhost-cert.pem"), rotation));
            reloader.reload();
        }
        handshakes.join();
        assertNull(failure.get());
        assertNotNull(resolve());
    }

    @Test
    void shouldKeepTheServingProviderWhenTheSourceIsUnavailable() throws IOException {
        manager.activate(manager.validate(certificate()));
        SslProvider before = resolve();

        Files.delete(keyFile);

        reloader.reload();

        assertSame(before, resolve());
        assertNotNull(catalog.snapshot(DOMAIN).orElseThrow().lastFailure());
    }

    private SslCrtAndKeyFile certificate() {
        return new SslCrtAndKeyFile(DOMAIN, chainFile.toString(), keyFile.toString());
    }

    private SslProvider resolve() {
        Promise<SslProvider> promise = ImmediateEventExecutor.INSTANCE.newPromise();
        return mapping.map(DOMAIN, promise).getNow();
    }

    private static byte[] appendComment(final byte[] content, final int rotation) {
        return (new String(content, StandardCharsets.US_ASCII) + "# rotated " + rotation + "\n").getBytes(StandardCharsets.US_ASCII);
    }

    private static byte[] readResource(final String path) throws IOException {
        try (InputStream input = TlsCertificateManagerTest.class.getResourceAsStream(path)) {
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

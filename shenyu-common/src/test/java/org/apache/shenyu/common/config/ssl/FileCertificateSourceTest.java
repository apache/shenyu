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
import org.junit.jupiter.api.io.TempDir;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;

/**
 * Test case for {@link FileCertificateSource}.
 */
class FileCertificateSourceTest {

    private static final String CERTIFICATE_CHAIN = "/ssl/localhost-cert.pem";

    private static final String PRIVATE_KEY = "/ssl/localhost-key.pem";

    @Test
    void shouldReuseRevisionForUnchangedContent(@TempDir final Path directory) throws IOException {
        Path chain = directory.resolve("cert.pem");
        Path key = directory.resolve("key.pem");
        Files.write(chain, readResource(CERTIFICATE_CHAIN));
        Files.write(key, readResource(PRIVATE_KEY));
        FileCertificateSource source = new FileCertificateSource("localhost", chain.toString(), key.toString());

        CertificateMaterial first = source.load();
        CertificateMaterial second = source.load();

        assertEquals(first.getRevision(), second.getRevision());
        assertEquals("localhost", first.getDomain());
        assertNotNull(source.id());
    }

    @Test
    void shouldChangeRevisionWhenContentChanges(@TempDir final Path directory) throws IOException {
        Path chain = directory.resolve("cert.pem");
        Path key = directory.resolve("key.pem");
        Files.write(chain, readResource(CERTIFICATE_CHAIN));
        Files.write(key, readResource(PRIVATE_KEY));
        FileCertificateSource source = new FileCertificateSource("localhost", chain.toString(), key.toString());
        String before = source.load().getRevision();

        Files.write(chain, (new String(readResource(CERTIFICATE_CHAIN), StandardCharsets.US_ASCII) + "\n").getBytes(StandardCharsets.US_ASCII));

        assertNotEquals(before, source.load().getRevision());
    }

    private static byte[] readResource(final String path) throws IOException {
        try (InputStream input = FileCertificateSourceTest.class.getResourceAsStream(path)) {
            assertNotNull(input, "Missing test resource " + path);
            return input.readAllBytes();
        }
    }
}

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

import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Instant;

/**
 * A certificate source backed by a PEM certificate-chain file and a PEM private-key file.
 *
 * <p>The source reads both files on every {@link #load()} call so a caller can detect a replacement
 * by comparing {@link CertificateMaterial#getRevision()}.</p>
 */
public final class FileCertificateSource implements CertificateSource {

    private static final String SOURCE_PREFIX = "file:";

    private final String domain;

    private final Path certificateChainPath;

    private final Path privateKeyPath;

    private final String sourceId;

    /**
     * Instantiates a new file certificate source.
     *
     * @param domain the host pattern the certificate serves
     * @param certificateChainFile the PEM certificate-chain file
     * @param privateKeyFile the PEM private-key file
     */
    public FileCertificateSource(final String domain, final String certificateChainFile, final String privateKeyFile) {
        this.domain = domain;
        this.certificateChainPath = Path.of(certificateChainFile);
        this.privateKeyPath = Path.of(privateKeyFile);
        this.sourceId = SOURCE_PREFIX + this.certificateChainPath + "," + this.privateKeyPath;
    }

    @Override
    public String id() {
        return sourceId;
    }

    /**
     * Get the host pattern this source serves.
     *
     * @return the host pattern
     */
    public String getDomain() {
        return domain;
    }

    @Override
    public CertificateMaterial load() throws IOException {
        return new CertificateMaterial(domain, readAll(certificateChainPath), readAll(privateKeyPath), sourceId, Instant.now());
    }

    private static byte[] readAll(final Path path) throws IOException {
        try (InputStream input = Files.newInputStream(path)) {
            return input.readAllBytes();
        }
    }
}

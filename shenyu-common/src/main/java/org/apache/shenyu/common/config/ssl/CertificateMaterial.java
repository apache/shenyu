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

import java.security.MessageDigest;
import java.security.NoSuchAlgorithmException;
import java.time.Instant;
import java.util.HexFormat;
import java.util.Objects;

/**
 * Immutable certificate chain and private-key material produced by a {@link CertificateSource}.
 *
 * <p>The private key is held only so that the caller can build the server context; it must never be
 * logged, serialized into configuration exports or included in diagnostics. Two materials with the
 * same chain and key have the same {@link #getRevision() revision}, which identifies one source
 * revision without exposing its content.</p>
 */
public final class CertificateMaterial {

    private static final String DIGEST_ALGORITHM = "SHA-256";

    private final String domain;

    private final byte[] certificateChain;

    private final byte[] privateKey;

    private final String sourceId;

    private final Instant loadedAt;

    private final String revision;

    /**
     * Instantiates a new certificate material.
     *
     * @param domain the host pattern the material serves
     * @param certificateChain the PEM encoded certificate chain
     * @param privateKey the PEM encoded private key
     * @param sourceId the identifier of the source that produced the material
     * @param loadedAt the instant the material was read
     */
    public CertificateMaterial(final String domain, final byte[] certificateChain, final byte[] privateKey,
                               final String sourceId, final Instant loadedAt) {
        this.domain = Objects.requireNonNull(domain, "domain");
        this.certificateChain = Objects.requireNonNull(certificateChain, "certificateChain").clone();
        this.privateKey = Objects.requireNonNull(privateKey, "privateKey").clone();
        this.sourceId = Objects.requireNonNull(sourceId, "sourceId");
        this.loadedAt = Objects.requireNonNull(loadedAt, "loadedAt");
        this.revision = computeRevision(this.certificateChain, this.privateKey);
    }

    /**
     * Get the host pattern.
     *
     * @return the host pattern
     */
    public String getDomain() {
        return domain;
    }

    /**
     * Get a copy of the PEM encoded certificate chain.
     *
     * @return the certificate chain bytes
     */
    public byte[] getCertificateChain() {
        return certificateChain.clone();
    }

    /**
     * Get a copy of the PEM encoded private key. The caller owns the returned array.
     *
     * @return the private key bytes
     */
    public byte[] getPrivateKey() {
        return privateKey.clone();
    }

    /**
     * Get the source identifier.
     *
     * @return the source identifier
     */
    public String getSourceId() {
        return sourceId;
    }

    /**
     * Get the instant the material was read.
     *
     * @return the load instant
     */
    public Instant getLoadedAt() {
        return loadedAt;
    }

    /**
     * Get the content revision.
     *
     * @return the lowercase hexadecimal SHA-256 of the chain and key
     */
    public String getRevision() {
        return revision;
    }

    @Override
    public String toString() {
        return "CertificateMaterial{domain='" + domain + "', sourceId='" + sourceId + "', revision='" + revision + "'}";
    }

    private static String computeRevision(final byte[] certificateChain, final byte[] privateKey) {
        try {
            MessageDigest digest = MessageDigest.getInstance(DIGEST_ALGORITHM);
            digest.update(certificateChain);
            digest.update((byte) 0);
            digest.update(privateKey);
            return HexFormat.of().formatHex(digest.digest());
        } catch (NoSuchAlgorithmException e) {
            throw new IllegalStateException(DIGEST_ALGORITHM + " is not available", e);
        }
    }
}

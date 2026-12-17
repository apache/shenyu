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

import java.security.cert.X509Certificate;
import java.util.List;
import java.util.Objects;

/**
 * Certificate material that passed validation and can serve new TLS handshakes.
 *
 * <p>Only {@link CertificateValidator} creates instances. The private key stays accessible so the
 * gateway can build its server context from the same bytes that were validated, which removes a
 * re-read window between validation and activation.</p>
 */
public final class ValidatedCertificate {

    private final CertificateMaterial material;

    private final List<X509Certificate> chain;

    private final CertificateSnapshot snapshot;

    ValidatedCertificate(final CertificateMaterial material, final List<X509Certificate> chain, final CertificateSnapshot snapshot) {
        this.material = Objects.requireNonNull(material);
        this.chain = List.copyOf(chain);
        this.snapshot = Objects.requireNonNull(snapshot);
    }

    /**
     * Get the host pattern.
     *
     * @return the host pattern
     */
    public String getDomain() {
        return material.getDomain();
    }

    /**
     * Get a copy of the validated PEM certificate chain.
     *
     * @return the certificate chain bytes
     */
    public byte[] getCertificateChain() {
        return material.getCertificateChain();
    }

    /**
     * Get a copy of the validated PEM private key.
     *
     * @return the private key bytes
     */
    public byte[] getPrivateKey() {
        return material.getPrivateKey();
    }

    /**
     * Get the parsed certificate chain, leaf first.
     *
     * @return the parsed chain
     */
    public List<X509Certificate> getChain() {
        return chain;
    }

    /**
     * Get the payload-free metadata.
     *
     * @return the certificate snapshot
     */
    public CertificateSnapshot getSnapshot() {
        return snapshot;
    }
}

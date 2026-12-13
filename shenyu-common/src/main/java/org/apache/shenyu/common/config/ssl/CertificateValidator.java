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

import java.io.ByteArrayInputStream;
import java.security.cert.Certificate;
import java.security.cert.CertificateException;
import java.security.cert.CertificateFactory;
import java.security.cert.X509Certificate;
import java.time.Instant;
import java.util.Collection;
import java.util.List;

/**
 * Validates certificate material before it can serve new TLS handshakes.
 *
 * <p>The checks are independent of the source: the chain must parse, the leaf must be inside its
 * validity window at the reference instant, and the private key must belong to the leaf. The last
 * check runs an in-memory handshake with the same parser and provider the gateway uses, so a key
 * format accepted by the runtime is accepted here and a mismatched key fails here rather than at the
 * next client handshake.</p>
 */
public final class CertificateValidator {

    private static final String CERTIFICATE_TYPE = "X.509";

    private CertificateValidator() {
    }

    /**
     * Validate material at the reference instant.
     *
     * @param material the material read from a source
     * @param now the reference instant for the validity window
     * @return the validated certificate
     * @throws CertificateValidationException when any check fails
     */
    public static ValidatedCertificate validate(final CertificateMaterial material, final Instant now) {
        List<X509Certificate> chain = parseChain(material);
        X509Certificate leaf = chain.get(0);
        checkValidity(material.getDomain(), leaf, now);
        CertificateKeyProver.prove(material.getCertificateChain(), material.getPrivateKey());
        CertificateSnapshot snapshot = new CertificateSnapshot(material.getDomain(),
                leaf.getSubjectX500Principal().getName(),
                leaf.getIssuerX500Principal().getName(),
                leaf.getNotBefore().toInstant(),
                leaf.getNotAfter().toInstant(),
                material.getSourceId(),
                material.getRevision(),
                material.getLoadedAt(),
                null);
        return new ValidatedCertificate(material, chain, snapshot);
    }

    private static List<X509Certificate> parseChain(final CertificateMaterial material) {
        try {
            CertificateFactory factory = CertificateFactory.getInstance(CERTIFICATE_TYPE);
            Collection<? extends Certificate> certificates = factory.generateCertificates(
                    new ByteArrayInputStream(material.getCertificateChain()));
            if (certificates.isEmpty()) {
                throw new CertificateValidationException("The certificate chain is empty for domain " + material.getDomain());
            }
            return certificates.stream().map(X509Certificate.class::cast).toList();
        } catch (CertificateException e) {
            throw new CertificateValidationException("The certificate chain cannot be parsed for domain " + material.getDomain(), e);
        }
    }

    private static void checkValidity(final String domain, final X509Certificate leaf, final Instant now) {
        if (now.isBefore(leaf.getNotBefore().toInstant())) {
            throw new CertificateValidationException("The certificate is not valid yet for domain " + domain);
        }
        if (now.isAfter(leaf.getNotAfter().toInstant())) {
            throw new CertificateValidationException("The certificate has expired for domain " + domain);
        }
    }
}

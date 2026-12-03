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

import org.apache.shenyu.common.config.ssl.CertificateActivation;
import org.apache.shenyu.common.config.ssl.CertificateMaterial;
import org.apache.shenyu.common.config.ssl.CertificateSource;
import org.apache.shenyu.common.config.ssl.CertificateValidationException;
import org.apache.shenyu.common.config.ssl.CertificateValidator;
import org.apache.shenyu.common.config.ssl.FileCertificateSource;
import org.apache.shenyu.common.config.ssl.ShenyuSniAsyncMapping;
import org.apache.shenyu.common.config.ssl.SslCrtAndKeyFile;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;
import org.apache.shenyu.common.config.ssl.ValidatedCertificate;
import org.apache.shenyu.common.exception.ShenyuException;

import java.io.IOException;
import java.time.Instant;
import java.util.Objects;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.ConcurrentMap;

/**
 * Validates certificate sources and activates their providers on the gateway SNI mapping.
 *
 * <p>Startup and rotation share this component so both use the same validation and activation
 * path. A source revision that was already activated is not rebuilt, and a rejected replacement
 * never removes the provider that is currently serving new handshakes.</p>
 */
public final class TlsCertificateManager {

    private final ShenyuSniAsyncMapping shenyuSniAsyncMapping;

    private final TlsCertificateCatalog catalog;

    private final ConcurrentMap<String, String> appliedRevisions = new ConcurrentHashMap<>();

    /**
     * Instantiates a new TLS certificate manager.
     *
     * @param shenyuSniAsyncMapping the gateway SNI mapping
     * @param catalog the active certificate catalog
     */
    public TlsCertificateManager(final ShenyuSniAsyncMapping shenyuSniAsyncMapping, final TlsCertificateCatalog catalog) {
        this.shenyuSniAsyncMapping = Objects.requireNonNull(shenyuSniAsyncMapping);
        this.catalog = Objects.requireNonNull(catalog);
    }

    /**
     * Read and validate one configured certificate file pair.
     *
     * @param certificate the configured certificate
     * @return the validated certificate
     */
    public ValidatedCertificate validate(final SslCrtAndKeyFile certificate) {
        try {
            CertificateMaterial material = new FileCertificateSource(certificate.getDomain(),
                    certificate.getKeyCertChainFile(), certificate.getKeyFile()).load();
            return CertificateValidator.validate(material, Instant.now());
        } catch (IOException e) {
            throw new ShenyuException("Cannot read the TLS certificate for domain " + certificate.getDomain(), e);
        }
    }

    /**
     * Read and validate the server default certificate, failing with context when it is unusable.
     *
     * @param certificate the configured default certificate
     * @return the validated certificate
     */
    public ValidatedCertificate validateOrFail(final SslCrtAndKeyFile certificate) {
        try {
            return validate(certificate);
        } catch (ShenyuException e) {
            throw new ShenyuException("The default TLS certificate for domain " + certificate.getDomain()
                    + " is unusable: " + e.getMessage(), e);
        }
    }

    /**
     * Activate a validated certificate for new handshakes and record it in the catalog.
     *
     * @param certificate the validated certificate
     */
    public void activate(final ValidatedCertificate certificate) {
        shenyuSniAsyncMapping.addSslProvider(certificate.getDomain(), CertificateActivation.toProvider(certificate));
        catalog.register(CertificateActivation.snapshotFor(certificate.getDomain(), certificate));
        appliedRevisions.put(certificate.getDomain(), certificate.getSnapshot().revision());
    }

    /**
     * Re-read a source and activate it only when its revision changed.
     *
     * <p>A source that cannot be read or validated leaves the active provider untouched and records
     * one bounded failure on the catalog entry.</p>
     *
     * @param domain the host pattern the source serves
     * @param source the source to re-read
     * @return true when a new revision was activated
     */
    public boolean refresh(final String domain, final CertificateSource source) {
        CertificateMaterial material;
        try {
            material = source.load();
        } catch (IOException e) {
            recordFailure(domain, "The certificate source cannot be read");
            throw new ShenyuException("Cannot read the TLS certificate source " + source.id(), e);
        }
        if (material.getRevision().equals(appliedRevisions.get(domain))) {
            return false;
        }
        try {
            ValidatedCertificate validated = CertificateValidator.validate(material, Instant.now());
            activate(validated);
            return true;
        } catch (CertificateValidationException e) {
            recordFailure(domain, e.getMessage());
            throw e;
        }
    }

    private void recordFailure(final String domain, final String reason) {
        catalog.recordFailure(domain, reason);
    }
}

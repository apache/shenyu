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

import org.apache.shenyu.common.config.ssl.CertificateMaterial;
import org.apache.shenyu.common.config.ssl.CertificateValidator;
import org.apache.shenyu.common.config.ssl.FileCertificateSource;
import org.apache.shenyu.common.config.ssl.ShenyuSniAsyncMapping;
import org.apache.shenyu.common.config.ssl.SslCrtAndKeyFile;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;
import org.apache.shenyu.common.config.ssl.ValidatedCertificate;
import org.apache.shenyu.common.exception.ShenyuException;
import reactor.netty.tcp.SslProvider;
import reactor.netty.tcp.TcpSslContextSpec;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.time.Instant;
import java.util.Objects;

/**
 * Validates certificate sources and activates their providers on the gateway SNI mapping.
 *
 * <p>Startup activation goes through this component so configuration, validation and provider
 * construction use the same path.</p>
 */
public final class TlsCertificateManager {

    private final ShenyuSniAsyncMapping shenyuSniAsyncMapping;

    private final TlsCertificateCatalog catalog;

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
        TcpSslContextSpec sslContextSpec = TcpSslContextSpec.forServer(
                new ByteArrayInputStream(certificate.getCertificateChain()),
                new ByteArrayInputStream(certificate.getPrivateKey()));
        shenyuSniAsyncMapping.addSslProvider(certificate.getDomain(), SslProvider.builder().sslContext(sslContextSpec).build());
        catalog.register(certificate.getSnapshot());
    }
}

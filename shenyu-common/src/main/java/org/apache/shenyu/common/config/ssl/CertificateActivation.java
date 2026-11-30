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

import reactor.netty.tcp.SslProvider;
import reactor.netty.tcp.TcpSslContextSpec;

import java.io.ByteArrayInputStream;

/**
 * Builds the gateway SNI provider and catalog snapshot from validated certificate material.
 *
 * <p>Startup activation, file rotation and Kubernetes Secret rotation share this helper so a
 * validated certificate is published the same way from every source.</p>
 */
public final class CertificateActivation {

    private CertificateActivation() {
    }

    /**
     * Build a server provider from the validated bytes.
     *
     * @param certificate the validated certificate
     * @return the SNI provider
     */
    public static SslProvider toProvider(final ValidatedCertificate certificate) {
        TcpSslContextSpec sslContextSpec = TcpSslContextSpec.forServer(
                new ByteArrayInputStream(certificate.getCertificateChain()),
                new ByteArrayInputStream(certificate.getPrivateKey()));
        return SslProvider.builder().sslContext(sslContextSpec).build();
    }

    /**
     * Project the validated certificate onto a host pattern for the catalog.
     *
     * @param domain the host pattern
     * @param certificate the validated certificate
     * @return the catalog snapshot for the host pattern
     */
    public static CertificateSnapshot snapshotFor(final String domain, final ValidatedCertificate certificate) {
        CertificateSnapshot snapshot = certificate.getSnapshot();
        return new CertificateSnapshot(domain, snapshot.subject(), snapshot.issuer(), snapshot.notBefore(),
                snapshot.notAfter(), snapshot.sourceId(), snapshot.revision(), snapshot.loadedAt(), snapshot.lastFailure());
    }
}

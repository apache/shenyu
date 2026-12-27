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

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.security.cert.CertificateFactory;
import java.security.cert.X509Certificate;
import java.util.Set;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test case for {@link CertificateHosts}.
 */
class CertificateHostsTest {

    private static final String CERTIFICATE_CHAIN = "/ssl/localhost-cert.pem";

    @Test
    void shouldReadCommonNameWhenNoSubjectAlternativeName() throws Exception {
        X509Certificate certificate = leaf();

        Set<String> hosts = CertificateHosts.of(certificate);

        assertFalse(hosts.isEmpty());
        assertTrue(hosts.contains("localhost"));
    }

    @Test
    void shouldMatchExactAndWildcardHostNames() {
        Set<String> hosts = Set.of("api.example.com", "*.shenyu.apache.org");

        assertTrue(CertificateHosts.matches(hosts, "api.example.com"));
        assertTrue(CertificateHosts.matches(hosts, "gw.shenyu.apache.org"));
        assertFalse(CertificateHosts.matches(hosts, "a.b.shenyu.apache.org"));
        assertFalse(CertificateHosts.matches(hosts, "other.example.com"));
    }

    @Test
    void shouldMatchNamesLiterallyAndCaseInsensitively() {
        assertTrue(CertificateHosts.matches("api.example.com", "API.Example.COM"));
        assertTrue(CertificateHosts.matches("a+b.example.com", "a+b.example.com"));
        assertFalse(CertificateHosts.matches("a+b.example.com", "aab.example.com"));
        assertFalse(CertificateHosts.matches("ex$ample.com", "example.com"));
        assertTrue(CertificateHosts.matches("bad[regex.com", "bad[regex.com"));
        assertTrue(CertificateHosts.matches("*.Ex+ample.com", "api.ex+ample.com"));
    }

    private static X509Certificate leaf() throws Exception {
        try (InputStream input = CertificateHostsTest.class.getResourceAsStream(CERTIFICATE_CHAIN)) {
            assertNotNull(input, "Missing test resource " + CERTIFICATE_CHAIN);
            CertificateFactory factory = CertificateFactory.getInstance("X.509");
            return (X509Certificate) factory.generateCertificate(new ByteArrayInputStream(input.readAllBytes()));
        } catch (IOException e) {
            throw new IllegalStateException(e);
        }
    }
}

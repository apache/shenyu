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

package org.apache.shenyu.web.metrics;

import io.micrometer.core.instrument.Gauge;
import io.micrometer.core.instrument.simple.SimpleMeterRegistry;
import org.apache.shenyu.common.config.ssl.CertificateSnapshot;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;
import org.junit.jupiter.api.Test;

import java.time.Instant;

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test case for {@link TlsCertificateMetrics}.
 */
class TlsCertificateMetricsTest {

    private static final String EXPIRY_METRIC = "shenyu.tls.certificate.expiry.seconds";

    @Test
    void shouldPublishExpiryForRegisteredDomains() {
        SimpleMeterRegistry registry = new SimpleMeterRegistry();
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        TlsCertificateMetrics metrics = new TlsCertificateMetrics(catalog, registry);
        try {
            catalog.register(new CertificateSnapshot("localhost", "CN=localhost", "CN=localhost",
                    Instant.now().minusSeconds(60), Instant.now().plusSeconds(3600),
                    "test-source", "revision", Instant.now(), null));

            Gauge gauge = registry.find(EXPIRY_METRIC).tag("domain", "localhost").gauge();

            assertNotNull(gauge);
            assertTrue(gauge.value() > 3500 && gauge.value() <= 3600);
        } finally {
            metrics.close();
        }
    }

    @Test
    void shouldRemoveGaugesForInactiveDomains() {
        SimpleMeterRegistry registry = new SimpleMeterRegistry();
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        TlsCertificateMetrics metrics = new TlsCertificateMetrics(catalog, registry);
        try {
            catalog.register(new CertificateSnapshot("gone.example.com", "CN=gone.example.com", "CN=gone.example.com",
                    Instant.now(), Instant.now().plusSeconds(60), "test-source", "revision", Instant.now(), null));
            assertNotNull(registry.find(EXPIRY_METRIC).tag("domain", "gone.example.com").gauge());

            catalog.remove("gone.example.com");

            assertNull(registry.find(EXPIRY_METRIC).tag("domain", "gone.example.com").gauge());
        } finally {
            metrics.close();
        }
    }

    @Test
    void shouldIgnoreCatalogChangesWithoutRegistry() {
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        TlsCertificateMetrics metrics = new TlsCertificateMetrics(catalog, null);
        try {
            assertDoesNotThrow(() -> catalog.register(new CertificateSnapshot("localhost", "CN=localhost", "CN=localhost",
                    Instant.now(), Instant.now().plusSeconds(60), "test-source", "revision", Instant.now(), null)));
        } finally {
            metrics.close();
        }
    }
}

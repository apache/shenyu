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

package org.apache.shenyu.web.diagnostics;

import com.google.gson.JsonParser;
import org.apache.shenyu.common.config.ssl.CertificateSnapshot;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;
import org.junit.jupiter.api.Test;

import java.nio.charset.StandardCharsets;
import java.time.Instant;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test case for {@link TlsCertificateCollector}.
 */
class TlsCertificateCollectorTest {

    @Test
    void shouldReportActiveCertificatesWithoutKeyMaterial() {
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        catalog.register(new CertificateSnapshot("localhost", "CN=localhost", "CN=localhost",
                Instant.parse("2026-01-01T00:00:00Z"), Instant.parse("2036-01-01T00:00:00Z"),
                "file:/tmp/cert.pem,/tmp/key.pem", "revision", Instant.parse("2026-02-01T00:00:00Z"), null));
        TlsCertificateCollector collector = new TlsCertificateCollector(catalog);

        DiagnosticSection section = collector.collect(new DiagnosticBudget(1000, 4096));

        assertEquals(SectionStatus.OK, section.getStatus());
        String content = new String(section.getContent(), StandardCharsets.UTF_8);
        assertEquals(1, JsonParser.parseString(content).getAsJsonArray().size());
        assertFalse(content.contains("PRIVATE KEY"));
        assertFalse(content.contains("BEGIN"));
        assertTrue(content.contains("localhost"));
    }

    @Test
    void shouldBeUnsupportedWithoutCatalog() {
        TlsCertificateCollector collector = new TlsCertificateCollector(null);

        DiagnosticSection section = collector.collect(new DiagnosticBudget(1000, 4096));

        assertEquals(SectionStatus.UNSUPPORTED, section.getStatus());
    }

    @Test
    void shouldTruncateWhenBudgetIsTooSmall() {
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        catalog.register(new CertificateSnapshot("localhost", "CN=localhost", "CN=localhost",
                Instant.parse("2026-01-01T00:00:00Z"), Instant.parse("2036-01-01T00:00:00Z"),
                "file", "revision", Instant.parse("2026-02-01T00:00:00Z"), null));
        TlsCertificateCollector collector = new TlsCertificateCollector(catalog);

        assertEquals(SectionStatus.TRUNCATED, collector.collect(new DiagnosticBudget(1000, 32)).getStatus());
        assertEquals(0, collector.collect(new DiagnosticBudget(1000, 1)).getSizeBytes());
    }
}

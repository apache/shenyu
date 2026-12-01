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

import java.time.Instant;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Test case for {@link TlsCertificateCatalog}.
 */
class TlsCertificateCatalogTest {

    @Test
    void shouldOrderSnapshotsByDomain() {
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        catalog.register(snapshot("b.example.com", Instant.parse("2030-01-01T00:00:00Z")));
        catalog.register(snapshot("a.example.com", Instant.parse("2030-01-01T00:00:00Z")));

        List<CertificateSnapshot> snapshots = catalog.snapshots();

        assertEquals(2, snapshots.size());
        assertEquals("a.example.com", snapshots.get(0).domain());
        assertEquals("b.example.com", snapshots.get(1).domain());
    }

    @Test
    void shouldReplaceAndRemoveByDomain() {
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        catalog.register(snapshot("a.example.com", Instant.parse("2030-01-01T00:00:00Z")));
        catalog.register(snapshot("a.example.com", Instant.parse("2031-01-01T00:00:00Z")));

        assertEquals(1, catalog.snapshots().size());
        assertEquals(Instant.parse("2031-01-01T00:00:00Z"), catalog.snapshots().get(0).notAfter());

        catalog.remove("a.example.com");

        assertTrue(catalog.snapshots().isEmpty());
        assertTrue(Double.isNaN(catalog.secondsToExpiry("a.example.com")));
    }

    @Test
    void shouldNotifyListenersOnChangeOnly() {
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        AtomicInteger notifications = new AtomicInteger();
        catalog.addListener(notifications::incrementAndGet);

        catalog.register(snapshot("a.example.com", Instant.parse("2030-01-01T00:00:00Z")));
        catalog.remove("absent.example.com");
        catalog.remove("a.example.com");

        assertEquals(2, notifications.get());
    }

    @Test
    void shouldSurviveAFailingListener() {
        TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        catalog.addListener(() -> {
            throw new IllegalStateException("listener failure");
        });
        catalog.register(snapshot("a.example.com", Instant.parse("2030-01-01T00:00:00Z")));

        assertEquals(1, catalog.snapshots().size());
    }

    private static CertificateSnapshot snapshot(final String domain, final Instant notAfter) {
        return new CertificateSnapshot(domain, "CN=localhost", "CN=localhost",
                Instant.parse("2026-01-01T00:00:00Z"), notAfter, "test-source", "rev", Instant.parse("2026-01-01T00:00:00Z"), null);
    }
}

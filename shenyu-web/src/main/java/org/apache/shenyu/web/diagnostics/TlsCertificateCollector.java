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

import org.apache.shenyu.common.config.ssl.CertificateSnapshot;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;
import org.apache.shenyu.common.utils.GsonUtils;

import java.io.ByteArrayOutputStream;
import java.nio.charset.StandardCharsets;
import java.time.Instant;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.TimeUnit;

/**
 * Active gateway certificates in a bounded UTF-8 JSON array. No key material or certificate bytes.
 */
final class TlsCertificateCollector implements SectionCollector {

    private static final String NAME = "tls-certificates";

    private final TlsCertificateCatalog catalog;

    TlsCertificateCollector(final TlsCertificateCatalog catalog) {
        this.catalog = catalog;
    }

    @Override
    public String name() {
        return NAME;
    }

    @Override
    public DiagnosticSection collect(final DiagnosticBudget budget) {
        long observedAt = System.currentTimeMillis();
        if (Objects.isNull(catalog)) {
            return DiagnosticSection.of(NAME, SectionStatus.UNSUPPORTED, observedAt, 0L, "TLS certificates unavailable");
        }
        final long start = System.nanoTime();
        List<CertificateSnapshot> snapshots = catalog.snapshots();
        if (budget.maxBytes() < 2) {
            return DiagnosticSection.truncated(NAME, observedAt, 0L, new byte[0], "No space for a certificate row");
        }
        ByteArrayOutputStream bytes = new ByteArrayOutputStream();
        bytes.write('[');
        Instant now = Instant.now();
        boolean complete = true;
        for (CertificateSnapshot snapshot : snapshots) {
            if (budget.shouldStop()) {
                complete = false;
                break;
            }
            byte[] row = GsonUtils.getInstance().toJson(toRow(snapshot, now)).getBytes(StandardCharsets.UTF_8);
            int separator = bytes.size() == 1 ? 0 : 1;
            if (row.length + separator >= budget.maxBytes() - bytes.size()) {
                complete = false;
                break;
            }
            if (separator > 0) {
                bytes.write(',');
            }
            bytes.writeBytes(row);
        }
        bytes.write(']');
        long duration = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - start);
        return complete ? DiagnosticSection.ok(NAME, observedAt, duration, bytes.toByteArray())
                : DiagnosticSection.truncated(NAME, observedAt, duration, bytes.toByteArray(), "Partial TLS certificate catalog");
    }

    private static Map<String, Object> toRow(final CertificateSnapshot snapshot, final Instant now) {
        Map<String, Object> row = new LinkedHashMap<>();
        row.put("domain", snapshot.domain());
        row.put("subject", snapshot.subject());
        row.put("issuer", snapshot.issuer());
        row.put("notBefore", snapshot.notBefore().toString());
        row.put("notAfter", snapshot.notAfter().toString());
        row.put("sourceId", snapshot.sourceId());
        row.put("revision", snapshot.revision());
        row.put("loadedAt", snapshot.loadedAt().toString());
        row.put("secondsToExpiry", snapshot.secondsToExpiry(now));
        if (Objects.nonNull(snapshot.lastFailure())) {
            row.put("lastFailure", snapshot.lastFailure());
        }
        return row;
    }
}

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
import io.micrometer.core.instrument.MeterRegistry;
import org.apache.shenyu.common.config.ssl.CertificateSnapshot;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;

import java.util.HashSet;
import java.util.Objects;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;

/**
 * Publishes per-domain TLS certificate expiry as a Micrometer gauge.
 *
 * <p>The gauge reads the catalog on scrape, so a rotation that keeps the host pattern updates the
 * reported value without re-registering a meter. A host pattern that stops being active reports
 * {@code NaN}. Registration is bounded by the configured host patterns, not by rotation count.</p>
 */
public final class TlsCertificateMetrics implements Runnable, AutoCloseable {

    private static final String EXPIRY_METRIC = "shenyu.tls.certificate.expiry.seconds";

    private static final String DOMAIN_TAG = "domain";

    private final TlsCertificateCatalog catalog;

    private final MeterRegistry registry;

    private final Set<String> registeredDomains = ConcurrentHashMap.newKeySet();

    /**
     * Instantiates a new TLS certificate metrics publisher.
     *
     * @param catalog the certificate catalog
     * @param registry the meter registry, or null when metrics are not collected
     */
    public TlsCertificateMetrics(final TlsCertificateCatalog catalog, final MeterRegistry registry) {
        this.catalog = Objects.requireNonNull(catalog);
        this.registry = registry;
        this.catalog.addListener(this);
    }

    @Override
    public void run() {
        refresh();
    }

    /**
     * Register a gauge for every new host pattern and remove gauges for patterns that are gone.
     */
    public void refresh() {
        if (Objects.isNull(registry)) {
            return;
        }
        Set<String> activeDomains = new HashSet<>();
        for (CertificateSnapshot snapshot : catalog.snapshots()) {
            String domain = snapshot.domain();
            activeDomains.add(domain);
            if (registeredDomains.add(domain)) {
                Gauge.builder(EXPIRY_METRIC, catalog, target -> target.secondsToExpiry(domain))
                        .description("Seconds until the active TLS certificate expires, negative when expired")
                        .tag(DOMAIN_TAG, domain)
                        .register(registry);
            }
        }
        for (String domain : new HashSet<>(registeredDomains)) {
            if (!activeDomains.contains(domain)) {
                Gauge gauge = registry.find(EXPIRY_METRIC).tag(DOMAIN_TAG, domain).gauge();
                if (Objects.nonNull(gauge)) {
                    registry.remove(gauge);
                }
                registeredDomains.remove(domain);
            }
        }
    }

    @Override
    public void close() {
        catalog.removeListener(this);
    }
}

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
import io.micrometer.core.instrument.simple.SimpleMeterRegistry;
import org.apache.shenyu.common.config.ssl.CertificateSnapshot;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;
import org.junit.jupiter.api.Test;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;

import java.time.Instant;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Unit tests for {@link TlsCertificateMetricsConfiguration}.
 */
public final class TlsCertificateMetricsConfigurationTest {

    private static final String EXPIRY_METRIC = "shenyu.tls.certificate.expiry.seconds";

    @Test
    public void testRequiresBothWebServerFactoryAndSniPropertiesEnabled() {
        new ApplicationContextRunner()
                .withConfiguration(AutoConfigurations.of(TlsCertificateMetricsConfiguration.class))
                .withBean(TlsCertificateCatalog.class, TlsCertificateCatalog::new)
                .withPropertyValues("shenyu.netty.http.web-server-factory-enabled=true")
                .run(context -> assertFalse(context.containsBean("tlsCertificateMetrics")));
    }

    @Test
    public void testRefreshesInitialCatalogAndRemovesListenerOnContextClose() {
        final TlsCertificateCatalog catalog = new TlsCertificateCatalog();
        catalog.register(snapshot("api.example.com"));
        final SimpleMeterRegistry registry = new SimpleMeterRegistry();

        new ApplicationContextRunner()
                .withConfiguration(AutoConfigurations.of(TlsCertificateMetricsConfiguration.class))
                .withBean(TlsCertificateCatalog.class, () -> catalog)
                .withBean(MeterRegistry.class, () -> registry)
                .withPropertyValues(
                        "shenyu.netty.http.web-server-factory-enabled=true",
                        "shenyu.netty.http.sni.enabled=true")
                .run(context -> {
                    assertTrue(context.containsBean("tlsCertificateMetrics"));
                    Gauge initial = registry.find(EXPIRY_METRIC).tag("domain", "api.example.com").gauge();
                    assertNotNull(initial);
                });

        catalog.register(snapshot("after-close.example.com"));
        assertNull(registry.find(EXPIRY_METRIC).tag("domain", "after-close.example.com").gauge());
    }

    @Test
    public void testStartsCleanlyWithoutMeterRegistryBean() {
        new ApplicationContextRunner()
                .withConfiguration(AutoConfigurations.of(TlsCertificateMetricsConfiguration.class))
                .withBean(TlsCertificateCatalog.class, TlsCertificateCatalog::new)
                .withPropertyValues(
                        "shenyu.netty.http.web-server-factory-enabled=true",
                        "shenyu.netty.http.sni.enabled=true")
                .run(context -> assertNotNull(context.getBean(TlsCertificateMetrics.class)));
    }

    private static CertificateSnapshot snapshot(final String domain) {
        return new CertificateSnapshot(domain, "CN=" + domain, "CN=" + domain,
                Instant.now().minusSeconds(60), Instant.now().plusSeconds(3600),
                "test-source", "rev-1", Instant.now(), null);
    }
}

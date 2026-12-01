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

import io.micrometer.core.instrument.MeterRegistry;
import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.boot.autoconfigure.condition.ConditionalOnClass;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * Wires TLS certificate expiry metrics when Micrometer is present and SNI is enabled.
 */
@Configuration
@ConditionalOnClass(MeterRegistry.class)
@ConditionalOnProperty(value = {"shenyu.netty.http.web-server-factory-enabled", "shenyu.netty.http.sni.enabled"}, havingValue = "true")
public class TlsCertificateMetricsConfiguration {

    /**
     * The TLS certificate metrics publisher.
     *
     * @param catalog the certificate catalog
     * @param meterRegistry the optional meter registry
     * @return the metrics publisher
     */
    @Bean(destroyMethod = "close")
    public TlsCertificateMetrics tlsCertificateMetrics(final TlsCertificateCatalog catalog,
                                                       final ObjectProvider<MeterRegistry> meterRegistry) {
        TlsCertificateMetrics metrics = new TlsCertificateMetrics(catalog, meterRegistry.getIfAvailable());
        metrics.refresh();
        return metrics;
    }
}

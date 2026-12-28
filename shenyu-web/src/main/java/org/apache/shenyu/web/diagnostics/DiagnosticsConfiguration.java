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

import org.apache.shenyu.common.config.ssl.TlsCertificateCatalog;
import org.apache.shenyu.plugin.base.cache.DivideEligibilityEvidence;
import org.apache.shenyu.plugin.base.lifecycle.ResourceRetirementSource;
import org.apache.shenyu.web.handler.ShenyuWebHandler;
import org.springframework.beans.factory.ListableBeanFactory;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.boot.context.properties.EnableConfigurationProperties;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

import java.util.List;
import java.util.Objects;

/**
 * Wires the opt-in gateway diagnostic bundle facility.
 *
 * <p>The whole configuration is gated on {@code shenyu.diagnostics.enabled=true}; a default
 * deployment creates none of these beans and the endpoint is not registered. Collector order is
 * fixed here so the manifest lists sections deterministically.</p>
 */
@Configuration
@ConditionalOnProperty(name = "shenyu.diagnostics.enabled", havingValue = "true")
@EnableConfigurationProperties(DiagnosticProperties.class)
public class DiagnosticsConfiguration {

    /**
     * Creates the optional recorder.
     *
     * @param redactor shared digest policy
     * @return diagnostics owned by this gateway context
     */
    @Bean
    public ConfigLifecycleEvidence configLifecycleEvidence(final DiagnosticRedactor redactor) {
        return new ConfigLifecycleEvidence(redactor);
    }

    /**
     * Assemble the optional resource source without loading a transport.
     *
     * @param factory local gateway beans
     * @param evidence current boot identity
     * @param redactor shared redaction policy
     * @return resource collector
     */
    @Bean
    ResourceRetirementCollector resourceRetirementCollector(final ListableBeanFactory factory,
                                                            final ConfigLifecycleEvidence evidence, final DiagnosticRedactor redactor) {
        Class<ResourceRetirementSource> type = ResourceRetirementSource.class;
        String[] names = factory.getBeanNamesForType(type, true, false);
        Object candidate = names.length == 1 ? factory.getBean(names[0]) : null;
        ResourceRetirementSource source = candidate instanceof ResourceRetirementSource local ? local : null;
        return new ResourceRetirementCollector(source, evidence, redactor, names.length > 0 && Objects.isNull(source));
    }

    /**
     * The shared redaction policy.
     *
     * @return the redactor
     */
    @Bean
    public DiagnosticRedactor diagnosticRedactor() {
        return new DiagnosticRedactor();
    }

    /**
     * The archive writer.
     *
     * @param properties the diagnostic bounds
     * @return the writer
     */
    @Bean
    public DiagnosticBundleWriter diagnosticBundleWriter(final DiagnosticProperties properties) {
        return new DiagnosticBundleWriter(properties);
    }

    /**
     * The plugin inventory collector distinguishing installed plugins and active execution paths.
     *
     * @param webHandler            the gateway web handler
     * @param redactor              the shared redaction policy
     * @param executionPathProvider optional execution path diagnostic provider
     * @param retirement resource evidence
     * @return the plugin inventory collector
     */
    @Bean
    public PluginInventoryCollector pluginInventoryCollector(final ShenyuWebHandler webHandler,
                                                             final DiagnosticRedactor redactor,
                                                             final ObjectProvider<ExecutionPathDiagnosticsProvider> executionPathProvider,
                                                             final ResourceRetirementCollector retirement) {
        return new PluginInventoryCollector(webHandler, redactor, executionPathProvider.getIfAvailable(), retirement);
    }

    /**
     * The bundle service composing the fixed collector set.
     *
     * @param properties               the diagnostic bounds
     * @param redactor                 the shared redaction policy
     * @param pluginInventoryCollector the plugin inventory collector
     * @param evidence                 optional Divide diagnostic store
     * @param certificateCatalog       optional TLS certificate catalog
     * @param lifecycleEvidence        the recorder for this application context
     * @param writer                   the archive writer
     * @param retirement resource evidence
     * @return the bundle service
     */
    @Bean
    public DiagnosticBundleService diagnosticBundleService(final DiagnosticProperties properties,
                                                           final DiagnosticRedactor redactor,
                                                           final PluginInventoryCollector pluginInventoryCollector,
                                                           final ObjectProvider<DivideEligibilityEvidence> evidence,
                                                           final ObjectProvider<TlsCertificateCatalog> certificateCatalog,
                                                           final ConfigLifecycleEvidence lifecycleEvidence,
                                                           final DiagnosticBundleWriter writer,
                                                           final ResourceRetirementCollector retirement) {
        List<SectionCollector> collectors = List.of(
                new RuntimeInfoCollector(),
                pluginInventoryCollector,
                new EffectiveConfigDigestCollector(redactor, retirement),
                new DivideEligibilityCollector(evidence.getIfAvailable()),
                new TlsCertificateCollector(certificateCatalog.getIfAvailable()),
                new ConfigLifecycleCollector(lifecycleEvidence, redactor),
                retirement);
        return new DiagnosticBundleService(collectors, properties, writer);
    }
}

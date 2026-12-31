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
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.web.handler.ShenyuWebHandler;
import org.junit.jupiter.api.Test;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;

import java.nio.charset.StandardCharsets;
import java.util.Collections;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;

/**
 * Unit tests for {@link DiagnosticsConfiguration}.
 */
public final class DiagnosticsConfigurationTest {

    @Test
    public void testDiagnosticsBeansDisabledByDefault() {
        new ApplicationContextRunner()
                .withConfiguration(AutoConfigurations.of(DiagnosticsConfiguration.class))
                .withBean(ShenyuWebHandler.class, () -> new ShenyuWebHandler(Collections.emptyList(), null, new ShenyuConfig()))
                .run(context -> {
                    assertFalse(context.containsBean("diagnosticRedactor"));
                    assertFalse(context.containsBean("configLifecycleEvidence"));
                    assertFalse(context.containsBean("diagnosticBundleWriter"));
                    assertFalse(context.containsBean("diagnosticBundleService"));
                });
    }

    @Test
    public void testEnabledWiresFixedCollectorOrderWithoutOptionalBeans() {
        new ApplicationContextRunner()
                .withConfiguration(AutoConfigurations.of(DiagnosticsConfiguration.class))
                .withBean(ShenyuWebHandler.class, () -> new ShenyuWebHandler(Collections.emptyList(), null, new ShenyuConfig()))
                .withPropertyValues("shenyu.diagnostics.enabled=true")
                .run(context -> {
                    assertNotNull(context.getBean(DiagnosticRedactor.class));
                    assertNotNull(context.getBean(DiagnosticBundleWriter.class));
                    DiagnosticBundleService service = context.getBean(DiagnosticBundleService.class);
                    List<DiagnosticSection> sections = service.collect().getSections();
                    List<String> names = sections.stream()
                            .map(DiagnosticSection::getName)
                            .toList();
                    assertEquals(List.of("runtime", "plugins", "config-digest", "divide-upstream-eligibility", "tls-certificates", "config-lifecycle", "resource-retirement"), names);
                    String resources = new String(sections.get(names.indexOf("resource-retirement")).getContent(), StandardCharsets.UTF_8);
                    assertEquals("UNSUPPORTED", JsonParser.parseString(resources).getAsJsonObject().get("coverage").getAsString());
                    String bootId = context.getBean(ConfigLifecycleEvidence.class).snapshot().get("diagnosticsBootId").toString();
                    String lifecycle = new String(sections.get(names.indexOf("config-lifecycle")).getContent(), StandardCharsets.UTF_8);
                    assertEquals(bootId, JsonParser.parseString(lifecycle).getAsJsonObject().get("diagnosticsBootId").getAsString());
                });
    }
}

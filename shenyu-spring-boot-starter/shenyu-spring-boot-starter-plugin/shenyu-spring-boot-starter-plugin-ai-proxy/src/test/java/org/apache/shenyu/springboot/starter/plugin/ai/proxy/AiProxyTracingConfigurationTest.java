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

package org.apache.shenyu.springboot.starter.plugin.ai.proxy;

import io.opentelemetry.api.OpenTelemetry;
import io.opentelemetry.api.trace.Tracer;
import org.apache.shenyu.plugin.ai.proxy.enhanced.service.observation.AiAttemptTracer;
import org.junit.jupiter.api.Test;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.autoconfigure.context.ConfigurationPropertiesAutoConfiguration;
import org.springframework.boot.test.context.FilteredClassLoader;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * The attempt tracer of the AI Proxy is opt-in and needs an explicit telemetry source.
 */
class AiProxyTracingConfigurationTest {

    private final ApplicationContextRunner contextRunner = new ApplicationContextRunner()
            .withConfiguration(AutoConfigurations.of(
                    ConfigurationPropertiesAutoConfiguration.class,
                    AiProxyPluginConfiguration.class));

    @Test
    void noTracerExistsWithoutTheOptIn() {
        contextRunner.run(context -> assertThat(context).hasNotFailed().doesNotHaveBean(AiAttemptTracer.class));
    }

    @Test
    void theOptInWithoutATelemetrySourceFails() {
        contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.tracing.enabled=true")
                .run(context -> assertThat(context).hasFailed());
    }

    @Test
    void theApplicationTelemetryTakesPrecedence() {
        OpenTelemetry application = OpenTelemetry.noop();
        contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.tracing.enabled=true")
                .withBean(OpenTelemetry.class, () -> application)
                .withBean("tracingTracer", Tracer.class, () -> OpenTelemetry.noop().getTracer("gateway"))
                .run(context -> {
                    assertThat(context).hasNotFailed().hasSingleBean(AiAttemptTracer.class);
                    assertThat(context.getBean(AiAttemptTracer.class)).isInstanceOf(OpenTelemetryAiAttemptTracer.class);
                });
    }

    @Test
    void theGatewayTracerIsUsedWhenTheApplicationSuppliesNoTelemetry() {
        contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.tracing.enabled=true")
                .withBean("tracingTracer", Tracer.class, () -> OpenTelemetry.noop().getTracer("gateway"))
                .run(context -> {
                    assertThat(context).hasNotFailed().hasSingleBean(AiAttemptTracer.class);
                    assertThat(context.getBean(AiAttemptTracer.class)).isInstanceOf(OpenTelemetryAiAttemptTracer.class);
                });
    }

    @Test
    void aCustomTracerWinsOverTheBuiltInOne() {
        AiAttemptTracer custom = AiAttemptTracer.noop();
        contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.tracing.enabled=true")
                .withBean(AiAttemptTracer.class, () -> custom)
                .run(context -> {
                    assertThat(context).hasNotFailed().hasSingleBean(AiAttemptTracer.class);
                    assertThat(context.getBean(AiAttemptTracer.class)).isSameAs(custom);
                });
    }

    @Test
    void theEnabledTracingFailsWithoutATracerWhenTheOptionalApiIsAbsent() {
        contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.tracing.enabled=true")
                .withClassLoader(new FilteredClassLoader("io.opentelemetry"))
                .run(context -> assertThat(context).hasFailed());
    }

    @Test
    void theEnabledTracingWorksWithACustomTracerWhenTheOptionalApiIsAbsent() {
        AiAttemptTracer custom = AiAttemptTracer.noop();
        contextRunner.withPropertyValues("shenyu.plugins.ai.proxy.tracing.enabled=true")
                .withClassLoader(new FilteredClassLoader("io.opentelemetry"))
                .withBean(AiAttemptTracer.class, () -> custom)
                .run(context -> {
                    assertThat(context).hasNotFailed().hasSingleBean(AiAttemptTracer.class);
                    assertThat(context.getBean(AiAttemptTracer.class)).isSameAs(custom);
                });
    }
}

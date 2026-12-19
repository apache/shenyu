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

package org.apache.shenyu.springboot.starter.plugin.shadow;

import org.apache.shenyu.common.dto.RuleData;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.shadow.ShadowPlugin;
import org.apache.shenyu.plugin.shadow.dispatch.ShadowRuntimeRegistry;
import org.apache.shenyu.plugin.shadow.handler.ShadowPluginDataHandler;
import org.apache.shenyu.plugin.shadow.report.LoggingShadowReporter;
import org.apache.shenyu.plugin.shadow.report.ShadowReporter;
import org.junit.jupiter.api.Test;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.concurrent.atomic.AtomicReference;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.assertSame;

class ShadowPluginConfigurationTest {

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withConfiguration(AutoConfigurations.of(ShadowPluginConfiguration.class));

    @Test
    void sharesRuleRuntimeAndReleasesItOnContextClose() {
        AtomicReference<ShadowRuntimeRegistry> registry = new AtomicReference<>();
        runner.run(context -> {
            assertThat(context).hasSingleBean(ShenyuPlugin.class).hasSingleBean(PluginDataHandler.class)
                    .hasSingleBean(ShadowRuntimeRegistry.class).hasSingleBean(ShadowReporter.class);
            ShadowRuntimeRegistry runtime = context.getBean(ShadowRuntimeRegistry.class);
            registry.set(runtime);
            assertThat(context.getBean(ShadowReporter.class)).isInstanceOf(LoggingShadowReporter.class);
            assertSame(context.getBean(ShadowReporter.class), ReflectionTestUtils.getField(runtime, "reporter"));
            assertSame(runtime, ReflectionTestUtils.getField(context.getBean(ShadowPlugin.class), "runtimeRegistry"));
            RuleData rule = new RuleData();
            rule.setSelectorId("selector");
            rule.setId("rule");
            rule.setHandle("{\"enabled\":true,\"target\":\"http://shadow:8080\"}");
            context.getBean(ShadowPluginDataHandler.class).handlerRule(rule);
            assertThat(runtime.find("selector_rule").getHandle().getTarget()).isEqualTo("http://shadow:8080");
        });
        assertThat(registry.get().find("selector_rule")).isNull();
    }

    @Test
    void disablesShadowInfrastructure() {
        runner.withPropertyValues("shenyu.plugins.shadow.enabled=false").run(context ->
                assertThat(context).doesNotHaveBean(ShenyuPlugin.class).doesNotHaveBean(PluginDataHandler.class)
                        .doesNotHaveBean(ShadowRuntimeRegistry.class).doesNotHaveBean(ShadowReporter.class));
    }
}

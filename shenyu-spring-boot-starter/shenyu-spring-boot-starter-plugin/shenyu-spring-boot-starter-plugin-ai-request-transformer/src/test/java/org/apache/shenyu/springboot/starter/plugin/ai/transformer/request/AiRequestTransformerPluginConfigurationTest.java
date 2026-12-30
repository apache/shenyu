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

package org.apache.shenyu.springboot.starter.plugin.ai.transformer.request;

import org.apache.shenyu.common.enums.AiModelProviderEnum;
import org.apache.shenyu.plugin.ai.common.spring.ai.AiModelFactory;
import org.apache.shenyu.plugin.ai.common.spring.ai.factory.DeepSeekModelFactory;
import org.apache.shenyu.plugin.ai.common.spring.ai.factory.OpenAiModelFactory;
import org.apache.shenyu.plugin.ai.common.spring.ai.registry.AiModelFactoryRegistry;
import org.apache.shenyu.plugin.ai.transformer.request.AiRequestTransformerPlugin;
import org.apache.shenyu.plugin.ai.transformer.request.handler.AiRequestTransformerPluginHandler;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.junit.jupiter.api.Test;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.test.util.ReflectionTestUtils;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.assertSame;

class AiRequestTransformerPluginConfigurationTest {

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withConfiguration(AutoConfigurations.of(AiRequestTransformerPluginConfiguration.class));

    @Test
    void sharesRegisteredModelFactoriesByDefault() {
        runner.run(context -> {
            assertThat(context).hasSingleBean(ShenyuPlugin.class).hasSingleBean(AiRequestTransformerPluginHandler.class)
                    .hasSingleBean(AiModelFactoryRegistry.class);
            AiModelFactoryRegistry registry = context.getBean(AiModelFactoryRegistry.class);
            assertSame(context.getBean(OpenAiModelFactory.class), registry.getFactory(AiModelProviderEnum.OPEN_AI));
            assertSame(context.getBean(DeepSeekModelFactory.class), registry.getFactory(AiModelProviderEnum.DEEP_SEEK));
            AiRequestTransformerPlugin plugin = context.getBean(AiRequestTransformerPlugin.class);
            AiRequestTransformerPluginHandler handler = context.getBean(AiRequestTransformerPluginHandler.class);
            assertSame(registry, ReflectionTestUtils.getField(plugin, "aiModelFactoryRegistry"));
            assertSame(registry, ReflectionTestUtils.getField(handler, "aiModelFactoryRegistry"));
        });
    }

    @Test
    void disablesPluginAndModelFactories() {
        runner.withPropertyValues("shenyu.plugins.ai.transformer.request.enabled=false").run(context ->
                assertThat(context).doesNotHaveBean(ShenyuPlugin.class).doesNotHaveBean(AiRequestTransformerPluginHandler.class)
                        .doesNotHaveBean(AiModelFactoryRegistry.class).doesNotHaveBean(AiModelFactory.class));
    }
}

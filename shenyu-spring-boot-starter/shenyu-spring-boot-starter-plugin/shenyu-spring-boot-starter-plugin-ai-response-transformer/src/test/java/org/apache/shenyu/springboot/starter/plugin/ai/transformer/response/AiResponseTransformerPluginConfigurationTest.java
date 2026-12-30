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

package org.apache.shenyu.springboot.starter.plugin.ai.transformer.response;

import org.apache.shenyu.common.enums.AiModelProviderEnum;
import org.apache.shenyu.plugin.ai.common.spring.ai.AiModelFactory;
import org.apache.shenyu.plugin.ai.common.spring.ai.factory.DeepSeekModelFactory;
import org.apache.shenyu.plugin.ai.common.spring.ai.factory.OpenAiModelFactory;
import org.apache.shenyu.plugin.ai.common.spring.ai.registry.AiModelFactoryRegistry;
import org.apache.shenyu.plugin.ai.transformer.response.AiResponseTransformerPlugin;
import org.apache.shenyu.plugin.ai.transformer.response.handler.AiResponseTransformerPluginHandler;
import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.junit.jupiter.api.Test;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.core.codec.StringDecoder;
import org.springframework.http.codec.DecoderHttpMessageReader;
import org.springframework.http.codec.ServerCodecConfigurer;
import org.springframework.test.util.ReflectionTestUtils;

import java.util.List;

import static org.assertj.core.api.Assertions.assertThat;
import static org.junit.jupiter.api.Assertions.assertSame;

class AiResponseTransformerPluginConfigurationTest {

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withConfiguration(AutoConfigurations.of(AiResponseTransformerPluginConfiguration.class));

    @Test
    void sharesRegisteredModelFactoriesByDefault() {
        ServerCodecConfigurer codecs = ServerCodecConfigurer.create();
        codecs.registerDefaults(false);
        DecoderHttpMessageReader<String> reader = new DecoderHttpMessageReader<>(StringDecoder.allMimeTypes());
        codecs.customCodecs().register(reader);
        runner.withBean(ServerCodecConfigurer.class, () -> codecs).run(context -> {
            assertThat(context).hasSingleBean(ShenyuPlugin.class).hasSingleBean(AiResponseTransformerPluginHandler.class)
                    .hasSingleBean(AiModelFactoryRegistry.class);
            AiModelFactoryRegistry registry = context.getBean(AiModelFactoryRegistry.class);
            assertSame(context.getBean(OpenAiModelFactory.class), registry.getFactory(AiModelProviderEnum.OPEN_AI));
            assertSame(context.getBean(DeepSeekModelFactory.class), registry.getFactory(AiModelProviderEnum.DEEP_SEEK));
            AiResponseTransformerPlugin plugin = context.getBean(AiResponseTransformerPlugin.class);
            AiResponseTransformerPluginHandler handler = context.getBean(AiResponseTransformerPluginHandler.class);
            assertSame(registry, ReflectionTestUtils.getField(plugin, "aiModelFactoryRegistry"));
            assertSame(registry, ReflectionTestUtils.getField(handler, "aiModelFactoryRegistry"));
            assertThat(ReflectionTestUtils.getField(plugin, "messageReaders")).isEqualTo(List.of(reader));
        });
    }

    @Test
    void disablesPluginAndModelFactories() {
        runner.withPropertyValues("shenyu.plugins.ai.transformer.response.enabled=false").run(context ->
                assertThat(context).doesNotHaveBean(ShenyuPlugin.class).doesNotHaveBean(AiResponseTransformerPluginHandler.class)
                        .doesNotHaveBean(AiModelFactoryRegistry.class).doesNotHaveBean(AiModelFactory.class));
    }
}

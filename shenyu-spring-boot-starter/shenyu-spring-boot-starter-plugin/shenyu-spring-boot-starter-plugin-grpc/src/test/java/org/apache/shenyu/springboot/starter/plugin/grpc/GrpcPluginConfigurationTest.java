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

package org.apache.shenyu.springboot.starter.plugin.grpc;

import org.apache.shenyu.plugin.api.ShenyuPlugin;
import org.apache.shenyu.plugin.api.context.ShenyuContextDecorator;
import org.apache.shenyu.plugin.base.handler.MetaDataHandler;
import org.apache.shenyu.plugin.base.handler.PluginDataHandler;
import org.apache.shenyu.plugin.base.lifecycle.ResourceRetirementSource;
import org.apache.shenyu.plugin.grpc.cache.GrpcRetirement;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.boot.autoconfigure.AutoConfigurations;
import org.springframework.boot.context.properties.EnableConfigurationProperties;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.context.annotation.Configuration;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.mockito.Mockito.mock;

/**
 * Test case for {@link GrpcPluginConfiguration}.
 */
@Configuration
@EnableConfigurationProperties
public class GrpcPluginConfigurationTest {

    private ApplicationContextRunner applicationContextRunner;

    @BeforeEach
    public void before() {
        applicationContextRunner = new ApplicationContextRunner()
            .withConfiguration(AutoConfigurations.of(GrpcPluginConfiguration.class))
            .withBean(GrpcPluginConfigurationTest.class)
            .withPropertyValues("debug=true");
    }

    @Test
    void diagnosticsWithoutUniqueLocalReferencesKeepGrpcAvailable() {
        ApplicationContextRunner enabled = applicationContextRunner.withPropertyValues("shenyu.diagnostics.enabled=true");
        enabled.run(context -> {
            assertNotNull(context.getBean(ShenyuPlugin.class));
            assertFalse(context.getBean("grpcRetirement") instanceof GrpcRetirement);
        });
        enabled.withBean("first", ResourceRetirementSource.References.class, () -> mock(ResourceRetirementSource.References.class))
                .withBean("second", ResourceRetirementSource.References.class, () -> mock(ResourceRetirementSource.References.class))
                .run(context -> {
                    assertNotNull(context.getBean(ShenyuPlugin.class));
                    assertFalse(context.getBean("grpcRetirement") instanceof GrpcRetirement);
                });
    }

    @Test
    public void testGrpcPlugin() {
        applicationContextRunner.run(context -> {
                ShenyuPlugin plugin = context.getBean("grpcPlugin", ShenyuPlugin.class);
                assertNotNull(plugin);
            }
        );
    }

    @Test
    public void testGrpcPluginDataHandler() {
        applicationContextRunner.run(context -> {
                PluginDataHandler handler = context.getBean("grpcPluginDataHandler", PluginDataHandler.class);
                assertNotNull(handler);
            }
        );
    }

    @Test
    public void testGrpcShenyuContextDecorator() {
        applicationContextRunner.run(context -> {
                ShenyuContextDecorator decorator = context.getBean("grpcShenyuContextDecorator", ShenyuContextDecorator.class);
                assertNotNull(decorator);
            }
        );
    }

    @Test
    public void testGrpcMetaDataHandler() {
        applicationContextRunner.run(context -> {
                MetaDataHandler handler = context.getBean("grpcMetaDataHandler", MetaDataHandler.class);
                assertNotNull(handler);
            }
        );
    }
}

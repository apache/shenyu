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

package org.apache.shenyu.springboot.starter.plugin.metrics.boot;

import org.apache.shenyu.common.config.ShenyuConfig.MetricsConfig;
import org.apache.shenyu.plugin.metrics.reporter.MetricsReporter;
import org.apache.shenyu.plugin.metrics.spi.MetricsRegister;
import org.apache.shenyu.plugin.metrics.spi.MetricsService;
import org.apache.shenyu.spi.ExtensionLoader;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.extension.ExtendWith;
import org.mockito.InOrder;
import org.mockito.Mock;
import org.mockito.MockedStatic;
import org.mockito.junit.jupiter.MockitoExtension;

import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.mockito.Mockito.inOrder;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.times;
import static org.mockito.Mockito.verifyNoInteractions;
import static org.mockito.Mockito.when;

@ExtendWith(MockitoExtension.class)
class MetricsRunnerTest {

    private static final String NAME = "test-metrics";

    @Mock
    private ExtensionLoader<MetricsService> services;

    @Mock
    private ExtensionLoader<MetricsRegister> registers;

    @Mock
    private MetricsService service;

    @Mock
    private MetricsRegister register;

    @Test
    void startsOncePerLifecycleAndRestartsAfterDestroy() {
        MetricsConfig config = new MetricsConfig();
        config.setName(NAME);
        MetricsRunner runner = new MetricsRunner(config);
        try (MockedStatic<ExtensionLoader> loaders = mockStatic(ExtensionLoader.class);
             MockedStatic<MetricsReporter> reporter = mockStatic(MetricsReporter.class)) {
            loaders.when(() -> ExtensionLoader.getExtensionLoader(MetricsService.class)).thenReturn(services);
            loaders.when(() -> ExtensionLoader.getExtensionLoader(MetricsRegister.class)).thenReturn(registers);
            when(services.getJoin(NAME)).thenReturn(service);
            when(registers.getJoin(NAME)).thenReturn(register);
            runner.destroy();
            verifyNoInteractions(service);
            runner.run();
            runner.run();
            reporter.verify(() -> MetricsReporter.register(register));
            runner.destroy();
            runner.run();
            runner.destroy();
            reporter.verify(() -> MetricsReporter.register(register), times(2));
            InOrder lifecycle = inOrder(service);
            lifecycle.verify(service).start(config, register);
            lifecycle.verify(service).stop();
            lifecycle.verify(service).start(config, register);
            lifecycle.verify(service).stop();
            lifecycle.verifyNoMoreInteractions();
        }
    }

    @Test
    void propagatesUnknownRegistryWithoutStartingService() {
        MetricsConfig config = new MetricsConfig();
        config.setName(NAME);
        MetricsRunner runner = new MetricsRunner(config);
        IllegalArgumentException failure = new IllegalArgumentException(NAME);
        try (MockedStatic<ExtensionLoader> loaders = mockStatic(ExtensionLoader.class);
             MockedStatic<MetricsReporter> reporter = mockStatic(MetricsReporter.class)) {
            loaders.when(() -> ExtensionLoader.getExtensionLoader(MetricsService.class)).thenReturn(services);
            loaders.when(() -> ExtensionLoader.getExtensionLoader(MetricsRegister.class)).thenReturn(registers);
            when(services.getJoin(NAME)).thenReturn(service);
            when(registers.getJoin(NAME)).thenThrow(failure);
            assertSame(failure, assertThrows(IllegalArgumentException.class, runner::run));
            verifyNoInteractions(service);
            reporter.verifyNoInteractions();
        }
    }
}

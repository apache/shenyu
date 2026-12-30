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

package org.apache.shenyu.springboot.starter.plugin.cache;

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.plugin.cache.CachePlugin;
import org.apache.shenyu.plugin.cache.CacheResourceLeases;
import org.apache.shenyu.plugin.cache.handler.CachePluginDataHandler;
import org.junit.jupiter.api.Test;
import org.springframework.boot.convert.ApplicationConversionService;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.test.util.ReflectionTestUtils;

import static org.assertj.core.api.Assertions.assertThat;

class CachePluginConfigurationTest {

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withInitializer(context -> context.getBeanFactory().setConversionService(ApplicationConversionService.getSharedInstance()))
            .withUserConfiguration(CachePluginConfiguration.class)
            .withBean(ShenyuConfig.class);

    @Test
    void pluginAndHandlerShareTheSpringOwnedLeasePool() {
        runner.run(context -> {
            assertThat(context).hasSingleBean(CacheResourceLeases.class);
            CacheResourceLeases leases = context.getBean(CacheResourceLeases.class);
            assertThat(ReflectionTestUtils.getField(context.getBean(CachePlugin.class), "resourceLeases")).isSameAs(leases);
            assertThat(ReflectionTestUtils.getField(context.getBean(CachePluginDataHandler.class), "resourceLeases")).isSameAs(leases);
        });
    }

    @Test
    void validatesConfiguredBoundsAtStartup() {
        runner.withPropertyValues("shenyu.plugins.cache.resource-leases.max-resources=1",
                "shenyu.plugins.cache.resource-leases.close-timeout=250ms").run(context -> assertThat(context).hasSingleBean(CacheResourceLeases.class));
        runner.withPropertyValues("shenyu.plugins.cache.resource-leases.close-timeout=0ms")
                .run(context -> assertThat(context.getStartupFailure()).hasRootCauseInstanceOf(IllegalArgumentException.class));
    }

    @Test
    void disabledCacheCreatesNoLeaseOwner() {
        runner.withPropertyValues("shenyu.plugins.cache.enabled=false").run(context -> assertThat(context).doesNotHaveBean(CacheResourceLeases.class));
    }
}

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

package org.apache.shenyu.admin.config;

import org.apache.shenyu.admin.discovery.APDiscoveryProcessor;
import org.apache.shenyu.admin.discovery.DefaultDiscoveryProcessor;
import org.apache.shenyu.admin.discovery.DiscoveryProcessor;
import org.apache.shenyu.admin.discovery.DiscoveryProcessorHolder;
import org.apache.shenyu.admin.discovery.LocalDiscoveryProcessor;
import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.model.dto.DiscoveryHandlerDTO;
import org.apache.shenyu.admin.model.dto.ProxySelectorDTO;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;
import org.junit.jupiter.api.Test;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.transaction.PlatformTransactionManager;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatThrownBy;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verifyNoInteractions;

class DiscoveryConfigurationTest {

    private final RegistrationFencingGuard guard = mock(RegistrationFencingGuard.class);

    private final DiscoveryUpstreamMapper mapper = mock(DiscoveryUpstreamMapper.class);

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withBean(RegistrationFencingGuard.class, () -> guard)
            .withBean(DiscoveryUpstreamMapper.class, () -> mapper)
            .withBean(PlatformTransactionManager.class, () -> mock(PlatformTransactionManager.class))
            .withUserConfiguration(DiscoveryConfiguration.class);

    @Test
    void resolvesEachModeToItsQualifiedProcessor() {
        runner.run(context -> {
            DiscoveryProcessorHolder holder = context.getBean(DiscoveryProcessorHolder.class);
            assertThat(holder.chooseProcessor("local")).isSameAs(context.getBean("LocalDiscoveryProcessor", LocalDiscoveryProcessor.class));
            assertThat(holder.chooseProcessor("eureka")).isSameAs(context.getBean("APDiscoveryProcessor", APDiscoveryProcessor.class));
            DefaultDiscoveryProcessor shared = context.getBean("DefaultDiscoveryProcessor", DefaultDiscoveryProcessor.class);
            assertThat(holder.chooseProcessor("nacos")).isSameAs(shared);
            assertThat(holder.chooseProcessor("etcd")).isSameAs(shared);
            assertThat(holder.chooseProcessor("zookeeper")).isSameAs(shared);
        });
    }

    @Test
    void bothRemoteProcessorsEnforceTheSharedSelectorGuard() {
        IllegalStateException denied = new IllegalStateException("selector fenced");
        doThrow(denied).when(guard).assertSelectorWriteAllowed("selector");
        ProxySelectorDTO selector = new ProxySelectorDTO();
        selector.setId("selector");
        DiscoveryHandlerDTO handler = new DiscoveryHandlerDTO();
        handler.setDiscoveryId("discovery");
        runner.run(context -> {
            DiscoveryProcessorHolder holder = context.getBean(DiscoveryProcessorHolder.class);
            for (String mode : new String[]{"nacos", "eureka"}) {
                DiscoveryProcessor processor = holder.chooseProcessor(mode);
                assertThatThrownBy(() -> processor.fetchAll(handler, selector)).isSameAs(denied);
            }
            verifyNoInteractions(mapper);
        });
    }
}

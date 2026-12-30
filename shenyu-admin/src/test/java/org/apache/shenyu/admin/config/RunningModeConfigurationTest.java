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

import com.fasterxml.jackson.databind.ObjectMapper;
import org.apache.shenyu.admin.listener.ClusterDataChangedEventForwarder;
import org.apache.shenyu.admin.mode.ShenyuRunningModeService;
import org.apache.shenyu.admin.mode.cluster.filter.ClusterForwardFilter;
import org.apache.shenyu.admin.mode.cluster.service.ClusterSelectMasterService;
import org.apache.shenyu.admin.mode.cluster.service.ShenyuClusterService;
import org.apache.shenyu.admin.mode.standalone.ShenyuStandaloneService;
import org.apache.shenyu.admin.scale.scaler.ScaleLifecycleService;
import org.apache.shenyu.admin.service.DiscoveryService;
import org.apache.shenyu.admin.service.impl.InstanceCheckService;
import org.apache.shenyu.admin.service.impl.UpstreamCheckService;
import org.apache.shenyu.admin.service.manager.LoadServiceDocEntry;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;
import org.springframework.test.util.ReflectionTestUtils;
import org.springframework.web.client.RestTemplate;

import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.atomic.AtomicReference;

import static org.assertj.core.api.Assertions.assertThat;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;

class RunningModeConfigurationTest {

    private final UpstreamCheckService upstream = mock(UpstreamCheckService.class);

    private final InstanceCheckService instances = mock(InstanceCheckService.class);

    private final DiscoveryService discovery = mock(DiscoveryService.class);

    private final ScaleLifecycleService scaling = mock(ScaleLifecycleService.class);

    private final LoadServiceDocEntry documents = mock(LoadServiceDocEntry.class);

    private final ApplicationContextRunner runner = new ApplicationContextRunner()
            .withUserConfiguration(ClusterConfiguration.class, StandaloneConfiguration.class)
            .withInitializer(context -> {
                // Keep the mocks outside Spring's own @PreDestroy processing to observe mode shutdown alone.
                context.getBeanFactory().registerSingleton("upstreamCheckService", upstream);
                context.getBeanFactory().registerSingleton("instanceCheckService", instances);
                context.getBeanFactory().registerSingleton("discoveryService", discovery);
                context.getBeanFactory().registerSingleton("scaleLifecycleService", scaling);
                context.getBeanFactory().registerSingleton("loadServiceDocEntry", documents);
            });

    @Test
    void standaloneByDefaultStartsAndStopsChecksWithTheContext() {
        runner.run(context -> {
            assertThat(context).hasSingleBean(ShenyuRunningModeService.class)
                    .doesNotHaveBean(ClusterForwardFilter.class).doesNotHaveBean(ClusterDataChangedEventForwarder.class);
            ShenyuRunningModeService service = context.getBean(ShenyuRunningModeService.class);
            assertThat(service).isInstanceOf(ShenyuStandaloneService.class);
            service.start("localhost", 9095, "");
            verify(upstream).setup();
            verify(instances).setup();
            verify(discovery).startEurekaDiscovery(false);
            verify(scaling).start();
            verify(documents).loadApiDocument();
        });
        verify(upstream).close();
        verify(instances).close();
        verify(discovery).stopEurekaDiscovery();
        verify(scaling).stop();
    }

    @Test
    void clusterConfiguresBothForwardersAndShutsDownElectionScheduler() {
        AtomicReference<ScheduledExecutorService> scheduler = new AtomicReference<>();
        withClusterDependencies().withPropertyValues("shenyu.cluster.enabled=true",
                "shenyu.cluster.connection-timeout=1234", "shenyu.cluster.read-timeout=5678").run(context -> {
                    assertThat(context).hasSingleBean(ShenyuRunningModeService.class);
                    ShenyuRunningModeService service = context.getBean(ShenyuRunningModeService.class);
                    assertThat(service).isInstanceOf(ShenyuClusterService.class);
                    assertTimeouts(context.getBean(ClusterForwardFilter.class));
                    assertTimeouts(context.getBean(ClusterDataChangedEventForwarder.class));
                    scheduler.set((ScheduledExecutorService) ReflectionTestUtils.getField(service, "executorService"));
                    assertThat(scheduler.get().isShutdown()).isFalse();
                });
        assertThat(scheduler.get().isShutdown()).isTrue();
    }

    @ParameterizedTest
    @ValueSource(booleans = {false, true})
    void backsOffForCustomRunningMode(final boolean enabled) {
        ShenyuRunningModeService custom = mock(ShenyuRunningModeService.class);
        withClusterDependencies().withPropertyValues("shenyu.cluster.enabled=" + enabled)
                .withBean(ShenyuRunningModeService.class, () -> custom).run(context -> {
                    assertThat(context).hasSingleBean(ShenyuRunningModeService.class);
                    assertThat(context.getBean(ShenyuRunningModeService.class)).isSameAs(custom);
                });
    }

    private ApplicationContextRunner withClusterDependencies() {
        return runner.withBean(ClusterSelectMasterService.class, () -> mock(ClusterSelectMasterService.class))
                .withBean(ObjectMapper.class, ObjectMapper::new);
    }

    private void assertTimeouts(final Object forwarder) {
        RestTemplate template = (RestTemplate) ReflectionTestUtils.getField(forwarder, "restTemplate");
        assertThat(ReflectionTestUtils.getField(template.getRequestFactory(), "connectTimeout")).isEqualTo(1234);
        assertThat(ReflectionTestUtils.getField(template.getRequestFactory(), "readTimeout")).isEqualTo(5678);
    }
}

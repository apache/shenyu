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

package org.apache.shenyu.plugin.grpc.client;

import io.grpc.LoadBalancerRegistry;
import io.grpc.NameResolverRegistry;
import org.apache.shenyu.common.concurrent.ShenyuThreadPoolExecutor;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.dto.convert.plugin.GrpcRegisterConfig;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.utils.Singleton;
import org.apache.shenyu.plugin.api.utils.SpringBeanUtils;
import org.apache.shenyu.plugin.grpc.loadbalance.LoadBalancerStrategy;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.NoSuchBeanDefinitionException;
import org.springframework.context.ApplicationContext;
import org.springframework.context.ConfigurableApplicationContext;

import java.util.Objects;

import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

/**
 * Test cases for {@link GrpcClientBuilder}.
 */
public final class GrpcClientBuilderTest {

    private GrpcRegisterConfig previousConfig;

    private ApplicationContext previousContext;

    @BeforeEach
    public void setUp() {
        previousConfig = Singleton.INST.get(GrpcRegisterConfig.class);
        previousContext = SpringBeanUtils.getInstance().getApplicationContext();
        Singleton.INST.remove(GrpcRegisterConfig.class);
    }

    @AfterEach
    public void tearDown() {
        if (Objects.nonNull(previousConfig)) {
            Singleton.INST.single(GrpcRegisterConfig.class, previousConfig);
        } else {
            Singleton.INST.remove(GrpcRegisterConfig.class);
        }
        SpringBeanUtils.getInstance().setApplicationContext((ConfigurableApplicationContext) previousContext);
    }

    @Test
    public void testBuildExecutorReturnsNullWhenUnconfiguredCachedOrDefault() {
        assertNull(GrpcClientBuilder.buildExecutor());

        GrpcRegisterConfig config = new GrpcRegisterConfig();
        Singleton.INST.single(GrpcRegisterConfig.class, config);
        assertNull(GrpcClientBuilder.buildExecutor());

        config.setThreadpool(Constants.CACHED);
        assertNull(GrpcClientBuilder.buildExecutor());

        config.setThreadpool("custom");
        assertNull(GrpcClientBuilder.buildExecutor());
    }

    @Test
    public void testBuildExecutorRejectsUnsupportedPoolModes() {
        GrpcRegisterConfig config = new GrpcRegisterConfig();
        Singleton.INST.single(GrpcRegisterConfig.class, config);

        config.setThreadpool(Constants.FIXED);
        assertThrows(UnsupportedOperationException.class, GrpcClientBuilder::buildExecutor);

        config.setThreadpool(Constants.EAGER);
        assertThrows(UnsupportedOperationException.class, GrpcClientBuilder::buildExecutor);

        config.setThreadpool(Constants.LIMITED);
        assertThrows(UnsupportedOperationException.class, GrpcClientBuilder::buildExecutor);
    }

    @Test
    public void testBuildExecutorSharedPoolResolvesBeanOrThrowsShenyuException() {
        GrpcRegisterConfig config = new GrpcRegisterConfig();
        config.setThreadpool(Constants.SHARED);
        Singleton.INST.single(GrpcRegisterConfig.class, config);

        ConfigurableApplicationContext context = mock(ConfigurableApplicationContext.class);
        ShenyuThreadPoolExecutor expected = mock(ShenyuThreadPoolExecutor.class);
        when(context.getBean(ShenyuThreadPoolExecutor.class)).thenReturn(expected);
        SpringBeanUtils.getInstance().setApplicationContext(context);

        assertSame(expected, GrpcClientBuilder.buildExecutor());

        when(context.getBean(ShenyuThreadPoolExecutor.class))
                .thenThrow(new NoSuchBeanDefinitionException(ShenyuThreadPoolExecutor.class));
        ShenyuException error = assertThrows(ShenyuException.class, GrpcClientBuilder::buildExecutor);
        assertTrue(error.getMessage().contains("shared thread pool is not enable"));
    }

    @Test
    public void testBuildClientRegistersProvidersAndCreatesCloseableClient() {
        try (ShenyuGrpcClient client = GrpcClientBuilder.buildClient("builder-test-selector")) {
            assertNotNull(client);
            assertNotNull(LoadBalancerRegistry.getDefaultRegistry()
                    .getProvider(LoadBalancerStrategy.SHENYU.getStrategy()));
            assertNotNull(LoadBalancerRegistry.getDefaultRegistry()
                    .getProvider(LoadBalancerStrategy.RANDOM.getStrategy()));
            assertNotNull(LoadBalancerRegistry.getDefaultRegistry()
                    .getProvider(LoadBalancerStrategy.ROUND_ROBIN.getStrategy()));
            assertNotNull(NameResolverRegistry.getDefaultRegistry());
        }
    }
}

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

package org.apache.shenyu.web.configuration;

import org.apache.shenyu.common.concurrent.MemoryLimitedTaskQueue;
import org.apache.shenyu.common.concurrent.MemorySafeTaskQueue;
import org.apache.shenyu.common.concurrent.ShenyuThreadPoolExecutor;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.apache.shenyu.web.controller.TestObjectProvider;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.boot.context.properties.EnableConfigurationProperties;
import org.springframework.context.annotation.Configuration;

import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.verify;
import static org.mockito.Mockito.when;

/**
 * Test case for {@link ShenyuThreadPoolConfiguration}.
 */
@Configuration
@EnableConfigurationProperties
public class ShenyuThreadPoolConfigurationTest {

    private ShenyuThreadPoolConfiguration shenyuThreadPoolConfiguration;

    @BeforeEach
    public void before() {
        shenyuThreadPoolConfiguration = new ShenyuThreadPoolConfiguration();
    }

    @Test
    public void testMemoryLimitedTaskQueue() {
        ShenyuConfig shenyuConfig = mock(ShenyuConfig.class);
        ShenyuConfig.SharedPool sharedPool = mock(ShenyuConfig.SharedPool.class);
        when(shenyuConfig.getSharedPool()).thenReturn(sharedPool);
        when(sharedPool.getMaxWorkQueueMemory()).thenReturn(1024L);
        assertTrue(shenyuThreadPoolConfiguration.memoryLimitedTaskQueue(shenyuConfig) instanceof MemoryLimitedTaskQueue);
        when(sharedPool.getMaxWorkQueueMemory()).thenReturn(0L);
        assertThrows(ShenyuException.class, () -> shenyuThreadPoolConfiguration.memoryLimitedTaskQueue(shenyuConfig));

    }

    @Test
    public void testMemorySafeTaskQueue() {
        ShenyuConfig shenyuConfig = mock(ShenyuConfig.class);
        ShenyuConfig.SharedPool sharedPool = mock(ShenyuConfig.SharedPool.class);
        when(shenyuConfig.getSharedPool()).thenReturn(sharedPool);
        when(sharedPool.getMaxFreeMemory()).thenReturn(1024);
        assertTrue(shenyuThreadPoolConfiguration.memorySafeTaskQueue(shenyuConfig) instanceof MemorySafeTaskQueue);
        when(sharedPool.getMaxFreeMemory()).thenReturn(0);
        assertThrows(ShenyuException.class, () -> shenyuThreadPoolConfiguration.memorySafeTaskQueue(shenyuConfig));

    }

    @Test
    public void testShenyuThreadPoolExecutor() {
        ShenyuConfig shenyuConfig = mock(ShenyuConfig.class);
        ObjectProvider objectProvider = mock(ObjectProvider.class);
        ShenyuConfig.SharedPool sharedPool = mock(ShenyuConfig.SharedPool.class);
        when(shenyuConfig.getSharedPool()).thenReturn(sharedPool);
        when(sharedPool.getCorePoolSize()).thenReturn(1);
        when(sharedPool.getMaximumPoolSize()).thenReturn(1);
        when(sharedPool.getKeepAliveTime()).thenReturn(60L);
        when(sharedPool.getPrefix()).thenReturn("TEST-");
        when(objectProvider.getIfAvailable()).thenReturn(null);
        assertNotNull(shenyuThreadPoolConfiguration.shenyuThreadPoolExecutor(shenyuConfig, new TestObjectProvider<>(null)));
        assertNotNull(shenyuThreadPoolConfiguration.shenyuThreadPoolExecutor(shenyuConfig, new TestObjectProvider<>(new MemorySafeTaskQueue<>(Constants.THE_256_MB))));
    }

    @Test
    public void testSharedPoolQueuesAtDefaultMaximum() throws InterruptedException {
        ShenyuConfig config = new ShenyuConfig();
        config.getSharedPool().setCorePoolSize(2);
        ShenyuThreadPoolExecutor executor = shenyuThreadPoolConfiguration.shenyuThreadPoolExecutor(config,
                new TestObjectProvider<>(new MemorySafeTaskQueue<>(1)));
        CountDownLatch started = new CountDownLatch(2);
        CountDownLatch release = new CountDownLatch(1);
        Runnable blockingTask = () -> {
            started.countDown();
            try {
                release.await();
            } catch (InterruptedException exception) {
                Thread.currentThread().interrupt();
            }
        };
        try {
            executor.execute(blockingTask);
            executor.execute(blockingTask);
            assertTrue(started.await(5, TimeUnit.SECONDS));
            executor.execute(() -> { });
            assertEquals(2, executor.getPoolSize());
            assertEquals(1, executor.getQueue().size());
        } finally {
            release.countDown();
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(5, TimeUnit.SECONDS));
        }
    }

    @AfterEach
    public void tearDown() {
        GatewayRuntimeMetrics.reset();
    }

    @Test
    public void testShenyuThreadPoolExecutorDestructor() {
        final ShenyuThreadPoolExecutor firstExecutor = mock(ShenyuThreadPoolExecutor.class);
        when(firstExecutor.getActiveCount()).thenReturn(2);
        final ShenyuThreadPoolExecutor secondExecutor = mock(ShenyuThreadPoolExecutor.class);
        when(secondExecutor.getActiveCount()).thenReturn(5);

        final ShenyuThreadPoolConfiguration.ShenyuThreadPoolExecutorDestructor firstDestructor =
                shenyuThreadPoolConfiguration.shenyuThreadPoolExecutorDestructor(firstExecutor);
        final ShenyuThreadPoolConfiguration.ShenyuThreadPoolExecutorDestructor secondDestructor =
                shenyuThreadPoolConfiguration.shenyuThreadPoolExecutorDestructor(secondExecutor);

        assertTrue(firstDestructor.getPhase() < Integer.MAX_VALUE - 2048);
        assertTrue(firstDestructor.getPhase() < GatewayDrainLifecycle.DRAIN_PHASE);
        firstDestructor.start();
        assertTrue(firstDestructor.isRunning());
        assertEquals(1, GatewayRuntimeMetrics.threadPoolSnapshots().size());
        assertEquals(2L, GatewayRuntimeMetrics.threadPoolSnapshots().iterator().next().activeThreads());

        // Overlapping restart: stopping the old destructor must not evict the new pool registration.
        secondDestructor.start();
        firstDestructor.stop();
        assertFalse(firstDestructor.isRunning());
        verify(firstExecutor).shutdown();
        assertEquals(1, GatewayRuntimeMetrics.threadPoolSnapshots().size());
        assertEquals(5L, GatewayRuntimeMetrics.threadPoolSnapshots().iterator().next().activeThreads());

        secondDestructor.stop();
        assertFalse(secondDestructor.isRunning());
        verify(secondExecutor).shutdown();
        assertTrue(GatewayRuntimeMetrics.threadPoolSnapshots().isEmpty());
    }

}

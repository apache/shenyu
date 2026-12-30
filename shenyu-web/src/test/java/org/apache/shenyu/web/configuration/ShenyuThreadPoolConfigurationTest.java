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
import org.springframework.context.SmartLifecycle;
import org.springframework.context.annotation.AnnotationConfigApplicationContext;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.env.MapPropertySource;

import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.never;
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

        // Ordinary SmartLifecycle.stop() unregisters metrics without shutting down the executor.
        secondDestructor.start();
        firstDestructor.stop();
        assertFalse(firstDestructor.isRunning());
        verify(firstExecutor, never()).shutdown();
        assertEquals(1, GatewayRuntimeMetrics.threadPoolSnapshots().size());
        assertEquals(5L, GatewayRuntimeMetrics.threadPoolSnapshots().iterator().next().activeThreads());

        // Context close / destroy permanently shuts down the executor.
        firstDestructor.destroy();
        verify(firstExecutor).shutdown();

        secondDestructor.stop();
        assertFalse(secondDestructor.isRunning());
        verify(secondExecutor, never()).shutdown();
        assertTrue(GatewayRuntimeMetrics.threadPoolSnapshots().isEmpty());
        secondDestructor.destroy();
        verify(secondExecutor).shutdown();
    }

    @Test
    public void testStopStartKeepsPoolUsableAndCloseDrainsFirst() throws Exception {
        final AnnotationConfigApplicationContext context = new AnnotationConfigApplicationContext();
        context.register(LifecycleTestConfig.class, ShenyuThreadPoolConfiguration.class);
        context.refresh();
        final ShenyuThreadPoolExecutor executor = context.getBean(ShenyuThreadPoolExecutor.class);
        final ShenyuThreadPoolConfiguration.ShenyuThreadPoolExecutorDestructor destructor =
                context.getBean(ShenyuThreadPoolConfiguration.ShenyuThreadPoolExecutorDestructor.class);
        try {
            assertTrue(destructor.isRunning());
            assertFalse(executor.isShutdown());

            context.stop();
            assertFalse(destructor.isRunning());
            assertFalse(executor.isShutdown());
            assertTrue(GatewayRuntimeMetrics.threadPoolSnapshots().isEmpty());

            context.start();
            assertTrue(destructor.isRunning());
            assertFalse(executor.isShutdown());
            assertEquals(1, GatewayRuntimeMetrics.threadPoolSnapshots().size());

            final Future<String> result = executor.submit(() -> "ok");
            assertEquals("ok", result.get(5, TimeUnit.SECONDS));

            final LifecycleOrderRecorder recorder = context.getBean(LifecycleOrderRecorder.class);
            recorder.events().clear();
            context.close();

            assertTrue(executor.isShutdown());
            assertFalse(destructor.isRunning());
            assertTrue(GatewayRuntimeMetrics.threadPoolSnapshots().isEmpty());
            assertEquals(List.of("drain-start", "web-graceful-stop", "executor-alive-during-web-stop"),
                    recorder.events());
        } finally {
            executor.shutdownNow();
            if (context.isActive()) {
                context.close();
            }
        }
    }

    @Test
    public void testStopThenCloseShutsDownPool() {
        final AnnotationConfigApplicationContext context = new AnnotationConfigApplicationContext();
        context.register(LifecycleTestConfig.class, ShenyuThreadPoolConfiguration.class);
        context.refresh();
        final ShenyuThreadPoolExecutor executor = context.getBean(ShenyuThreadPoolExecutor.class);
        try {
            context.stop();
            assertFalse(executor.isShutdown());
            context.close();
            assertTrue(executor.isShutdown());
        } finally {
            executor.shutdownNow();
            if (context.isActive()) {
                context.close();
            }
        }
    }

    @Test
    public void testChildContextCloseDoesNotShutDownOrUnregisterParentPool() {
        final AnnotationConfigApplicationContext parent = new AnnotationConfigApplicationContext();
        parent.register(LifecycleTestConfig.class, ShenyuThreadPoolConfiguration.class);
        parent.refresh();
        final ShenyuThreadPoolExecutor executor = parent.getBean(ShenyuThreadPoolExecutor.class);
        final AnnotationConfigApplicationContext child = new AnnotationConfigApplicationContext();
        child.setParent(parent);
        child.getEnvironment().getPropertySources().addFirst(
                new MapPropertySource("child-props", Map.of("shenyu.shared-pool.enable", "false")));
        child.register(ShenyuThreadPoolConfiguration.class);
        try {
            child.refresh();
            assertEquals(0, child.getBeanNamesForType(
                    ShenyuThreadPoolConfiguration.ShenyuThreadPoolExecutorDestructor.class, true, false).length);
            assertEquals(1, GatewayRuntimeMetrics.threadPoolSnapshots().size());

            child.close();
            assertFalse(executor.isShutdown());
            assertEquals(1, GatewayRuntimeMetrics.threadPoolSnapshots().size());

            parent.stop();
            assertFalse(executor.isShutdown());
        } finally {
            executor.shutdownNow();
            if (child.isActive()) {
                child.close();
            }
            if (parent.isActive()) {
                parent.close();
            }
        }
    }

    @Test
    public void testConcurrentStartAndDestroyNeverResurrectsLifecycle() throws Exception {
        for (int i = 0; i < 20; i++) {
            GatewayRuntimeMetrics.reset();
            final ShenyuThreadPoolExecutor executor = new ShenyuThreadPoolExecutor(1, 1, 60L, TimeUnit.SECONDS,
                    new MemorySafeTaskQueue<>(Integer.MAX_VALUE),
                    org.apache.shenyu.common.concurrent.ShenyuThreadFactory.create("concurrent-destroy-" + i, true),
                    new java.util.concurrent.ThreadPoolExecutor.AbortPolicy());
            final ShenyuThreadPoolConfiguration.ShenyuThreadPoolExecutorDestructor destructor =
                    shenyuThreadPoolConfiguration.shenyuThreadPoolExecutorDestructor(executor);
            final CountDownLatch startGate = new CountDownLatch(1);
            final Thread starter = new Thread(() -> {
                try {
                    startGate.await();
                    destructor.start();
                } catch (InterruptedException ignored) {
                    Thread.currentThread().interrupt();
                }
            });
            final Thread destroyer = new Thread(() -> {
                try {
                    startGate.await();
                    destructor.destroy();
                } catch (InterruptedException ignored) {
                    Thread.currentThread().interrupt();
                }
            });
            try {
                starter.start();
                destroyer.start();
                startGate.countDown();
                starter.join(5000L);
                destroyer.join(5000L);
                assertFalse(destructor.isRunning());
                assertTrue(executor.isShutdown());
                assertTrue(GatewayRuntimeMetrics.threadPoolSnapshots().isEmpty());
            } finally {
                executor.shutdownNow();
            }
        }
    }

    @Configuration
    static class LifecycleTestConfig {

        @Bean
        public ShenyuConfig shenyuConfig() {
            final ShenyuConfig config = new ShenyuConfig();
            config.getSharedPool().setCorePoolSize(1);
            config.getSharedPool().setMaximumPoolSize(2);
            return config;
        }

        @Bean
        public LifecycleOrderRecorder lifecycleOrderRecorder() {
            return new LifecycleOrderRecorder();
        }

        @Bean
        public SmartLifecycle drainProbeLifecycle(final LifecycleOrderRecorder recorder) {
            return new RecordingLifecycle(GatewayDrainLifecycle.DRAIN_PHASE, "drain-start", recorder, null);
        }

        @Bean
        public SmartLifecycle webGracefulStopStub(final LifecycleOrderRecorder recorder,
                                                  final ShenyuThreadPoolExecutor executor) {
            return new RecordingLifecycle(Integer.MAX_VALUE - 1024, "web-graceful-stop", recorder, executor);
        }
    }

    static class LifecycleOrderRecorder {

        private final List<String> events = new ArrayList<>();

        public List<String> events() {
            return events;
        }
    }

    static class RecordingLifecycle implements SmartLifecycle {

        private final int phase;

        private final String eventName;

        private final LifecycleOrderRecorder recorder;

        private final ShenyuThreadPoolExecutor executor;

        private final AtomicBoolean running = new AtomicBoolean(false);

        RecordingLifecycle(final int phase,
                           final String eventName,
                           final LifecycleOrderRecorder recorder,
                           final ShenyuThreadPoolExecutor executor) {
            this.phase = phase;
            this.eventName = eventName;
            this.recorder = recorder;
            this.executor = executor;
        }

        @Override
        public void start() {
            running.set(true);
        }

        @Override
        public void stop() {
            if (running.compareAndSet(true, false)) {
                recorder.events().add(eventName);
                if (Objects.nonNull(executor) && !executor.isShutdown()) {
                    recorder.events().add("executor-alive-during-web-stop");
                }
            }
        }

        @Override
        public boolean isRunning() {
            return running.get();
        }

        @Override
        public int getPhase() {
            return phase;
        }
    }

}

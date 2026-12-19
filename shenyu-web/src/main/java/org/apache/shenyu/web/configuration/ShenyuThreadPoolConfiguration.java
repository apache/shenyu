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

import net.bytebuddy.agent.ByteBuddyAgent;
import org.apache.shenyu.common.concurrent.MemoryLimitedTaskQueue;
import org.apache.shenyu.common.concurrent.MemorySafeTaskQueue;
import org.apache.shenyu.common.concurrent.ShenyuThreadFactory;
import org.apache.shenyu.common.concurrent.ShenyuThreadPoolExecutor;
import org.apache.shenyu.common.concurrent.TaskQueue;
import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.common.constant.Constants;
import org.apache.shenyu.common.exception.ShenyuException;
import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.springframework.beans.BeansException;
import org.springframework.beans.factory.DisposableBean;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.beans.factory.annotation.Qualifier;
import org.springframework.boot.autoconfigure.condition.ConditionalOnBean;
import org.springframework.boot.autoconfigure.condition.ConditionalOnMissingBean;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.boot.autoconfigure.condition.SearchStrategy;
import org.springframework.context.ApplicationContext;
import org.springframework.context.ApplicationContextAware;
import org.springframework.context.ApplicationListener;
import org.springframework.context.SmartLifecycle;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.context.event.ContextClosedEvent;

import java.lang.instrument.Instrumentation;
import java.util.Objects;
import java.util.concurrent.ThreadPoolExecutor;
import java.util.concurrent.TimeUnit;

/**
 * The type shenyu thread pool configuration.
 */
@Configuration
public class ShenyuThreadPoolConfiguration {

    private static final int SHUTDOWN_PHASE_OFFSET = 4096;

    public static final int EXECUTOR_SHUTDOWN_PHASE = Integer.MAX_VALUE - SHUTDOWN_PHASE_OFFSET;

    /**
     * MemoryLimitedTaskQueue.
     *
     * @param shenyuConfig the shenyu config
     * @return instance of {@link MemoryLimitedTaskQueue}
     */
    @Bean
    @ConditionalOnMissingBean(TaskQueue.class)
    @Qualifier("taskQueue")
    @ConditionalOnProperty("shenyu.shared-pool.max-work-queue-memory")
    public TaskQueue<Runnable> memoryLimitedTaskQueue(final ShenyuConfig shenyuConfig) {
        final Instrumentation instrumentation = ByteBuddyAgent.install();
        final ShenyuConfig.SharedPool sharedPool = shenyuConfig.getSharedPool();
        final Long maxWorkQueueMemory = sharedPool.getMaxWorkQueueMemory();
        if (maxWorkQueueMemory <= 0) {
            throw new ShenyuException("${shenyu.sharedPool.maxWorkQueueMemory} must bigger than 0 !");
        }
        return new MemoryLimitedTaskQueue<>(maxWorkQueueMemory, instrumentation);
    }

    /**
     * MemorySafeTaskQueue.
     *
     * @param shenyuConfig the shenyu config
     * @return instance of {@link MemorySafeTaskQueue}
     */
    @Bean
    @ConditionalOnMissingBean(TaskQueue.class)
    @Qualifier("taskQueue")
    @ConditionalOnProperty("shenyu.shared-pool.max-free-memory")
    public TaskQueue<Runnable> memorySafeTaskQueue(final ShenyuConfig shenyuConfig) {
        final ShenyuConfig.SharedPool sharedPool = shenyuConfig.getSharedPool();
        final Integer maxFreeMemory = sharedPool.getMaxFreeMemory();
        if (maxFreeMemory <= 0) {
            throw new ShenyuException("${shenyu.sharedPool.maxFreeMemory} must bigger than 0 !");
        }
        return new MemorySafeTaskQueue<>(maxFreeMemory);
    }

    /**
     * create shenyu shared thread pool executor.
     *
     * @param shenyuConfig the shenyu config
     * @param provider     the queue bean provider
     * @return the shenyu thread pool executor
     */
    @Bean
    @ConditionalOnProperty(name = "shenyu.shared-pool.enable", havingValue = "true", matchIfMissing = true)
    public ShenyuThreadPoolExecutor shenyuThreadPoolExecutor(final ShenyuConfig shenyuConfig,
                                                             final @Qualifier("taskQueue") ObjectProvider<TaskQueue<Runnable>> provider) {
        final ShenyuConfig.SharedPool sharedPool = shenyuConfig.getSharedPool();
        final Integer corePoolSize = sharedPool.getCorePoolSize();
        final Integer maximumPoolSize = sharedPool.getMaximumPoolSize();
        final Long keepAliveTime = sharedPool.getKeepAliveTime();
        return new ShenyuThreadPoolExecutor(corePoolSize, maximumPoolSize, keepAliveTime,
                TimeUnit.MILLISECONDS, provider.getIfAvailable(() -> new MemorySafeTaskQueue<>(Constants.THE_256_MB)),
                ShenyuThreadFactory.create(sharedPool.getPrefix(), true),
                new ThreadPoolExecutor.AbortPolicy());
    }

    /**
     * destroy the shenyu shared thread pool executor after web server graceful draining completes.
     *
     * @param executor the shenyu thread pool executor
     * @return the shenyu thread pool executor destructor
     */
    @Bean
    @ConditionalOnBean(value = ShenyuThreadPoolExecutor.class, search = SearchStrategy.CURRENT)
    public ShenyuThreadPoolExecutorDestructor shenyuThreadPoolExecutorDestructor(final ShenyuThreadPoolExecutor executor) {
        return new ShenyuThreadPoolExecutorDestructor(executor);
    }

    /**
     * Shuts down the shared executor at a lower {@link SmartLifecycle} phase than Spring Boot's
     * {@code WebServerGracefulShutdownLifecycle} ({@code Integer.MAX_VALUE - 1024}) so in-flight
     * requests finish draining before worker threads stop.
     */
    public static class ShenyuThreadPoolExecutorDestructor implements SmartLifecycle,
            ApplicationContextAware, ApplicationListener<ContextClosedEvent>, DisposableBean {

        private final ShenyuThreadPoolExecutor executor;

        private final Object lifecycleMonitor = new Object();

        private boolean running;

        private boolean closing;

        private GatewayRuntimeMetrics.ThreadPoolRegistration registration;

        private volatile ApplicationContext applicationContext;

        /**
         * Instantiates a new destructor lifecycle.
         *
         * @param executor shared thread pool executor
         */
        public ShenyuThreadPoolExecutorDestructor(final ShenyuThreadPoolExecutor executor) {
            this.executor = Objects.requireNonNull(executor, "executor must not be null");
        }

        @Override
        public void setApplicationContext(final ApplicationContext applicationContext) throws BeansException {
            this.applicationContext = applicationContext;
        }

        @Override
        public void onApplicationEvent(final ContextClosedEvent event) {
            // Defer executor shutdown until our SmartLifecycle phase after graceful draining completes.
            if (Objects.isNull(applicationContext) || event.getApplicationContext() == applicationContext) {
                synchronized (lifecycleMonitor) {
                    closing = true;
                }
            }
        }

        @Override
        public void start() {
            synchronized (lifecycleMonitor) {
                if (closing || running || executor.isShutdown()) {
                    return;
                }
                registration = GatewayRuntimeMetrics.registerThreadPool(
                        GatewayRuntimeMetrics.SHARED_POOL_NAME,
                        executor::getActiveCount,
                        executor::getMaximumPoolSize,
                        () -> Objects.nonNull(executor.getQueue()) ? executor.getQueue().size() : 0L,
                        executor::getRejectedCount);
                running = true;
            }
        }

        @Override
        public void stop() {
            synchronized (lifecycleMonitor) {
                if (!running) {
                    return;
                }
                running = false;
                GatewayRuntimeMetrics.unregisterThreadPool(registration);
                registration = null;
                if (closing) {
                    executor.shutdown();
                }
            }
        }

        @Override
        public void destroy() {
            synchronized (lifecycleMonitor) {
                closing = true;
                running = false;
                GatewayRuntimeMetrics.unregisterThreadPool(registration);
                registration = null;
                executor.shutdown();
            }
        }

        @Override
        public boolean isRunning() {
            synchronized (lifecycleMonitor) {
                return running;
            }
        }

        @Override
        public int getPhase() {
            return EXECUTOR_SHUTDOWN_PHASE;
        }
    }
}

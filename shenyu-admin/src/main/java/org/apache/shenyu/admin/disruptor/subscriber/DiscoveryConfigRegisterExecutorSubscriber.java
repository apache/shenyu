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

package org.apache.shenyu.admin.disruptor.subscriber;

import org.apache.shenyu.admin.service.DiscoveryService;
import org.apache.shenyu.common.concurrent.ShenyuThreadFactory;
import org.apache.shenyu.register.common.dto.DiscoveryConfigRegisterDTO;
import org.apache.shenyu.register.common.subsriber.ExecutorTypeSubscriber;
import org.apache.shenyu.register.common.type.DataType;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.Collection;
import java.util.concurrent.RejectedExecutionException;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.concurrent.TimeUnit;

public class DiscoveryConfigRegisterExecutorSubscriber implements ExecutorTypeSubscriber<DiscoveryConfigRegisterDTO>, AutoCloseable {

    private static final Logger log = LoggerFactory.getLogger(DiscoveryConfigRegisterExecutorSubscriber.class);

    private static final int THREAD_POOL_SIZE = 10;

    private static final long REGISTER_DELAY_SECONDS = 2L;

    private static final long SHUTDOWN_TIMEOUT_SECONDS = 5L;

    private final DiscoveryService discoveryService;

    private final ScheduledExecutorService executorService;

    private final long registerDelayMillis;

    private final long shutdownTimeoutMillis;

    /**
     * DiscoveryConfigRegisterExecutorSubscriber.
     *
     * @param discoveryService discoveryService
     */
    public DiscoveryConfigRegisterExecutorSubscriber(final DiscoveryService discoveryService) {
        this(discoveryService, TimeUnit.SECONDS.toMillis(REGISTER_DELAY_SECONDS), TimeUnit.SECONDS.toMillis(SHUTDOWN_TIMEOUT_SECONDS));
    }

    DiscoveryConfigRegisterExecutorSubscriber(final DiscoveryService discoveryService,
                                              final long registerDelayMillis,
                                              final long shutdownTimeoutMillis) {
        this.discoveryService = discoveryService;
        this.registerDelayMillis = registerDelayMillis;
        this.shutdownTimeoutMillis = shutdownTimeoutMillis;
        ScheduledThreadPoolExecutor scheduledExecutor = new ScheduledThreadPoolExecutor(
                THREAD_POOL_SIZE, ShenyuThreadFactory.create("scheduled-eureka-watcher", true));
        scheduledExecutor.setExecuteExistingDelayedTasksAfterShutdownPolicy(false);
        this.executorService = scheduledExecutor;
    }

    @Override
    public void executor(final Collection<DiscoveryConfigRegisterDTO> discoveryConfigRegisterDTOS) {
        if (executorService.isShutdown()) {
            return;
        }
        try {
            executorService.schedule(() -> {
                try {
                    discoveryConfigRegisterDTOS.forEach(discoveryService::registerDiscoveryConfig);
                } catch (Exception e) {
                    log.error("discovery config register error ", e);
                }
            }, registerDelayMillis, TimeUnit.MILLISECONDS);
        } catch (RejectedExecutionException ex) {
            if (!executorService.isShutdown()) {
                throw ex;
            }
            log.debug("Ignoring discovery config registration after subscriber shutdown");
        }
    }

    @Override
    public void close() {
        executorService.shutdown();
        try {
            if (!executorService.awaitTermination(shutdownTimeoutMillis, TimeUnit.MILLISECONDS)) {
                executorService.shutdownNow();
            }
        } catch (InterruptedException ex) {
            executorService.shutdownNow();
            Thread.currentThread().interrupt();
        }
    }

    @Override
    public DataType getType() {
        return DataType.DISCOVERY_CONFIG;
    }

}

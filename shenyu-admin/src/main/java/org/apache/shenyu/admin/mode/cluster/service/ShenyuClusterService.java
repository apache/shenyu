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

package org.apache.shenyu.admin.mode.cluster.service;

import jakarta.annotation.Resource;
import org.apache.shenyu.admin.config.properties.ClusterProperties;
import org.apache.shenyu.admin.mode.ShenyuRunningModeService;
import org.apache.shenyu.admin.scale.scaler.ScaleLifecycleService;
import org.apache.shenyu.admin.service.DiscoveryService;
import org.apache.shenyu.admin.service.impl.InstanceCheckService;
import org.apache.shenyu.admin.service.impl.UpstreamCheckService;
import org.apache.shenyu.common.concurrent.ShenyuThreadFactory;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.util.Objects;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.ScheduledThreadPoolExecutor;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicLong;

public class ShenyuClusterService implements ShenyuRunningModeService {

    private static final Logger LOG = LoggerFactory.getLogger(ShenyuClusterService.class);

    private static final long SHUTDOWN_WAIT_SECONDS = 5L;

    private final ClusterSelectMasterService shenyuClusterSelectMasterService;
    
    private final UpstreamCheckService upstreamCheckService;
    
    private final ScheduledExecutorService executorService;
    
    private final ClusterProperties clusterProperties;

    private final InstanceCheckService instanceCheckService;

    @Resource
    private DiscoveryService discoveryService;

    private final ScaleLifecycleService scaleLifecycleService;

    private final AtomicLong selectMasterErrorCount = new AtomicLong();
    
    public ShenyuClusterService(final ClusterSelectMasterService shenyuClusterSelectMasterService,
                                final UpstreamCheckService upstreamCheckService,
                                final InstanceCheckService instanceCheckService,
                                final ScaleLifecycleService scaleLifecycleService,
                                final ClusterProperties clusterProperties) {
        this.shenyuClusterSelectMasterService = shenyuClusterSelectMasterService;
        this.upstreamCheckService = upstreamCheckService;
        this.clusterProperties = clusterProperties;
        this.executorService = new ScheduledThreadPoolExecutor(1,
                ShenyuThreadFactory.create("master-selector", true));
        this.instanceCheckService = instanceCheckService;
        this.scaleLifecycleService = scaleLifecycleService;
    }
    
    /**
     * start master select task.
     *
     * @param host host
     * @param port port
     * @param contextPath contextPath
     */
    public void startSelectMasterTask(final String host, final String port, final String contextPath) {
        LOG.info("starting select master task");
        // schedule task selectPeriod seconds
        executorService.scheduleAtFixedRate(() -> doSelectMasterSafely(host, port, contextPath),
                0,
                clusterProperties.getSelectPeriod(),
                TimeUnit.SECONDS);
    }

    private void doSelectMasterSafely(final String host, final String port, final String contextPath) {
        try {
            doSelectMaster(host, port, contextPath);
        } catch (Exception e) {
            LOG.error("select master task failed, will retry on the next period", e);
        }
    }
    
    private void doSelectMaster(final String host, final String port, final String contextPath) {
        // try getting lock
        boolean selected = false;
        try {
            selected = shenyuClusterSelectMasterService.selectMaster(host, port, contextPath);
            selectMasterErrorCount.set(0);
            if (!selected) {
                LOG.info("select master fail, wait for next period");
                return;
            }
            
            LOG.info("select master success");
            
            // start upstream check task
            upstreamCheckService.setup();

            instanceCheckService.setup();

            scaleLifecycleService.start();

            discoveryService.startEurekaDiscovery(true);

            boolean renewed = shenyuClusterSelectMasterService.checkMasterStatus();
            
            while (renewed) {
                // sleeps selectPeriod seconds then renew the lock
                TimeUnit.SECONDS.sleep(clusterProperties.getSelectPeriod());
                
                renewed = shenyuClusterSelectMasterService.checkMasterStatus();
                if (renewed && LOG.isDebugEnabled()) {
                    LOG.debug("renew master success");
                }
            }
        } catch (InterruptedException e) {
            LOG.info("select master task interrupted");
            Thread.currentThread().interrupt();
        } catch (Exception e) {
            long count = selectMasterErrorCount.incrementAndGet();
            LOG.error("select master error (consecutive failures: {})", count, e);
        } finally {
            if (selected) {
                try {
                    discoveryService.stopEurekaDiscovery();
                } catch (Exception e) {
                    LOG.error("stop Eureka discovery error", e);
                }
                try {
                    upstreamCheckService.close();
                } catch (Exception e) {
                    LOG.error("close upstream check service error", e);
                }
                try {
                    instanceCheckService.close();
                } catch (Exception e) {
                    LOG.error("close instance check service error", e);
                }
                try {
                    scaleLifecycleService.stop();
                } catch (Exception e) {
                    LOG.error("stop scale lifecycle service error", e);
                }
                try {
                    shenyuClusterSelectMasterService.releaseMaster();
                } catch (Exception e) {
                    LOG.error("release master error", e);
                }
            }
        }
    }
    
    @Override
    public void start(final String host, final int port, final String contextPath) {
        startSelectMasterTask(host, String.valueOf(port), contextPath);
    }
    
    @Override
    public void shutdown() {
        if (Objects.nonNull(executorService)) {
            executorService.shutdownNow();
            try {
                if (!executorService.awaitTermination(SHUTDOWN_WAIT_SECONDS, TimeUnit.SECONDS)) {
                    LOG.warn("master selector scheduler did not terminate within {}s", SHUTDOWN_WAIT_SECONDS);
                }
            } catch (InterruptedException e) {
                Thread.currentThread().interrupt();
                LOG.warn("interrupted while waiting for the master selector scheduler to terminate");
            }
        }
    }

    /**
     * get consecutive select master error count.
     * visible for testing.
     *
     * @return error count
     */
    long getSelectMasterErrorCount() {
        return selectMasterErrorCount.get();
    }
}

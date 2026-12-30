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

import org.apache.shenyu.common.metrics.GatewayRuntimeMetrics;
import org.apache.shenyu.web.drain.GatewayDrainCoordinator;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.context.SmartLifecycle;

import java.util.Objects;
import java.util.concurrent.atomic.AtomicBoolean;

/**
 * Coordinates gateway draining with Spring graceful shutdown.
 *
 * <p>Runs at {@link Integer#MAX_VALUE} so shutdown marks the instance draining
 * ({@code shenyu_gateway_draining = 1}) and, when enabled, closes the admission gate before
 * Spring Boot's {@code WebServerGracefulShutdownLifecycle} ({@code Integer.MAX_VALUE - 1024})
 * begins draining. Spring Boot's web-server context shutdown already publishes
 * {@code ReadinessState.REFUSING_TRAFFIC} before lifecycle {@code stop()} runs.</p>
 */
public class GatewayDrainLifecycle implements SmartLifecycle {

    public static final int DRAIN_PHASE = Integer.MAX_VALUE;

    private static final Logger LOG = LoggerFactory.getLogger(GatewayDrainLifecycle.class);

    private final AtomicBoolean running = new AtomicBoolean(false);

    private final GatewayDrainCoordinator drainCoordinator;

    /**
     * Instantiates a lifecycle without active admission-gate draining.
     */
    public GatewayDrainLifecycle() {
        this(null);
    }

    /**
     * Instantiates a lifecycle backed by an optional drain coordinator.
     *
     * @param drainCoordinator optional drain coordinator
     */
    public GatewayDrainLifecycle(final GatewayDrainCoordinator drainCoordinator) {
        this.drainCoordinator = drainCoordinator;
    }

    @Override
    public void start() {
        if (Objects.nonNull(drainCoordinator) && !drainCoordinator.isServing()) {
            LOG.warn("Ignoring lifecycle start() after shutdown drain has already begun");
            return;
        }
        if (running.compareAndSet(false, true)) {
            GatewayRuntimeMetrics.resumeServing();
        }
    }

    @Override
    public void stop() {
        if (running.compareAndSet(true, false)) {
            if (Objects.nonNull(drainCoordinator)) {
                drainCoordinator.startShutdownDrain();
            } else {
                GatewayRuntimeMetrics.beginDraining();
            }
            if (GatewayRuntimeMetrics.isTrackingEnabled()) {
                LOG.info("Gateway entered draining state (inflightRequests={}, activeSseStreams={}, activeWebSocketStreams={})",
                        GatewayRuntimeMetrics.getInFlightRequests(),
                        GatewayRuntimeMetrics.getActiveSseStreams(),
                        GatewayRuntimeMetrics.getActiveWebSocketStreams());
            } else {
                LOG.info("Gateway entered draining state (request/stream tracking disabled)");
            }
        }
    }

    @Override
    public boolean isRunning() {
        return running.get();
    }

    @Override
    public int getPhase() {
        return DRAIN_PHASE;
    }
}

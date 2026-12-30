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

import org.apache.shenyu.common.config.ShenyuConfig;
import org.apache.shenyu.web.drain.GatewayDrainCoordinator;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;
import org.springframework.beans.factory.ObjectProvider;
import org.springframework.boot.autoconfigure.condition.ConditionalOnMissingBean;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.boot.autoconfigure.context.LifecycleProperties;
import org.springframework.boot.autoconfigure.web.ServerProperties;
import org.springframework.boot.web.server.Shutdown;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;
import org.springframework.core.env.Environment;

import java.time.Duration;
import java.util.Objects;

/**
 * Registers {@link GatewayDrainLifecycle} and, when opted in, {@link GatewayDrainCoordinator}
 * so graceful shutdown closes the admission gate and bounds in-flight draining before web server
 * graceful shutdown begins.
 */
@Configuration(proxyBeanMethods = false)
public class GatewayDrainConfiguration {

    private static final Logger LOG = LoggerFactory.getLogger(GatewayDrainConfiguration.class);

    private static final Duration DEFAULT_SHUTDOWN_PHASE_TIMEOUT = Duration.ofSeconds(30L);

    private static final String SHUTDOWN_PHASE_TIMEOUT_PROPERTY = "spring.lifecycle.timeout-per-shutdown-phase";

    private static final String SERVER_SHUTDOWN_PROPERTY = "server.shutdown";

    /**
     * Optional gateway drain coordinator bean enabled via {@code shenyu.drain.enabled=true}.
     *
     * @param shenyuConfig        gateway configuration
     * @param lifecycleProperties optional Spring Boot lifecycle properties
     * @param serverProperties    optional Spring Boot server properties
     * @param environment         Spring environment fallback when properties beans are absent
     * @return gateway drain coordinator
     */
    @Bean
    @ConditionalOnMissingBean
    @ConditionalOnProperty(prefix = "shenyu.drain", name = "enabled", havingValue = "true")
    public GatewayDrainCoordinator gatewayDrainCoordinator(final ShenyuConfig shenyuConfig,
                                                           final ObjectProvider<LifecycleProperties> lifecycleProperties,
                                                           final ObjectProvider<ServerProperties> serverProperties,
                                                           final Environment environment) {
        long deadlineMillis = shenyuConfig.getDrain().getDeadlineMillis();
        Duration phaseTimeout = resolvePhaseTimeout(lifecycleProperties, environment);
        if (Objects.nonNull(phaseTimeout) && deadlineMillis >= phaseTimeout.toMillis()) {
            LOG.warn("Configured shenyu.drain.deadline-millis ({} ms) is not less than {} ({} ms); "
                    + "Spring Boot graceful shutdown may terminate connections before the drain deadline fires",
                    deadlineMillis, SHUTDOWN_PHASE_TIMEOUT_PROPERTY, phaseTimeout.toMillis());
        }
        Shutdown shutdownMode = resolveShutdownMode(serverProperties, environment);
        if (Shutdown.IMMEDIATE.equals(shutdownMode)) {
            LOG.warn("Configured {}=immediate while shenyu.drain.enabled=true; "
                    + "the web server will not wait for the {} ms drain deadline during shutdown",
                    SERVER_SHUTDOWN_PROPERTY, deadlineMillis);
        }
        return new GatewayDrainCoordinator(deadlineMillis);
    }

    /**
     * Gateway drain lifecycle bean.
     *
     * @param drainCoordinator optional drain coordinator
     * @return gateway drain lifecycle
     */
    @Bean
    @ConditionalOnMissingBean
    public GatewayDrainLifecycle gatewayDrainLifecycle(final ObjectProvider<GatewayDrainCoordinator> drainCoordinator) {
        return new GatewayDrainLifecycle(drainCoordinator.getIfAvailable());
    }

    private Duration resolvePhaseTimeout(final ObjectProvider<LifecycleProperties> lifecycleProperties,
                                         final Environment environment) {
        LifecycleProperties properties = lifecycleProperties.getIfAvailable();
        if (Objects.nonNull(properties) && Objects.nonNull(properties.getTimeoutPerShutdownPhase())) {
            return properties.getTimeoutPerShutdownPhase();
        }
        Duration configured = environment.getProperty(SHUTDOWN_PHASE_TIMEOUT_PROPERTY, Duration.class);
        return Objects.nonNull(configured) ? configured : DEFAULT_SHUTDOWN_PHASE_TIMEOUT;
    }

    private Shutdown resolveShutdownMode(final ObjectProvider<ServerProperties> serverProperties,
                                         final Environment environment) {
        ServerProperties properties = serverProperties.getIfAvailable();
        if (Objects.nonNull(properties) && Objects.nonNull(properties.getShutdown())) {
            return properties.getShutdown();
        }
        return environment.getProperty(SERVER_SHUTDOWN_PROPERTY, Shutdown.class);
    }
}

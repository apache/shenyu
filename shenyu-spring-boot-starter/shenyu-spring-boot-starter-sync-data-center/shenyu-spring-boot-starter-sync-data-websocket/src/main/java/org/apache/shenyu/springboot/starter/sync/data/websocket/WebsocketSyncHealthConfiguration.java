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

package org.apache.shenyu.springboot.starter.sync.data.websocket;

import org.apache.shenyu.plugin.sync.data.websocket.WebsocketSyncDataService;
import org.springframework.beans.factory.config.BeanPostProcessor;
import org.springframework.boot.autoconfigure.condition.ConditionalOnBooleanProperty;
import org.springframework.boot.health.actuate.endpoint.HealthEndpointGroup;
import org.springframework.boot.health.actuate.endpoint.HealthEndpointGroups;
import org.springframework.boot.health.actuate.endpoint.HealthEndpointGroupsPostProcessor;
import org.springframework.boot.health.autoconfigure.actuate.endpoint.HealthEndpointProperties;
import org.springframework.boot.health.contributor.Health;
import org.springframework.boot.health.contributor.HealthIndicator;
import org.springframework.boot.autoconfigure.condition.ConditionalOnClass;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

import java.util.HashMap;
import java.util.Map;
import java.util.Objects;
import java.util.Set;

/**
 * Optional synchronization health contributor. Include websocketSync in the readiness group only.
 */
@Configuration(proxyBeanMethods = false)
@ConditionalOnClass(HealthIndicator.class)
@ConditionalOnProperty(prefix = "shenyu.sync.websocket", name = "initial-sync-readiness", havingValue = "true")
public class WebsocketSyncHealthConfiguration {

    private static final String READINESS_GROUP = "readiness";

    /**
     * Boot resets readiness to readinessState unless membership is explicit.
     * Supply the default before Boot builds its groups, leaving configured membership intact.
     * @return readiness defaults for availability probes
     */
    @Bean
    @ConditionalOnBooleanProperty(name = "management.endpoint.health.probes.enabled", matchIfMissing = true)
    public static BeanPostProcessor websocketSyncReadinessDefaults() {
        return new BeanPostProcessor() {
            @Override
            public Object postProcessAfterInitialization(final Object bean, final String beanName) {
                if (bean instanceof HealthEndpointProperties properties) {
                    HealthEndpointProperties.Group readiness = properties.getGroup()
                            .computeIfAbsent(READINESS_GROUP, key -> new HealthEndpointProperties.Group());
                    if (Objects.isNull(readiness.getInclude()) && Objects.isNull(readiness.getExclude())) {
                        readiness.setInclude(Set.of("readinessState", "websocketSync"));
                    }
                }
                return bean;
            }
        };
    }

    /**
     * Restrict synchronization health to readiness, preserving all other group members.
     * This also protects deployments still probing the aggregate endpoint for liveness.
     * @return health group customizer
     */
    @Bean
    public HealthEndpointGroupsPostProcessor websocketSyncHealthGroups() {
        return groups -> {
            Map<String, HealthEndpointGroup> customized = new HashMap<>();
            groups.getNames().forEach(name -> customized.put(name,
                    new WebsocketSyncHealthGroup(groups.get(name), READINESS_GROUP.equals(name))));
            customized.putIfAbsent(READINESS_GROUP, new WebsocketSyncHealthGroup(groups.getPrimary(), true));
            return HealthEndpointGroups.of(new WebsocketSyncHealthGroup(groups.getPrimary(), false), customized);
        };
    }

    /**
     * Create the startup synchronization health indicator.
     * @param service synchronization service
     * @return health indicator
     */
    @Bean
    public HealthIndicator websocketSyncHealthIndicator(final WebsocketSyncDataService service) {
        return () -> {
            if (service.isInitialSyncReady()) {
                return Health.up()
                        .withDetail("status", service.getReadinessStatus())
                        .build();
            }
            String status = service.getReadinessStatus();
            String reason = service.getReasonCode();
            Health.Builder builder = Health.outOfService().withDetail("status", status);
            if (Objects.nonNull(reason)) {
                builder.withDetail("reasonCode", reason);
                builder.withDetail("reason", reason);
            } else {
                builder.withDetail("reason", "Initial WebSocket synchronization has not completed; a compatible Admin is required");
            }
            return builder.build();
        };
    }
}

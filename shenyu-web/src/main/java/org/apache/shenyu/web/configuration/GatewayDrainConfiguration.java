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

import org.springframework.boot.autoconfigure.condition.ConditionalOnMissingBean;
import org.springframework.context.ApplicationEventPublisher;
import org.springframework.context.annotation.Bean;
import org.springframework.context.annotation.Configuration;

/**
 * Registers {@link GatewayDrainLifecycle} so graceful shutdown marks the gateway draining
 * and flips Spring Boot's native readiness probe to {@code REFUSING_TRAFFIC}.
 */
@Configuration(proxyBeanMethods = false)
public class GatewayDrainConfiguration {

    /**
     * Gateway drain lifecycle bean.
     *
     * @param eventPublisher application event publisher
     * @return gateway drain lifecycle
     */
    @Bean
    @ConditionalOnMissingBean
    public GatewayDrainLifecycle gatewayDrainLifecycle(final ApplicationEventPublisher eventPublisher) {
        return new GatewayDrainLifecycle(eventPublisher);
    }
}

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

package org.apache.shenyu.admin.discovery;

import org.apache.shenyu.admin.mapper.DiscoveryUpstreamMapper;
import org.apache.shenyu.admin.service.fencing.RegistrationFencingGuard;

/**
 * Eureka discovery processor sharing the Admin-owned subscription lifecycle.
 */
public class APDiscoveryProcessor extends DefaultDiscoveryProcessor {

    /**
     * APDiscoveryProcessor.
     *
     * @param discoveryUpstreamMapper discoveryUpstreamMapper
     */
    public APDiscoveryProcessor(final DiscoveryUpstreamMapper discoveryUpstreamMapper) {
        this(discoveryUpstreamMapper, null);
    }

    /**
     * APDiscoveryProcessor.
     *
     * @param discoveryUpstreamMapper discoveryUpstreamMapper
     * @param registrationFencingGuard selector write guard
     */
    public APDiscoveryProcessor(final DiscoveryUpstreamMapper discoveryUpstreamMapper,
                                final RegistrationFencingGuard registrationFencingGuard) {
        this(discoveryUpstreamMapper, registrationFencingGuard, true);
    }

    /**
     * Create a Eureka processor with its initial ownership state.
     *
     * @param discoveryUpstreamMapper discovery upstream mapper
     * @param registrationFencingGuard selector write guard
     * @param active whether the processor owns its subscriptions
     */
    public APDiscoveryProcessor(final DiscoveryUpstreamMapper discoveryUpstreamMapper,
                                final RegistrationFencingGuard registrationFencingGuard, final boolean active) {
        super(discoveryUpstreamMapper, registrationFencingGuard);
        if (!active) {
            stop();
        }
    }
}

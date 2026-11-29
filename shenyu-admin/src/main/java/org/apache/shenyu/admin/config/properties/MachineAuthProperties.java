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

package org.apache.shenyu.admin.config.properties;

import org.springframework.boot.context.properties.ConfigurationProperties;
import org.springframework.stereotype.Component;

/**
 * Machine authorization properties for the registration and configuration-sync endpoints.
 * The enforcement is opt-in: disabled by default so existing gateways and clients keep
 * working; enabling it turns the machine access policy fail-closed at every boundary.
 */
@Component
@ConfigurationProperties(prefix = "shenyu.admin.machine-auth")
public class MachineAuthProperties {

    /**
     * Whether scoped machine authorization is enforced (default false, rollout flag).
     */
    private boolean enabled;

    /**
     * Membership cache TTL in seconds: bounds how long a membership change can stay
     * invisible to the policy; performance never keeps revoked credentials accepted
     * because token validity itself is always checked live.
     */
    private long cacheTtlSeconds = 60L;

    /**
     * Bounded maximum number of cached membership indexes.
     */
    private long cacheMaximumSize = 10000L;

    /**
     * Gets the value of enabled.
     *
     * @return the value of enabled
     */
    public boolean isEnabled() {
        return enabled;
    }

    /**
     * Sets the enabled.
     *
     * @param enabled enabled
     */
    public void setEnabled(final boolean enabled) {
        this.enabled = enabled;
    }

    /**
     * Gets the value of cacheTtlSeconds.
     *
     * @return the value of cacheTtlSeconds
     */
    public long getCacheTtlSeconds() {
        return cacheTtlSeconds;
    }

    /**
     * Sets the cacheTtlSeconds.
     *
     * @param cacheTtlSeconds cacheTtlSeconds
     */
    public void setCacheTtlSeconds(final long cacheTtlSeconds) {
        this.cacheTtlSeconds = cacheTtlSeconds;
    }

    /**
     * Gets the value of cacheMaximumSize.
     *
     * @return the value of cacheMaximumSize
     */
    public long getCacheMaximumSize() {
        return cacheMaximumSize;
    }

    /**
     * Sets the cacheMaximumSize.
     *
     * @param cacheMaximumSize cacheMaximumSize
     */
    public void setCacheMaximumSize(final long cacheMaximumSize) {
        this.cacheMaximumSize = cacheMaximumSize;
    }
}

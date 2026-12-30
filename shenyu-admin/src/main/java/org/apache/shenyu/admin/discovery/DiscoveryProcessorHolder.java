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

import org.apache.commons.lang3.EnumUtils;
import org.apache.commons.lang3.NotImplementedException;

import java.util.Objects;

public class DiscoveryProcessorHolder {

    private final DefaultDiscoveryProcessor defaultDiscoveryProcessor;

    private final DiscoveryProcessor localDiscoveryProcessor;

    private final APDiscoveryProcessor apDiscoveryProcessor;

    public DiscoveryProcessorHolder(final DefaultDiscoveryProcessor defaultDiscoveryProcessor,
                                    final DiscoveryProcessor localDiscoveryProcessor,
                                    final APDiscoveryProcessor apDiscoveryProcessor
    ) {
        this.defaultDiscoveryProcessor = defaultDiscoveryProcessor;
        this.localDiscoveryProcessor = localDiscoveryProcessor;
        this.apDiscoveryProcessor = apDiscoveryProcessor;
    }

    /**
     * Get the processor whose watchers follow Admin ownership.
     *
     * @return Eureka processor
     */
    public APDiscoveryProcessor getEurekaProcessor() {
        return apDiscoveryProcessor;
    }

    /**
     * Acquire the external discovery subscriptions for this Admin.
     *
     * @return whether any processor needs recovery
     */
    public synchronized boolean start() {
        boolean eurekaStarted = apDiscoveryProcessor.start();
        return defaultDiscoveryProcessor.start() || eurekaStarted;
    }

    /**
     * Retire the external subscriptions on shutdown or loss of leadership.
     */
    public synchronized void stop() {
        defaultDiscoveryProcessor.stop();
        apDiscoveryProcessor.stop();
    }

    /**
     * Count active external service watches.
     *
     * @return watch count
     */
    public int watchCount() {
        return defaultDiscoveryProcessor.watchCount() + apDiscoveryProcessor.watchCount();
    }

    /**
     * chooseProcessor.
     *
     * @param mode mode
     * @return DiscoveryProcessor
     */
    public DiscoveryProcessor chooseProcessor(final String mode) {
        DiscoveryMode discoveryMode = EnumUtils.getEnumIgnoreCase(DiscoveryMode.class, mode);
        if (Objects.isNull(discoveryMode)) {
            throw new NotImplementedException("shenyu discovery mode current didn't support " + mode);
        }
        return switch (discoveryMode) {
            case LOCAL -> localDiscoveryProcessor;
            case EUREKA -> apDiscoveryProcessor;
            default -> defaultDiscoveryProcessor;
        };
    }

}
